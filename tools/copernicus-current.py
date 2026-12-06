#!/usr/bin/env python3
"""Download Fairwinds regional GRIBs, or an authenticated Copernicus snapshot.
Direct snapshots are not guaranteed to reproduce Fairwinds' model issuance.
"""
import argparse
from datetime import datetime, timedelta, timezone
import fcntl
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import time
from urllib.error import HTTPError
from urllib.request import urlopen

import numpy as np

try:
    from bitsailor_current_grib import Grib
except ImportError:
    spec = importlib.util.spec_from_file_location('bitsailor_current_grib', Path(__file__).with_name('hycom-current.py'))
    codec = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(codec)
    Grib = codec.Grib

DATASET = 'cmems_mod_glo_phy-cur_anfc_0.083deg_PT6H-i'
BASE = 'https://kxdpgsxzhepthjpeghta.supabase.co/storage/v1/object/public/gribs/currents'
# Bounds confirmed from Fairwinds' November 19, 2026 GRIBs. Tasman crosses 180E.
REGIONS = {'east_australia': (141, 162, -45, -13),
           'kuroshio': (111, 150, 20, 55), 'tasman': (143, 190, -48, -30)}


class ValidationError(ValueError):
    """Local validation messages are safe to include in service logs."""


class ConfigurationError(RuntimeError):
    pass


def fairwinds_url(region, cycle):
    date = cycle.strftime('%Y%m%d')
    return f'{BASE}/{date}/global_{region}_{date}.grb2'


def credentials():
    """Never prompt from an unattended server process or print credentials."""
    user = os.environ.get('COPERNICUSMARINE_SERVICE_USERNAME')
    password = os.environ.get('COPERNICUSMARINE_SERVICE_PASSWORD')
    if user and password:
        return {'username': user, 'password': password}
    raise ConfigurationError('Fairwinds file unavailable. Configure Copernicus Marine credentials: '
                       'set both COPERNICUSMARINE_SERVICE_USERNAME and COPERNICUSMARINE_SERVICE_PASSWORD.')


def validate_grib(path, cycle):
    keys = 'dataDate,dataTime,step,discipline,parameterCategory,parameterNumber'
    rows = subprocess.check_output(['grib_get', '-p', keys, str(path)], text=True).splitlines()
    actual = [tuple(map(int, row.split())) for row in rows]
    steps = [row[2] for row in actual[::2]]
    expected = [(int(cycle.strftime('%Y%m%d')), 0, step, 10, 1, component)
                for step in steps for component in (2, 3)]
    if (actual != expected or len(steps) < 2 or steps[0] != 0
            or any(b - a not in (3, 6) for a, b in zip(steps, steps[1:]))):
        raise ValidationError('Expected paired current U/V fields at three/six-hour steps for the requested date')


def write_snapshot(dataset, output, cycle):
    """Validate decoded xarray surface data and encode east/north velocity in m/s."""
    depth = np.asarray(dataset.depth.values)
    if depth.size != 1 or not 0 <= float(depth[0]) <= 1:
        raise ValidationError('Expected the single near-surface current level (0..1 m)')
    lat = np.asarray(dataset.latitude.values, dtype=float)
    lon = np.asarray(dataset.longitude.values, dtype=float)
    # Native float32 longitudes carry ~3e-5 degree rounding noise,
    # including cancellation from the global grid's -180 degree origin.
    for axis in (lat, lon):
        if axis.ndim != 1 or len(axis) < 2 or not np.all(np.isfinite(axis)) or not np.all(np.diff(axis) > 0):
            raise ValidationError('Expected ascending regular coordinates')
        if not np.allclose(axis, np.linspace(axis[0], axis[-1], len(axis)), atol=4e-5, rtol=0):
            raise ValidationError('Irregular current grid')
    # Encode the validated coordinates as the regular grid GRIB represents.
    lat = np.linspace(lat[0], lat[-1], len(lat))
    lon = np.linspace(lon[0], lon[-1], len(lon))
    times = np.asarray(dataset.time.values).astype('datetime64[s]')
    reference = np.datetime64(cycle.replace(tzinfo=None), 's')
    steps = (times - reference) / np.timedelta64(1, 'h')
    if not np.array_equal(steps, np.arange(0, 169, 6)):
        raise ValidationError('Incomplete Copernicus forecast: expected steps 0..168 every 6h')
    fields = []
    for key in ('uo', 'vo'):
        var = dataset[key]
        if var.attrs.get('units') not in ('m/s', 'm s-1', 'm s^-1'):
            raise ValidationError('Expected current velocities in m/s')
        values = np.asarray(var.transpose('time', 'depth', 'latitude', 'longitude').values, dtype=float)
        if values.shape != (len(steps), 1, len(lat), len(lon)):
            raise ValidationError('Unexpected current dimensions')
        fields.append(values[:, 0].copy())
    u, v = fields
    missing = ~np.isfinite(u) | ~np.isfinite(v)
    u[missing] = v[missing] = 0
    if np.max(np.hypot(u, v)) > 20:
        raise ValidationError('Implausible current speeds')
    grib = Grib()
    with open(output, 'wb') as stream:
        for i, step in enumerate(steps):
            grib.write(stream, cycle, int(step), 2, lat, lon, u[i])
            grib.write(stream, cycle, int(step), 3, lat, lon, v[i])


def official_snapshot(region, cycle, output):
    # The subset service exposes a rolling forecast, not an archived run selector.
    # Recover past reference dates using their valid times in the current dataset.
    # These may be revised values, not the original issuance (see provenance).
    if cycle.date() > datetime.now(timezone.utc).date():
        raise ConfigurationError('Direct Copernicus snapshots cannot use future reference dates')
    auth = credentials()
    try:
        import copernicusmarine
        import xarray as xr
    except ImportError as error:
        raise ConfigurationError('Install copernicusmarine in BITSAILOR_COPERNICUS_PYTHON environment') from error
    west, east, south, north = REGIONS[region]
    bounds = [(west, east)] if east <= 180 else [(west, 180), (-180, east - 360)]
    pieces = []
    try:
        for left, right in bounds:
            ds = copernicusmarine.open_dataset(
                dataset_id=DATASET, variables=['uo', 'vo'],
                minimum_longitude=left, maximum_longitude=right,
                minimum_latitude=south, maximum_latitude=north,
                minimum_depth=0, maximum_depth=1,
                start_datetime=cycle.isoformat(),
                end_datetime=(cycle + timedelta(hours=168)).isoformat(),
                coordinates_selection_method='inside', raise_if_updating=True, **auth)
            pieces.append(ds)
        loaded = [part.load() for part in pieces]
        if len(loaded) > 1:
            loaded[1] = loaded[1].assign_coords(longitude=loaded[1].longitude + 360)
        data = xr.concat(loaded, dim='longitude', join='exact', compat='equals') if len(loaded) > 1 else loaded[0]
        data = data.sortby('latitude').sortby('longitude')
        _, indices = np.unique(data.longitude.values, return_index=True)
        data = data.isel(longitude=np.sort(indices))
        write_snapshot(data, output, cycle)
    finally:
        for part in pieces:
            part.close()


def download(region, cycle, output):
    output.parent.mkdir(parents=True, exist_ok=True)
    with open(output.with_suffix('.lock'), 'a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if output.exists():
            validate_grib(output, cycle)
            return
        with tempfile.TemporaryDirectory(dir=output.parent, prefix='.copernicus-') as work:
            candidate = Path(work) / 'currents.grib2'
            url = fairwinds_url(region, cycle)
            origin = url
            try:
                with urlopen(url, timeout=90) as response, open(candidate, 'wb') as stream:
                    shutil.copyfileobj(response, stream)
            except HTTPError as error:
                # Supabase reports absent objects as 400 as well as 404.
                if error.code not in (400, 404):
                    raise
                official_snapshot(region, cycle, candidate)
                origin = DATASET
            validate_grib(candidate, cycle)
            provenance = Path(work) / 'source.json'
            provenance.write_text(json.dumps({
                'source': origin, 'region': region,
                'reference_date': cycle.isoformat(),
                'downloaded_at': datetime.now(timezone.utc).isoformat(),
                'kind': 'copernicus-rolling-snapshot' if origin == DATASET else 'fairwinds-grib',
                'reference_date_kind': 'valid-time-origin' if origin == DATASET else 'provider-reference-date'
            }, indent=2) + '\n')
            os.replace(candidate, output)
            # Publish the GRIB before optional provenance metadata.  If the
            # process is interrupted between renames, the cache remains usable.
            os.replace(provenance, output.with_suffix('.source.json'))
            print(f'Current data: {region}, {origin} -> {output}', flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--region', choices=REGIONS, required=True)
    parser.add_argument('--date', required=True, help='Daily reference date YYYYMMDD')
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--attempts', type=int, default=1)
    args = parser.parse_args()
    if args.attempts < 1:
        parser.error('--attempts must be positive')
    cycle = datetime.strptime(args.date, '%Y%m%d').replace(tzinfo=timezone.utc)
    for attempt in range(args.attempts):
        try:
            download(args.region, cycle, args.output)
            return
        except ConfigurationError as error:
            parser.exit(2, str(error) + '\n')
        except Exception as error:
            # Do not log exception details that may contain service credentials.
            detail = f': {error}' if isinstance(error, ValidationError) else ''
            print(f'Current download failed ({type(error).__name__}){detail}, attempt {attempt + 1}/{args.attempts}', file=sys.stderr)
            if attempt + 1 == args.attempts:
                parser.exit(1, 'Current download exhausted retries\n')
            time.sleep(60)


if __name__ == '__main__':
    main()
