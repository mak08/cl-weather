#!/usr/bin/env python3
"""Subset HYCOM ESPC-D-V02 surface currents and write a regular-grid GRIB2.
Requires Python 3, numpy, system libnetcdf and libeccodes (no Python GIS packages).
Uses a specific model run, never the moving Best Time Series aggregation.
"""
import argparse
import ctypes as C
import ctypes.util
from datetime import datetime, timedelta, timezone
import fcntl
import os
from pathlib import Path
import re
import tempfile
import xml.etree.ElementTree as ET
from urllib.parse import urlencode
from urllib.request import urlopen

import numpy as np

BASE = 'https://ncss.hycom.org/thredds/ncss/grid/FMRC_ESPC-D-V02_uv3z/runs/FMRC_ESPC-D-V02_uv3z_RUN_'


def source_url(cycle, hours=192):
    stamp = cycle.strftime('%Y-%m-%dT%H:%M:%SZ')
    return BASE + stamp + '?' + urlencode({
        'var': 'water_u,water_v', 'north': -15, 'south': -45,
        'west': 140, 'east': 165, 'horizStride': 1, 'vertCoord': 0,
        'time_start': stamp, 'time_end': (cycle + timedelta(hours=hours)).strftime('%Y-%m-%dT%H:%M:%SZ'),
        'timeStride': 2, 'accept': 'netcdf4'})


class NetCDF:
    def __init__(self, path):
        self.lib = C.CDLL(ctypes.util.find_library('netcdf'))
        self.lib.nc_strerror.restype = C.c_char_p
        self.id = C.c_int()
        self.check(self.lib.nc_open(os.fsencode(path), 0, C.byref(self.id)))

    def check(self, code):
        if code:
            raise ValueError(self.lib.nc_strerror(code).decode())

    def variable(self, name):
        var = C.c_int()
        self.check(self.lib.nc_inq_varid(self.id, name.encode(), C.byref(var)))
        return var

    def attribute(self, name, key, text=False):
        var = self.variable(name)
        size = C.c_size_t()
        self.check(self.lib.nc_inq_attlen(self.id, var, key.encode(), C.byref(size)))
        if text:
            data = C.create_string_buffer(size.value + 1)
            self.check(self.lib.nc_get_att_text(self.id, var, key.encode(), data))
            return data.value.decode()
        data = (C.c_double * size.value)()
        self.check(self.lib.nc_get_att_double(self.id, var, key.encode(), data))
        return data[0]

    def read(self, name):
        var = self.variable(name)
        count = C.c_int()
        self.check(self.lib.nc_inq_varndims(self.id, var, C.byref(count)))
        dims = (C.c_int * count.value)()
        self.check(self.lib.nc_inq_vardimid(self.id, var, dims))
        shape = []
        for dim in dims:
            size = C.c_size_t()
            self.check(self.lib.nc_inq_dimlen(self.id, dim, C.byref(size)))
            shape.append(size.value)
        data = np.empty(shape, dtype=np.float64)
        self.check(self.lib.nc_get_var_double(self.id, var, data.ctypes.data_as(C.POINTER(C.c_double))))
        for key in ('_FillValue', 'missing_value'):
            try:
                value = self.attribute(name, key)
                data[data == value] = np.nan
            except ValueError:
                pass
        for key, default in [('scale_factor', 1), ('add_offset', 0)]:
            try:
                value = self.attribute(name, key)
            except ValueError:
                value = default
            data = data * value if key == 'scale_factor' else data + value
        return data

    def close(self):
        self.check(self.lib.nc_close(self.id))


class Grib:
    def __init__(self):
        self.lib = C.CDLL(ctypes.util.find_library('eccodes'))
        signatures = {
            'codes_grib_handle_new_from_samples': (C.c_void_p, [C.c_void_p, C.c_char_p]),
            'codes_set_long': (C.c_int, [C.c_void_p, C.c_char_p, C.c_long]),
            'codes_set_double': (C.c_int, [C.c_void_p, C.c_char_p, C.c_double]),
            'codes_set_double_array': (C.c_int, [C.c_void_p, C.c_char_p, C.POINTER(C.c_double), C.c_size_t]),
            'codes_get_message': (C.c_int, [C.c_void_p, C.POINTER(C.c_void_p), C.POINTER(C.c_size_t)]),
            'codes_handle_delete': (C.c_int, [C.c_void_p]),
        }
        for name, (result, args) in signatures.items():
            fn = getattr(self.lib, name)
            fn.restype, fn.argtypes = result, args

    def check(self, code):
        if code:
            raise ValueError(f'ecCodes error {code}')

    def write(self, output, cycle, step, component, lat, lon, data):
        handle = self.lib.codes_grib_handle_new_from_samples(None, b'regular_ll_sfc_grib2')
        if not handle:
            raise ValueError('ecCodes regular_ll_sfc_grib2 sample unavailable')
        try:
            keys = dict(discipline=10, parameterCategory=1, parameterNumber=component,
                        dataDate=int(cycle.strftime('%Y%m%d')), dataTime=cycle.hour * 100,
                        significanceOfReferenceTime=1, indicatorOfUnitOfTimeRange=1,
                        forecastTime=step, typeOfFirstFixedSurface=1,
                        Ni=len(lon), Nj=len(lat), iScansNegatively=0, jScansPositively=1,
                        jPointsAreConsecutive=0, alternativeRowScanning=0, bitsPerValue=20)
            for key, value in keys.items():
                self.check(self.lib.codes_set_long(handle, key.encode(), value))
            for key, value in dict(latitudeOfFirstGridPointInDegrees=lat[0],
                                   latitudeOfLastGridPointInDegrees=lat[-1],
                                   longitudeOfFirstGridPointInDegrees=lon[0],
                                   longitudeOfLastGridPointInDegrees=lon[-1],
                                   iDirectionIncrementInDegrees=(lon[-1]-lon[0])/(len(lon)-1),
                                   jDirectionIncrementInDegrees=(lat[-1]-lat[0])/(len(lat)-1)).items():
                self.check(self.lib.codes_set_double(handle, key.encode(), float(value)))
            values = np.ascontiguousarray(data, dtype=np.float64)
            self.check(self.lib.codes_set_double_array(handle, b'values', values.ctypes.data_as(C.POINTER(C.c_double)), values.size))
            address, length = C.c_void_p(), C.c_size_t()
            self.check(self.lib.codes_get_message(handle, C.byref(address), C.byref(length)))
            output.write(C.string_at(address, length.value))
        finally:
            self.check(self.lib.codes_handle_delete(handle))


def convert(source, output, cycle, expected_steps=None):
    nc = NetCDF(source)
    try:
        lat, lon, depth = (nc.read(key) for key in ('lat', 'lon', 'depth'))
        if len(depth) != 1 or depth[0] != 0:
            raise ValueError('Expected surface depth 0 m')
        for axis in (lat, lon):
            if axis.ndim != 1 or len(axis) < 2 or not np.all(np.isfinite(axis)) or not np.all(np.diff(axis) > 0):
                raise ValueError('Expected ascending regular coordinates')
            if not np.allclose(axis, np.linspace(axis[0], axis[-1], len(axis)), atol=2e-4, rtol=0):
                raise ValueError('Irregular grid cannot be encoded as regular_ll')
        # HYCOM longitude metadata contains float32 rounding (~1e-4 degrees).
        lat = np.linspace(round(float(lat[0]), 2), round(float(lat[-1]), 2), len(lat))
        lon = np.linspace(round(float(lon[0]), 2), round(float(lon[-1]), 2), len(lon))
        units = nc.attribute('time', 'units', text=True)
        match = re.fullmatch(r'hours since (.+)', units)
        if not match:
            raise ValueError(f'Unsupported time units: {units}')
        epoch = datetime.fromisoformat(match[1].replace(' UTC', '+00:00').replace('Z', '+00:00'))
        if epoch.tzinfo is None:
            epoch = epoch.replace(tzinfo=timezone.utc)
        steps = np.array([(epoch + timedelta(hours=float(t)) - cycle).total_seconds()/3600 for t in nc.read('time')])
        if (len(steps) < 2 or steps[0] != 0
                or not np.array_equal(steps, np.arange(steps[-1] + 1, step=6))):
            raise ValueError(f'Incomplete or unexpected forecast steps: {steps}')
        if expected_steps is not None and not np.array_equal(steps, expected_steps):
            raise ValueError(f'Incomplete or unexpected forecast steps: {steps}')
        components = []
        for key in ('water_u', 'water_v'):
            if nc.attribute(key, 'units', text=True) != 'm/s':
                raise ValueError('Expected current velocities in m/s')
            data = nc.read(key)
            if data.shape != (len(steps), 1, len(lat), len(lon)):
                raise ValueError('Unexpected current dimensions')
            components.append(data[:, 0])
        u, v = components
        missing = ~np.isfinite(u) | ~np.isfinite(v)
        # Match Bitsailor's current policy: missing either component means zero flow.
        u[missing] = v[missing] = 0
        if np.max(np.hypot(u, v)) > 20:
            raise ValueError('Implausible current speeds; refusing corrupt/scaled data')
        codec = Grib()
        with open(output, 'wb') as stream:
            for i, step in enumerate(steps):
                codec.write(stream, cycle, int(step), 2, lat, lon, u[i])
                codec.write(stream, cycle, int(step), 3, lat, lon, v[i])
    finally:
        nc.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--cycle', required=True, help='YYYY-MM-DDT12:00:00Z model run')
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    cycle = datetime.fromisoformat(args.cycle.replace('Z', '+00:00'))
    if cycle.utcoffset() != timedelta(0) or (cycle.hour, cycle.minute, cycle.second) != (12, 0, 0):
        parser.error('HYCOM model run must be 12:00 UTC')
    args.output.parent.mkdir(parents=True, exist_ok=True)
    # HYCOM asks clients to use only one concurrent NCSS connection per IP.
    with open(args.output.parent.parent / '.hycom-download.lock', 'a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        catalog = 'https://ncss.hycom.org/thredds/catalog/FMRC_ESPC-D-V02_uv3z/runs/catalog.xml'
        with urlopen(catalog, timeout=60) as response:
            runs = ET.fromstring(response.read())
        wanted = 'FMRC_ESPC-D-V02_uv3z/runs/FMRC_ESPC-D-V02_uv3z_RUN_' + cycle.strftime('%Y-%m-%dT%H:%M:%SZ')
        if not any(node.get('urlPath') == wanted for node in runs.iter()):
            raise ValueError(f'HYCOM run not published: {cycle.isoformat()}')
        with tempfile.TemporaryDirectory(dir=args.output.parent) as work:
            source, grib = Path(work)/'source.nc', Path(work)/'current.grib2'
            with urlopen(source_url(cycle), timeout=300) as response, source.open('wb') as stream:
                while chunk := response.read(1024 * 1024):
                    stream.write(chunk)
            # HYCOM publishes runs incrementally.  Keep every available,
            # contiguous six-hour frame and let cl-weather use that horizon.
            convert(source, grib, cycle)
            os.replace(grib, args.output)


if __name__ == '__main__':
    main()
