"""Offline Copernicus conversion/download tests; uses real ecCodes encoding."""
import importlib.util
import io
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from datetime import datetime, timezone
from unittest.mock import patch
from urllib.error import HTTPError

import numpy as np
import xarray as xr

spec = importlib.util.spec_from_file_location('copernicus_current', Path(__file__).parents[1] / 'tools/copernicus-current.py')
current = importlib.util.module_from_spec(spec)
spec.loader.exec_module(current)
CYCLE = datetime(2026, 12, 5, tzinfo=timezone.utc)


def fixture(lon=(141., 142.)):
    times = np.datetime64('2026-12-05') + np.arange(0, 169, 6).astype('timedelta64[h]')
    shape = (29, 1, 2, len(lon))
    u = np.full(shape, 1.25)
    v = np.full(shape, -0.5)
    u[0, 0, 0, 0] = np.nan
    return xr.Dataset({'uo': (('time', 'depth', 'latitude', 'longitude'), u, {'units': 'm s-1'}),
                       'vo': (('time', 'depth', 'latitude', 'longitude'), v, {'units': 'm s-1'})},
                      coords={'time': times, 'depth': [0.494], 'latitude': [-45., -44.], 'longitude': list(lon)})


class CopernicusTests(unittest.TestCase):
    def test_native_grib_values_and_mask(self):
        with tempfile.TemporaryDirectory() as work:
            path = Path(work) / 'test.grib2'
            current.write_snapshot(fixture(), path, CYCLE)
            current.validate_grib(path, CYCLE)
            rows = subprocess.check_output(['grib_get', '-p', 'step,parameterNumber,min,max', str(path)], text=True).splitlines()
            self.assertEqual(len(rows), 58)
            self.assertEqual(rows[0], '0 2 0 1.25')
            self.assertEqual(rows[1], '0 3 -0.5 0')
            self.assertEqual(rows[-1], '168 3 -0.5 -0.5')

    def test_native_float32_longitude_rounding(self):
        # Values from the public 202406 dataset longitude coordinate array.
        # The third point exceeds the old 2e-5 regularity tolerance.
        lon = (141., 141.08334350585938, 141.16668701171875, 141.25)
        with tempfile.TemporaryDirectory() as work:
            path = Path(work) / 'native.grib2'
            current.write_snapshot(fixture(lon), path, CYCLE)
            current.validate_grib(path, CYCLE)
            row = subprocess.check_output(['grib_get', '-w', 'count=1', '-p',
                'Ni,longitudeOfFirstGridPointInDegrees,longitudeOfLastGridPointInDegrees', str(path)], text=True)
            self.assertEqual(row.strip(), '4 141 141.25')
            with self.assertRaisesRegex(current.ValidationError, 'Irregular current grid'):
                current.write_snapshot(fixture((141., 141.08, 141.17, 141.25)), path, CYCLE)

    def test_retry_logs_local_validation_but_not_service_secrets(self):
        for error, visible in [(current.ValidationError('Irregular current grid'), True),
                               (ValueError('service-secret'), False)]:
            with patch.object(current.sys, 'argv', ['converter', '--region', 'east_australia',
                     '--date', '20261205', '--output', '/unused']), \
                 patch.object(current, 'download', side_effect=error), \
                 patch.object(current.sys, 'stderr', new_callable=io.StringIO) as log:
                with self.assertRaises(SystemExit):
                    current.main()
                self.assertEqual(str(error) in log.getvalue(), visible)
                self.assertIn('attempt 1/1', log.getvalue())

    def test_reject_bad_inputs_before_publication(self):
        for mutate in [lambda d: d.isel(time=slice(0, -1)),
                       lambda d: d.assign_coords(depth=[5.]),
                       lambda d: d.assign_coords(longitude=[142., 141.])]:
            with tempfile.TemporaryDirectory() as work:
                path = Path(work) / 'bad.grib2'
                with self.assertRaises(ValueError):
                    current.write_snapshot(mutate(fixture()), path, CYCLE)
                self.assertFalse(path.exists())
        d = fixture()
        d.uo.attrs['units'] = 'knots'
        with tempfile.TemporaryDirectory() as work:
            with self.assertRaisesRegex(ValueError, 'm/s'):
                current.write_snapshot(d, Path(work) / 'bad.grib2', CYCLE)

    def test_fairwinds_preferred_and_atomic_cache(self):
        with tempfile.TemporaryDirectory() as work:
            path = Path(work) / 'cache/out.grib2'
            source = Path(work) / 'in.grib2'
            current.write_snapshot(fixture(), source, CYCLE)
            with patch.object(current, 'urlopen', return_value=io.BytesIO(source.read_bytes())) as request, \
                 patch.object(current, 'official_snapshot') as official, \
                 patch.object(current.os, 'replace', wraps=current.os.replace) as replace:
                current.download('east_australia', CYCLE, path)
                request.assert_called_once()
                official.assert_not_called()
            self.assertEqual(replace.call_args_list[0].args[1], path)
            self.assertEqual(replace.call_args_list[1].args[1], path.with_suffix('.source.json'))
            self.assertEqual(json.loads(path.with_suffix('.source.json').read_text())['kind'], 'fairwinds-grib')
            with patch.object(current, 'urlopen') as request:
                current.download('east_australia', CYCLE, path)
                request.assert_not_called()
            with self.assertRaises(ValueError):
                current.validate_grib(path, datetime(2026, 12, 4, tzinfo=timezone.utc))

    def test_fallback_only_for_absent_objects(self):
        with tempfile.TemporaryDirectory() as work:
            path = Path(work) / 'out.grib2'
            def official(region, cycle, output):
                current.write_snapshot(fixture(), output, cycle)
            with patch.object(current, 'urlopen', side_effect=HTTPError('url', 404, 'missing', {}, None)), \
                 patch.object(current, 'official_snapshot', side_effect=official):
                current.download('kuroshio', CYCLE, path)
            self.assertEqual(json.loads(path.with_suffix('.source.json').read_text())['kind'], 'copernicus-rolling-snapshot')
        with tempfile.TemporaryDirectory() as work:
            path = Path(work) / 'out.grib2'
            with patch.object(current, 'urlopen', side_effect=HTTPError('url', 500, 'error', {}, None)), \
                 patch.object(current, 'official_snapshot') as official:
                with self.assertRaises(HTTPError):
                    current.download('tasman', CYCLE, path)
                official.assert_not_called()
            self.assertFalse(path.exists())

    def test_recover_previous_reference_date_from_rolling_dataset(self):
        import copernicusmarine
        retrieved = datetime(2026, 12, 6, 9, 55, tzinfo=timezone.utc)
        clock = type('Clock', (), {'now': staticmethod(lambda zone: retrieved)})
        for region in current.REGIONS:
            parts = [fixture()] if region != 'tasman' else [fixture((179., 180.)), fixture((-180., -179.))]
            with self.subTest(region=region), tempfile.TemporaryDirectory() as work, \
                 patch.object(current, 'datetime', clock), \
                 patch.object(current, 'credentials', return_value={'username': 'fixture', 'password': 'fixture'}), \
                 patch.object(current, 'urlopen', side_effect=HTTPError('url', 404, 'missing', {}, None)), \
                 patch.object(copernicusmarine, 'open_dataset', side_effect=parts) as subset:
                path = Path(work) / 'recovered.grib2'
                current.download(region, CYCLE, path)
                current.validate_grib(path, CYCLE)
                for call in subset.call_args_list:
                    self.assertEqual(call.kwargs['start_datetime'], CYCLE.isoformat())
                    self.assertEqual(call.kwargs['end_datetime'], '2026-12-12T00:00:00+00:00')
                provenance = json.loads(path.with_suffix('.source.json').read_text())
                self.assertEqual(provenance['reference_date'], CYCLE.isoformat())
                self.assertEqual(provenance['downloaded_at'], retrieved.isoformat())
                self.assertEqual(provenance['kind'], 'copernicus-rolling-snapshot')
                self.assertEqual(provenance['reference_date_kind'], 'valid-time-origin')

    def test_recovery_rejects_missing_valid_times_without_publication(self):
        import copernicusmarine
        clock = type('Clock', (), {'now': staticmethod(lambda zone: datetime(2026, 12, 6, tzinfo=zone))})
        with tempfile.TemporaryDirectory() as work, patch.object(current, 'datetime', clock), \
             patch.object(current, 'credentials', return_value={'username': 'fixture', 'password': 'fixture'}), \
             patch.object(current, 'urlopen', side_effect=HTTPError('url', 404, 'missing', {}, None)), \
             patch.object(copernicusmarine, 'open_dataset', return_value=fixture().isel(time=slice(1, None))):
            path = Path(work) / 'incomplete.grib2'
            with self.assertRaisesRegex(current.ValidationError, 'Incomplete Copernicus forecast'):
                current.download('east_australia', CYCLE, path)
            self.assertFalse(path.exists())
            self.assertFalse(path.with_suffix('.source.json').exists())

    def test_credentials_fail_without_prompt(self):
        for env in ({}, {'COPERNICUSMARINE_SERVICE_USERNAME': 'fixture'},
                    {'COPERNICUSMARINE_SERVICE_PASSWORD': 'fixture'},
                    {'COPERNICUSMARINE_SERVICE_USERNAME': '', 'COPERNICUSMARINE_SERVICE_PASSWORD': 'fixture'}):
            with patch.dict(os.environ, env, clear=True):
                with self.assertRaises(current.ConfigurationError):
                    current.credentials()
        with patch.dict(os.environ, {'COPERNICUSMARINE_SERVICE_USERNAME': 'fixture-user',
                                     'COPERNICUSMARINE_SERVICE_PASSWORD': 'fixture-password'}, clear=True):
            self.assertEqual(current.credentials(), {'username': 'fixture-user', 'password': 'fixture-password'})

    def test_dateline_subset(self):
        import copernicusmarine
        clock = type('Clock', (), {'now': staticmethod(lambda zone: CYCLE)})
        west, east = fixture((179., 180.)), fixture((-180., -179.))
        with tempfile.TemporaryDirectory() as work, patch.object(current, 'datetime', clock), \
             patch.object(current, 'credentials', return_value={'username': 'fixture', 'password': 'fixture'}), \
             patch.object(copernicusmarine, 'open_dataset', side_effect=[west, east]) as subset:
            path = Path(work) / 'out.grib2'
            current.official_snapshot('tasman', CYCLE, path)
            current.validate_grib(path, CYCLE)
            self.assertEqual(subset.call_count, 2)
            self.assertEqual(subset.call_args_list[0].kwargs['maximum_longitude'], 180)
            self.assertEqual(subset.call_args_list[1].kwargs['minimum_longitude'], -180)
            self.assertTrue(subset.call_args.kwargs['raise_if_updating'])
            row = subprocess.check_output(['grib_get', '-w', 'count=1', '-p',
                 'Ni,longitudeOfFirstGridPointInDegrees,longitudeOfLastGridPointInDegrees', str(path)], text=True)
            self.assertEqual(row.strip(), '3 179 181')


if __name__ == '__main__':
    unittest.main()
