"""Offline conversion regressions. Requires ncgen/grib_get plus runtime libraries."""
import io
import sys
from unittest.mock import patch
import importlib.util
from datetime import datetime, timezone
from pathlib import Path
import subprocess
import tempfile
import unittest
import numpy as np

spec = importlib.util.spec_from_file_location('hycom', Path(__file__).parents[1] / 'tools/hycom-current.py')
hycom = importlib.util.module_from_spec(spec)
spec.loader.exec_module(hycom)
CYCLE = datetime(2026, 12, 3, 12, tzinfo=timezone.utc)
CDL = '''netcdf currents {
dimensions: time=2; depth=1; lat=2; lon=2;
variables:
 double time(time); time:units="hours since 2026-12-03 12:00:00 UTC";
 double depth(depth); double lat(lat); double lon(lon);
 short water_u(time,depth,lat,lon); water_u:units="m/s";
 water_u:_FillValue=-30000s; water_u:scale_factor=0.001;
 short water_v(time,depth,lat,lon); water_v:units="m/s";
 water_v:_FillValue=-30000s; water_v:scale_factor=0.001;
data:
 time=0,6; depth=0; lat=-34.04,-34; lon=151,151.08;
 water_u=1000,2000,-30000,4000, 1000,1000,1000,1000;
 water_v=-1000,-30000,3000,4000, -1000,-1000,-1000,-1000;
}'''

class ConversionTests(unittest.TestCase):
    def fixture(self, path, text=CDL):
        cdl = path.with_suffix('.cdl'); cdl.write_text(text)
        subprocess.run(['ncgen','-o',str(path),str(cdl)],check=True)

    def test_scaled_components_missing_pairs_and_time(self):
        with tempfile.TemporaryDirectory() as work:
            source, output = Path(work)/'in.nc', Path(work)/'out.grib2'
            self.fixture(source)
            nc = hycom.NetCDF(source)
            try:
                self.assertTrue(np.isnan(nc.read('water_u')[0,0,1,0]))
                self.assertEqual(nc.read('water_u')[0,0,0,1],2)
            finally: nc.close()
            hycom.convert(source,output,CYCLE,[0,6])
            lines = subprocess.check_output(['grib_get','-p',
                'dataDate,dataTime,forecastTime,discipline,parameterCategory,parameterNumber,min,max',str(output)],text=True).splitlines()
            self.assertEqual(len(lines),4)
            self.assertEqual(lines[0].split()[:6],['20261203','1200','0','10','1','2'])
            self.assertEqual(lines[2].split()[:6],['20261203','1200','6','10','1','2'])
            self.assertEqual(float(lines[0].split()[-2]),0)
            # Missing V at the second point must also zero its otherwise valid U.
            values = subprocess.check_output(['grib_get','-l','-34.04,151.08,1','-w','forecastTime=0,parameterNumber=2',str(output)],text=True)
            self.assertEqual(float(values.strip()),0)

    def test_reject_incomplete_or_wrong_units(self):
        with tempfile.TemporaryDirectory() as work:
            source, output = Path(work)/'in.nc', Path(work)/'out.grib2'
            self.fixture(source)
            with self.assertRaisesRegex(ValueError,'forecast steps'):
                hycom.convert(source,output,CYCLE,[0,6,12])
            self.assertFalse(output.exists())
            self.fixture(source,CDL.replace('"m/s"','"knots"'))
            with self.assertRaisesRegex(ValueError,'m/s'):
                hycom.convert(source,output,CYCLE,[0,6])

    def test_accept_incrementally_published_forecast(self):
        with tempfile.TemporaryDirectory() as work:
            source, output = Path(work)/'in.nc', Path(work)/'out.grib2'
            data = CDL.replace('time=2;', 'time=7;').replace(
                'time=0,6;', 'time=0,6,12,18,24,30,36;')
            data = data.replace(
                '1000,2000,-30000,4000, 1000,1000,1000,1000',
                ','.join(['1000'] * 28))
            data = data.replace(
                '-1000,-30000,3000,4000, -1000,-1000,-1000,-1000',
                ','.join(['-1000'] * 28))
            self.fixture(source, data)
            hycom.convert(source, output, CYCLE)
            steps = subprocess.check_output(
                ['grib_get', '-p', 'forecastTime', str(output)], text=True
            ).splitlines()
            self.assertEqual(len(steps), 14)
            self.assertEqual(steps[-1], '36')

    def test_download_catalog_and_atomic_publication(self):
        with tempfile.TemporaryDirectory() as work:
            source, output = Path(work)/'in.nc', Path(work)/'date/out.grib2'
            data = CDL.replace('time=2;', 'time=33;').replace('time=0,6;', 'time=' + ','.join(map(str, range(0,193,6))) + ';')
            data = data.replace('1000,2000,-30000,4000, 1000,1000,1000,1000', ','.join(['1000']*132))
            data = data.replace('-1000,-30000,3000,4000, -1000,-1000,-1000,-1000', ','.join(['-1000']*132))
            self.fixture(source, data)
            catalog = b'<catalog><dataset urlPath="FMRC_ESPC-D-V02_uv3z/runs/FMRC_ESPC-D-V02_uv3z_RUN_2026-12-03T12:00:00Z"/></catalog>'
            with patch.object(sys, 'argv', ['hycom', '--cycle', '2026-12-03T12:00:00Z', '--output', str(output)]):
                with patch.object(hycom, 'urlopen', side_effect=[io.BytesIO(catalog), io.BytesIO(source.read_bytes())]):
                    hycom.main()
                original = output.read_bytes()
                self.assertEqual(original[:4], b'GRIB')
                lines = subprocess.check_output(['grib_get','-p','forecastTime',str(output)],text=True).splitlines()
                self.assertEqual(len(lines),66)
                self.assertEqual(lines[-1], '192')
                with patch.object(hycom, 'urlopen', return_value=io.BytesIO(b'<catalog/>')):
                    with self.assertRaisesRegex(ValueError, 'not published'):
                        hycom.main()
                self.assertEqual(output.read_bytes(),original)

    def test_explicit_run_and_surface_subset(self):
        url=hycom.source_url(CYCLE)
        self.assertIn('RUN_2026-12-03T12:00:00Z?',url)
        self.assertIn('vertCoord=0',url)
        self.assertIn('south=-45',url)
        self.assertIn('timeStride=2',url)

if __name__ == '__main__': unittest.main()
