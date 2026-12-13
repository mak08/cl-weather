# cl-weather
Access weather forecasts (NOAA &amp; ECMWF)

Wrap a unit of work in `(cl-weather:with-forecast-access-context () ...)` to keep
missing GRIB files unavailable for that operation. The context is a fresh,
dynamically bound table discarded on exit, including error exits. A confirmed
missing file is remembered by its absolute physical file path, so combined-file
steps and direction fields share the decision. Repeated samples signal
`missing-forecast` without reopening the file or repeating its warning; existing
previous-cycle fallback remains in effect. A newly created file, even if another
operation puts its fields in the shared cache, stays missing in the original
context. A fresh context can use it immediately. Successful forecast caching
remains global; decoding errors and failures on existing files are not remembered.
Calls outside a context retain their existing behavior. Worker threads must
establish their own context or explicitly propagate the dynamic binding.

Regular latitude/longitude interpolation uses the first GRIB node, increments,
dimensions and scan directions. Regional grids may cross Greenwich or the
antimeridian; only global grids wrap the final cell back to the first column.
Boundary nodes remain sampleable without accessing a neighbour outside the array.
Queries outside coverage return four double-float zeros for vector fields, or
one double-float zero for scalar and direction fields. They do not constrain
the router's search area. AROME retains its bitmap-aware interpolation.

Interpolation regression tests are in `tests/interpolation-tests.cl`, loaded by
`asdf:test-system "cl-weather"`. They include offset regional grids such as IBI,
scan directions, longitude wrapping, edge nodes and out-of-region samples.

Download availability is shared across all sources. `cycle-for-run` selects UTC
run timestamps from `schedule-runs`, including daily and irregular schedules.
`latest-scheduled-cycle` and `publishing-cycles` read the run-specific
`dissem-start` and `dissem-end` metadata. Default completion/in-progress selectors,
startup recovery and recurring timers use this common logic. Startup recovers the
latest complete cycle and all publishing cycles, with duplicates removed. It does
not use routing-specific cycle-selection heuristics.

ECMWF routing cycle selection also uses these common defaults. IFS and
AIFS start at +5h45. Nominal completion (including a 30-minute safety margin)
is +8h04 for IFS 00/12Z and all AIFS runs, and +6h57 for IFS 06/18Z.
IFS currents share the IFS wind schedule. There are no separate IFS/AIFS
completion or in-progress timing implementations. Existing GFS, AROME and
Fairwinds routing selection policies remain specialized; they do not determine
download timing. URL construction, forecast step selection, transfer/retry
strategies and GRIB decoding retain their source-specific methods.

Scheduling tests cover every configured source, exact publication boundaries,
day rollover, overlapping windows, irregular run hours, metadata changes and
recurring timer callbacks. Tests use disposable stubs and never start downloads.

## East Australia currents (HYCOM alternative)

`hycom-east-australia-current` downloads an independent ESPC-D-V02 regional
surface-current forecast from [HYCOM's public NCSS service](https://www.hycom.org/dataserver/espc-d-v02/global-analysis).
It is **not confirmed to match Fairwinds**. As checked on 2026-12-04,
[Fairwinds' GRIB page](https://fairwinds.world/wind) advertises EAC elsewhere but
publishes no East Australia file; its old `global_east_australia_YYYYMMDD.grb2`
URL returns `NoSuchKey`. Its Agulhas/GGR crop extends only to about 33°S and
154°E and is not a full EAC substitute.

The HYCOM source uses a fixed daily 12Z run from the `FMRC_ESPC-D-V02_uv3z`
collection, with surface `water_u` and `water_v` in m/s. The subset is
140–165°E, 45–15°S, at the native 0.08° longitude / 0.04° latitude spacing,
sampled every six hours through +192 h when published. HYCOM can publish a run
incrementally, so a valid download may temporarily contain a shorter contiguous
horizon; cl-weather derives and uses that actual horizon. This covers eastern Australia,
Bass Strait and Tasmania. It is not a Trans-Tasman/New Zealand dataset.
NCSS returns NetCDF, converted to a paired U/V GRIB2 file for existing router
and browser readers. Land/missing vectors become zero flow. Coordinates retain
the regular native grid with float32 metadata noise removed. A missing time,
wrong depth/units, invalid grid or implausible velocity rejects the download;
only a completely converted file is atomically published.

Runtime requirements are **python3, numpy, libnetcdf and libeccodes**, including
the ecCodes `regular_ll_sfc_grib2` sample. No additional Python GIS packages or
account are needed. The Python converter is embedded when compiling the Lisp
source, so a saved executable does not need the build checkout. It is also
available standalone:

```sh
python3 tools/hycom-current.py --cycle 2026-12-03T12:00:00Z --output /tmp/hycom.grib2
```

Daily downloads use the normal weather scheduler, with a conservative +18–24 h
publication window (not a provider SLA). Routing selects the newest downloaded
unexpired run, falling back by whole days. The provider can delay or skip runs;
no Fairwinds file is silently substituted. Downloads are serialized with a file
lock because HYCOM requests one concurrent NCSS connection per IP. Separate
installations sharing a public IP must coordinate their download times.
Outside the region, existing current interpolation returns zero; beyond the
forecast horizon, the existing regional-source policy holds the final field.

Validation: `python3 tests/hycom-converter-tests.py` (also requires `ncgen` and
`grib_get`); load `tests/hycom-current-tests.cl` after cl-weather and call
`(cl-weather::test-hycom-current)`. The converter tests check packed NetCDF scale
factors, missing-vector pairs, times, surface selection and incomplete forecasts.

## Copernicus regional currents

Bitsailor’s Currents selector includes **Copernicus East Australia**, **Copernicus Kuroshio** and **Copernicus Tasman**. These sources first request the dated regional GRIB from Fairwinds. If the object is absent, they can download the official Copernicus Global dataset `cmems_mod_glo_phy-cur_anfc_0.083deg_PT6H-i`, subset the near-surface `uo`/`vo` fields and convert them to GRIB2.

Fairwinds' public download history was checked on 2026-12-05: the latest listed files for these three regions were dated 2026-11-19. They are accessible but too old for current routing. The official fallback requires a free [Copernicus Marine account](https://data.marine.copernicus.eu/register). It is a snapshot of the rolling official dataset, **not a guarantee of the same model issuance or values used by Fairwinds**. The download origin and retrieval time are stored beside each GRIB in a `.source.json` file. Startup recovery can retrieve past reference dates from the current rolling dataset when Fairwinds files are absent. Those snapshots may contain revised values rather than the original issuance. Their `.source.json` records `kind: copernicus-rolling-snapshot`, the requested `reference_date`, `reference_date_kind: valid-time-origin`, and `downloaded_at`. Recovery requests the original valid-time interval and still requires all 29 frames; it does not shift today's fields backward or change routing eligibility.

Use the existing Python 3 installation to install the Toolbox into an isolated environment from the **cl-weather directory**:

```sh
make install-copernicus
make check-copernicus
make test-copernicus
```

The install target uses `PYTHON` (default `python3`) to create **`cl-weather/local/copernicus`**, then installs the pinned Toolbox requirements. It does not install another Python or modify system Python packages. Override `COPERNICUS_VENV` to use another environment location. The check and test targets work offline and do not require credentials. System ecCodes, its samples and the `grib_get` command must already be installed.

Configure the service environment as described in the [Bitsailor README](../Bitsailor/README.md#copernicus-regional-currents), pointing `BITSAILOR_COPERNICUS_PYTHON` to this environment’s interpreter. Credentials use `COPERNICUSMARINE_SERVICE_USERNAME` and `COPERNICUSMARINE_SERVICE_PASSWORD`; no credentials file or login command is needed.

Downloads start at **10:00 UTC**, with up to 180 attempts one minute apart for transient errors; today’s daily reference becomes active at **12:00 UTC**. The configured publication/recovery window extends through 15:00 UTC. Missing files retain the normal previous-day fallback. A direct download requires all 29 six-hourly frames from hour 0 through hour 168 before publishing the local file; Fairwinds files use their actual available three-/six-hour steps.

| Region | Longitude | Latitude |
|---|---|---|
| East Australia | 141°E–162°E | 45°S–13°S |
| Kuroshio | 111°E–150°E | 20°N–55°N |
| Tasman | 143°E–170°W, across the date line | 48°S–30°S |

These bounds match the historical Fairwinds GRIBs. Direct snapshots retain the native regular grid (allowing up to 4e-5 degrees of float32 coordinate noise), use the top ocean level (within 1 m), and encode eastward/northward velocities in m/s. If either component is missing, both are set to zero, matching the existing current policy.

Local validation failures are included in retry logs; external service exception details remain hidden to protect credentials. The converter is embedded in compiled Lisp code: after changing it, force recompilation of `cl-weather` and rebuild/restart the deployed Bitsailor image. Updating the standalone Python file alone does not update an existing saved image.

Manual download after account setup, from the **cl-weather directory**, with the credentials exported:

```sh
local/copernicus/bin/python tools/copernicus-current.py \
  --region east_australia --date YYYYMMDD \
  --output weather/copernicus-east-australia/YYYYMMDD/copernicus-east-australia.YYYYMMDD.grib2
```

Use `kuroshio` or `tasman` and the matching cache directory for the other regions. Check the service's configured GRIB directory before choosing the output path. Offline converter tests are in `tests/copernicus-converter-tests.py`; run them with the same Python environment. Product and API references: [Copernicus Global access](https://data.marine.copernicus.eu/product/GLOBAL_ANALYSISFORECAST_PHY_001_024/services), [Toolbox API](https://toolbox-docs.marine.copernicus.eu/en/stable/python-interface.html), [credential setup](https://toolbox-docs.marine.copernicus.eu/en/stable/usage/login-usage.html).

## Download retention

`(cleanup-cycles :dry-run nil)` recursively removes cached files whose last
modification time is more than 72 hours ago, across all datasource directories
and the legacy archive. No forecast steps are archived or exempted. Download
sidecars and abandoned partial files follow the same retention; persistent
`.lock` files remain in place. Empty directories are pruned, keeping the cache
root. Bitsailor runs cleanup at startup and then hourly at minute 20.
`(cleanup-cycles)` only logs candidates and changes nothing.

Keep test forecasts outside `*grib-directory*`. Synthetic tests use temporary
folders; Bitsailor's optional captured wave fixture lives in
`Bitsailor/tests/fixtures/weather/`.
