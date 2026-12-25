# hycom_utils.fd

Self-contained Fortran 90 utilities for verifying RTOFS/HYCOM archives against static bathymetry and extracting MOM6-compatible NetCDF fields (`ssh`, `z*` layer thicknesses `dz`, and conservatively remapped `temp` / `saln`) on the symmetric tripole grid.

## Background & Provenance

Selected routines were adapted from [HYCOM-tools](https://github.com/HYCOM/HYCOM-tools/tree/master) (Nov 09, 2026) without pulling in a large submodule. Legacy sources (`getdat.f`, `horout_nc.f`, `mod_plot.F`, `stmt_fns_*.h`, etc.) were retired in favor of a standalone codebase with no dependencies on `bacio`, `w3nco`, or C wrappers.

- Direct-access `.a`/`.b` I/O: Parse `.b` metadata after the `field ... time step` header line to locate exact record indices (including `find_archv_layer_record` for `=`-delimited per-layer entries), avoiding full-archive sequential scans.
- MOM6 symmetric tripole truncation: Match legacy `h2m_p` (`nx = idm`, `ny = jdm - 1`), dropping the northernmost seam row (`j = jdm`).
- NetCDF & `ncview` compatibility: Write `64bit_offset` NetCDF files using `NF90_FILL_REAL`, `nf90_def_var_fill(..., NF90_FILL, fill_val)`, `_FillValue`, and `missing_value` so land and non-finite cells mask cleanly.
- Conservative tracer remapping: `remap_column_layer2c` adapts `layer2c` from [HYCOM-tools `layer2z.f`](https://github.com/HYCOM/HYCOM-tools/blob/682ecaa0c464b85341f6be76275bf82db916823f/archive/src/layer2z.f#L641) onto SSH-coupled `z*` layers.
- Consolidated diagnostics: Adapt bathymetry checks from [hycom_archive_sea_ok.F](https://github.com/HYCOM/HYCOM-tools/blob/master/bin/hycom_archive_sea_ok.F) into `hycom_io_utils`.

## Directory Contents

| File | Description |
| :--- | :--- |
| `hycom_io_utils.F90` | Direct-access `.a` I/O, `.b` metadata/record & per-layer lookup (`find_archv_layer_record`), bathymetry anomaly writers, `smooth`/`itype` validation & logging, `h2m_p` row truncation (`1..jdm-1`), `z*` interfaces/thicknesses (with `k == kz` trench closure), `remap_column_layer2c`, and NetCDF writers (`write_ssh_nc`, `write_dz_nc`, `write_tracer_nc`). |
| `check_hycom_archive_bathymetry.F90` | Compares archive layer thicknesses against `regional.depth.[ab]`, writes binary and NetCDF anomaly maps, and optionally writes corrected `regional.depth.[ab]`. |
| `archv2mom6z.F90` | Extracts `ssh`, SSH-coupled `z*` layer thicknesses (`dz` / `h`), and remapped `temp` / `saln` (with `--lowest-temp` floor) onto MOM6 NetCDF grids with `--smooth` and `--itype`. |
| `rtofs_glo_glorys_depths.in` | Target vertical grid specification (`kz` and nominal cell-center depths). |
| `CMakeLists.txt` | CMake configuration targeting Intel Fortran and NetCDF (`-convert big_endian -assume byterecl`). |
| `build_all.sh` | Compiles and installs `check_hycom_archive_bathymetry` and `archv2mom6z` into `../../exec/`. |

## Environment & Build (WCOSS2)

```bash
# Build and run archv2mom6z
module reset
module load intel netcdf

# Python verification scripts
ml intel ve/rtofs
```

From `sorc/hycom_utils.fd/`, run `./build_all.sh` to install executables into `../../exec/`.

## Usage

### Bathymetry Consistency Check

```bash
check_hycom_archive_bathymetry <archv.a> <depth.a> <anom.a> [corrected_depth.a]
```

### Extract `ssh`, `z*` `dz`, Tracers (`temp`, `saln`), and Currents (`u`, `v`)

```bash
archv2mom6z <var> <archv.a> <depth.a> <grid.a> <depths.in> <out.nc> [--smooth 0|1] [--itype 0..3] [--lowest-temp VAL]
```

- `ssh`: Sea surface height (m) on `(xh, yh, Time)` (`4500 x 3297`).
- `dz` / `h`: SSH-coupled `z*` layer thicknesses (m) on `(xh, yh, z_l, Time)` (`4500 x 3297 x kz`).
- `temp` (`tem`): `layer2c`-remapped potential temperature (`degC`) on `(xh, yh, z_l, Time)` with `--lowest-temp` floor (default `-2.0`).
- `saln` (`sal`): `layer2c`-remapped salinity (`psu`) on `(xh, yh, z_l, Time)`.
- `u`: Total zonal current (`m s-1`), `u-vel. + u_btrop` (`artype == 1`), face-averaged `dp`/`dz` remapped via `layer2c`, on `(xq, yh, z_l, Time)` (`4500 x 3297 x kz`).
- `v`: Total meridional current (`m s-1`), `v-vel. + v_btrop` (`artype == 1`), face-averaged `dp`/`dz` remapped via `layer2c`, on `(xh, yq, z_l, Time)` (`4500 x 3297 x kz`).

### SSH & `z*` Coupling

1. SSH conversion: Wet cells convert `srfhgt` (`m * g`) to meters via `eta = srfhgt / (thref * g_hycom)`, with `thref = 1e-3` and `g_hycom = 9806.0`.
2. Interfaces (`compute_zstar_interfaces`): Builds `kz + 1` interfaces from `z_levels` (`z_if(1) = 0.0`, interior midpoints, bottom extrapolation).
3. Layer thicknesses (`compute_zstar_dz`): Computes `h_eff = depth + eta` and `s_star = h_eff / depth`, clips stretched interfaces at `h_eff` for partial bottom steps, closes the bottom layer `k == kz` at `h_eff` so abyssal trenches conserve `sum(dz) == depth + ssh`, truncates `1..jdm-1`, and masks land with `NF90_FILL_REAL`.

### Batch Run & Verification

```bash
./run_archv2mom6z.sh "ssh dz temp saln" 0 1

ml intel ve/rtofs
./verify_dz_conservation.py \
  --dz /lfs/h2/emc/stmp/santha.akella/test_init/work_dir_dz/dz_mom6.nc \
  --ssh /lfs/h2/emc/stmp/santha.akella/test_init/work_dir_ssh/ssh_mom6.nc \
  --depth-a /lfs/h1/ops/prod/packages/rtofs.v2.5.5/fix/rtofs_glo.navy_0.08.regional.depth.a

./verify_tracer_conservation.py \
  --archv-a /lfs/h1/ops/prod/com/rtofs/v2.5/rtofs.20261223/rtofs_glo.t00z.n00.archv.a \
  --depth-a /lfs/h1/ops/prod/packages/rtofs.v2.5.5/fix/rtofs_glo.navy_0.08.regional.depth.a \
  --dz-nc /lfs/h2/emc/stmp/santha.akella/test_init/work_dir_dz/dz_mom6.nc \
  --temp-nc /lfs/h2/emc/stmp/santha.akella/test_init/work_dir_temp/temp_mom6.nc \
  --saln-nc /lfs/h2/emc/stmp/santha.akella/test_init/work_dir_saln/saln_mom6.nc \
  --anom-nc /lfs/h2/emc/stmp/santha.akella/test_init/work_dir/depth_anom.nc
```

Verified on `rtofs.20261223` (`t00z.n00`): `dz` column conservation reached `max |sum(dz) - (depth+ssh)| = 2.44e-4 m` across `8,954,556` wet columns with `0` land-mask mismatches; `temp` floored `70,113` wet cells to `-2.0` °C (from `-6.17673` °C raw min).

Planned future extension: transport-conserving staggered `u`/`v` remapping (`u + ubaro`, `v + vbaro`) is not yet wired into `archv2mom6z.F90`.

## Known Issues & Archive Caveats

- **Operational RTOFS bathymetry mismatches (`rtofs.20261223`):** `check_hycom_archive_bathymetry` flags 25 archive-vs-bathymetry depth mismatches (27 cells above `0.001 m` in `depth_anom.nc`, up to `759.5 m` column-thickness discrepancy) with `ARCHIVE LAND/SEA is OK`. These are upstream archive anomalies rather than `layer2c` or `z*` bugs; pass `--anom-nc work_dir/depth_anom.nc` to `verify_tracer_conservation.py` to report excluded metrics alongside the full wet-column check.
- **Cold-bias abyssal floor (`--lowest-temp`):** Flooring `temp < -2.0` °C (`70,112`–`70,113` wet cells on `rtofs.20261223`) is a non-conservative safeguard that shifts the global heat integral by `~+3.5e-3%`.

## `archv2mom6z` Pipeline Flowchart

```text
[CLI Args: <var> <archv.a> <depth.a> <grid.a> <depths.in> <out.nc> + smooth, itype, lowest-temp]
        |
        v
[Read depths.in: kz + target z levels (ignore legacy smooth/itype lines)]
        |
        v
[Read archv.b metadata (idm, jdm, kdm, nsurf, nlay, iexpt, yrflag, time)]
        |
        v
[Read full depth.a (idm x jdm) & set land mask (spval)]
        |
        v
[Log bathymetry check note: use check_hycom_archive_bathymetry (skip duplicate check)]
        |
        v
[Direct-access .b-indexed reads from archv.a: srfhgt (+ thknss & temp/salin for tracers)]
        |
        v
[Optional 2D smoothing hook (if smooth == 1, 3D only)]
        |
        +---> [ssh]: remove top row -> map to h-grid -> write single-var .nc (NF90_NOFILL)
        |
        +---> [dz / h]: compute z* interfaces & thicknesses -> remove top row -> write .nc
        |
        +---> [temp, saln]: remap via layer2c onto z* dz -> remove top row
        |               -> floor temp < lowest-temp (default -2.0 C) -> write .nc
        |
        +---> [u, v]: add u_btrop/v_btrop -> face-avg dp & dz -> remap via layer2c
                        -> map_u/v_drop_top_row -> write .nc on (xq, yh) / (xh, yq)
```
