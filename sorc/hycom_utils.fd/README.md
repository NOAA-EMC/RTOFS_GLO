# hycom_utils.fd

Self-contained Fortran 90 utilities for verifying RTOFS/HYCOM archives against static bathymetry and extracting MOM6-compatible NetCDF fields (`ssh` and `z*` layer thicknesses `dz`) on the symmetric tripole grid.

## Background & Provenance

Selected routines were adapted from [HYCOM-tools](https://github.com/HYCOM/HYCOM-tools/tree/master) (Nov 09, 2026) without pulling in a large submodule. Legacy sources (`getdat.f`, `horout_nc.f`, `mod_plot.F`, `stmt_fns_*.h`, etc.) were retired in favor of a standalone codebase with no dependencies on `bacio`, `w3nco`, or C wrappers.

- Direct-access `.a`/`.b` I/O: Parse `.b` metadata after the `field ... time step` header line to locate exact record indices, avoiding full-archive sequential scans.
- MOM6 symmetric tripole truncation: Match legacy `h2m_p` (`nx = idm`, `ny = jdm - 1`), dropping the northernmost seam row (`j = jdm`).
- NetCDF & `ncview` compatibility: Write `64bit_offset` NetCDF files using `NF90_FILL_REAL`, `nf90_def_var_fill(..., NF90_FILL, fill_val)`, `_FillValue`, and `missing_value` so land and non-finite cells mask cleanly.
- Consolidated diagnostics: Adapt bathymetry checks from [hycom_archive_sea_ok.F](https://github.com/HYCOM/HYCOM-tools/blob/master/bin/hycom_archive_sea_ok.F) into `hycom_io_utils`.

## Directory Contents

| File | Description |
| :--- | :--- |
| `hycom_io_utils.F90` | Direct-access `.a` I/O, `.b` metadata/record lookup, bathymetry anomaly writers, `smooth`/`itype` validation & logging, `h2m_p` row truncation (`1..jdm-1`), `z*` interfaces/thicknesses, and NetCDF writers. |
| `check_hycom_archive_bathymetry.F90` | Compares archive layer thicknesses against `regional.depth.[ab]`, writes binary and NetCDF anomaly maps, and optionally writes corrected `regional.depth.[ab]`. |
| `archv2mom6z.F90` | Extracts `ssh` and SSH-coupled `z*` layer thicknesses (`dz` / `h`) onto `(xh, yh, Time)` and `(xh, yh, z_l, Time)` with `--smooth` and `--itype`. |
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

### Extract `ssh` and `z*` `dz`

```bash
archv2mom6z <var> <archv.a> <depth.a> <grid.a> <depths.in> <out.nc> [--smooth 0|1] [--itype 0..3]
```

- `ssh`: Sea surface height in meters on `(xh, yh, Time)` (`4500 x 3297`).
- `dz` (or `h`): SSH-coupled `z*` layer thicknesses in meters on `(xh, yh, z_l, Time)` (`4500 x 3297 x kz`).

### SSH & `z*` Coupling

1. SSH conversion: Wet cells convert `srfhgt` (`m * g`) to meters via `eta = srfhgt / (thref * g_hycom)`, with `thref = 1e-3` and `g_hycom = 9806.0`.
2. Interfaces (`compute_zstar_interfaces`): Builds `kz + 1` interfaces from `z_levels` (`z_if(1) = 0.0`, interior midpoints, bottom extrapolation).
3. Layer thicknesses (`compute_zstar_dz`): Computes `h_eff = depth + eta` and `s_star = h_eff / depth`, clips stretched interfaces at `h_eff` for partial bottom steps, truncates `1..jdm-1`, and masks land with `NF90_FILL_REAL`.

### Batch Run & Verification

```bash
./run_archv2mom6z.sh "ssh dz" 0 1

ml intel ve/rtofs
./verify_dz_conservation.py \
  --dz /lfs/h2/emc/stmp/santha.akella/test_init/work_dir_dz/dz_mom6.nc \
  --ssh /lfs/h2/emc/stmp/santha.akella/test_init/work_dir_ssh/ssh_mom6.nc \
  --depth-a /lfs/h1/ops/prod/packages/rtofs.v2.5.5/fix/rtofs_glo.navy_0.08.regional.depth.a
```

Planned future extensions (conservative `layer2c_*` remapping for `temp`/`saln` and transport-conserving staggered `u`/`v` remapping) are not yet wired into `archv2mom6z.F90`.

## `archv2mom6z` Pipeline Flowchart

```text
[CLI Args: <var> <archv.a> <depth.a> <grid.a> <depths.in> <out.nc> + optional smooth, itype]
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
[Direct-access .b-indexed reads from archv.a: thknss, srfhgt, requested var (+ ubaro/vbaro)]
        |
        v
[Total currents (u + ubaro, v + vbaro on staggered faces, un-rotated) & dp -> meters]
        |
        v
[Optional 2D smoothing (if smooth == 1)]
        |
        +---> [ssh]: remove top row -> map to h-grid -> write single-var .nc (NF90_NOFILL)
        |
        +---> [dz / h]: compute z* interfaces & thicknesses -> remove top row -> write .nc
        |
        +---> [temp, saln]: remap via layer2c_* onto z* interfaces -> remove top row -> write .nc
        |
        +---> [u, v]: remap via layer2c_* using pre-computed z* dz (transport-conserving)
                      -> remove top row -> write .nc
```
