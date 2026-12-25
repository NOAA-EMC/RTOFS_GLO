#!/usr/bin/env python3
"""Verify dz_mom6.nc land masking and column-wise z* conservation against depth + ssh."""

import argparse
import numpy as np
from netCDF4 import Dataset


def read_hycom_depth_truncated(depth_a: str, idm: int, jdm: int) -> np.ndarray:
    """Read record 1 of HYCOM depth.a (big-endian float32 + 4096-word pad) and drop row j=jdm."""
    with open(depth_a, "rb") as f:
        raw = np.fromfile(f, dtype=">f4", count=idm * jdm)
    if raw.size != idm * jdm:
        raise ValueError(f"Short read from {depth_a}: got {raw.size}, expected {idm * jdm}")
    return np.array(raw.reshape((jdm, idm))[: jdm - 1, :], dtype=np.float64, copy=True)


def unmask_to_float64(ma_or_arr, fill_val=None, missing_val=None) -> np.ndarray:
    """Convert a netCDF4 MaskedArray/ndarray to plain float64 with masked/fill cells as NaN."""
    filled = np.ma.filled(ma_or_arr, np.nan)
    arr = np.array(filled, dtype=np.float64, copy=True)
    bad = ~np.isfinite(arr) | (np.abs(arr) >= 1e20)
    for fv in (fill_val, missing_val):
        if fv is not None:
            fval = float(np.asarray(fv).item())
            bad |= np.isclose(arr, fval, rtol=0.0, atol=1e-6 * max(1.0, abs(fval)))
    arr[bad] = np.nan
    return arr


def load_2d_field(nc_path: str, var_name: str) -> tuple[np.ndarray, float | None, float | None]:
    with Dataset(nc_path) as nc:
        var = nc.variables[var_name]
        fill = getattr(var, "_FillValue", None)
        missing = getattr(var, "missing_value", None)
        arr = unmask_to_float64(var[0, :, :], fill, missing)
    return (
        arr,
        float(np.asarray(fill).item()) if fill is not None else None,
        float(np.asarray(missing).item()) if missing is not None else None,
    )


def main() -> None:
    ap = argparse.ArgumentParser(description="Verify dz column conservation against depth + ssh.")
    ap.add_argument("--dz", required=True, help="Path to dz_mom6.nc")
    ap.add_argument("--ssh", required=True, help="Path to ssh_mom6.nc")
    ap.add_argument("--depth-a", required=True, help="Path to HYCOM regional.depth.a")
    ap.add_argument("--idm", type=int, default=4500)
    ap.add_argument("--jdm", type=int, default=3298)
    ap.add_argument("--atol", type=float, default=1e-3, help="Max allowed abs error (m) for float32 sums")
    args = ap.parse_args()

    ssh, ssh_fill, ssh_missing = load_2d_field(args.ssh, "ssh")

    with Dataset(args.dz) as nc:
        dz_var = nc.variables["dz"]
        dz_fill = getattr(dz_var, "_FillValue", None)
        dz_missing = getattr(dz_var, "missing_value", None)
        # Shape: (Time, z_l, yh, xh) -> take t=0
        dz_3d = unmask_to_float64(dz_var[0, :, :, :], dz_fill, dz_missing)

    all_masked_col = np.all(~np.isfinite(dz_3d), axis=0)
    dz_sum = np.nansum(dz_3d, axis=0)
    dz_sum = np.where(all_masked_col, np.nan, dz_sum)

    depth = read_hycom_depth_truncated(args.depth_a, args.idm, args.jdm)
    wet_depth = depth > 0.0
    target = depth + ssh

    valid = wet_depth & np.isfinite(ssh) & np.isfinite(dz_sum)
    diff = dz_sum[valid] - target[valid]
    abs_err = np.abs(diff)
    rel_err = abs_err / np.maximum(np.abs(target[valid]), 1e-12)

    p99_abs = float(np.percentile(abs_err, 99))
    max_abs = float(np.max(abs_err))
    rms_abs = float(np.sqrt(np.mean(diff ** 2)))
    p99_rel = float(np.percentile(rel_err, 99))
    max_rel = float(np.max(rel_err))

    dz_fill_out = float(np.asarray(dz_fill).item()) if dz_fill is not None else None
    dz_miss_out = float(np.asarray(dz_missing).item()) if dz_missing is not None else None

    print(f"ssh _FillValue={ssh_fill} (missing_value={ssh_missing})")
    print(f"dz  _FillValue={dz_fill_out} (missing_value={dz_miss_out})")
    print(f"Grid shape (yh, xh): {ssh.shape} | wet valid columns: {int(valid.sum())}")
    print(f"SSH wet min/max (m):    {np.nanmin(ssh):.6f} / {np.nanmax(ssh):.6f}")
    print(f"dz_sum wet min/max (m): {np.nanmin(dz_sum[valid]):.6f} / {np.nanmax(dz_sum[valid]):.6f}")
    print(f"p99 |sum(dz) - (depth+ssh)|: {p99_abs:.6e} m")
    print(f"rms |sum(dz) - (depth+ssh)|: {rms_abs:.6e} m")
    print(f"max |sum(dz) - (depth+ssh)|: {max_abs:.6e} m")
    print(f"p99 relative error:          {p99_rel:.6e}")
    print(f"max relative error:          {max_rel:.6e}")

    clipped = valid & (target <= 0.0)
    print(f"columns hitting depth+ssh<=0 guard: {int(clipped.sum())}")

    ssh_masked = ~np.isfinite(ssh)
    mismatch = int((ssh_masked != all_masked_col).sum())
    print(f"ssh vs dz land-mask mismatches:   {mismatch}")

    if max_abs > args.atol:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
