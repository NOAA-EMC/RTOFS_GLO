#!/usr/bin/env python3
"""Verify column-integrated temp/saln conservation against HYCOM thknss and quantify -2 C floor impact."""

import argparse
import re
import numpy as np
from netCDF4 import Dataset

G_HYCOM = 9806.0
SPVAL_THRESH = 0.5 * (2.0**100)


def parse_archv_b_records(archv_b: str) -> list[tuple[int, str, int]]:
    """Return 1-based (rec_idx, field_name, layer_idx) entries after the header line."""
    records = []
    past_header = False
    rec_idx = 0
    occ = {}

    with open(archv_b, "r", errors="replace") as f:
        for raw in f:
            line = raw.strip()
            if not past_header:
                if "field" in line and "time step" in line:
                    past_header = True
                continue
            if not line:
                continue

            rec_idx += 1
            m = re.match(r"^([A-Za-z0-9_]+)\s*=\s*([-\d]+)\s+([+-]?\d+(?:\.\d+)?)\s+(\d+)", line)
            if m:
                name = m.group(1)
                layer = int(m.group(4))
            else:
                name = line.split()[0]
                occ[name] = occ.get(name, 0) + 1
                layer = occ[name]
            records.append((rec_idx, name, layer))
    return records


def read_hycom_record(archv_a: str, rec_idx: int, idm: int, jdm: int, npad: int) -> np.ndarray:
    """Read 1-based direct-access HYCOM .a record and truncate to j=1..jdm-1."""
    rec_words = idm * jdm + npad
    offset_bytes = (rec_idx - 1) * rec_words * 4
    with open(archv_a, "rb") as f:
        f.seek(offset_bytes)
        raw = np.fromfile(f, dtype=">f4", count=idm * jdm)
    if raw.size != idm * jdm:
        raise ValueError(f"Short read at record {rec_idx}: got {raw.size}, expected {idm * jdm}")
    return np.array(raw.reshape((jdm, idm))[: jdm - 1, :], dtype=np.float64, copy=True)


def read_depth_truncated(depth_a: str, idm: int, jdm: int, npad: int) -> np.ndarray:
    return read_hycom_record(depth_a, 1, idm, jdm, npad)


def unmask_float64(ma_or_arr, fill_val=None) -> np.ndarray:
    arr = np.array(np.ma.filled(ma_or_arr, np.nan), dtype=np.float64, copy=True)
    bad = ~np.isfinite(arr) | (np.abs(arr) >= 1e20)
    if fill_val is not None:
        fv = float(np.asarray(fill_val).item())
        bad |= np.isclose(arr, fv, rtol=0.0, atol=1e-6 * max(1.0, abs(fv)))
    arr[bad] = np.nan
    return arr


def load_mom6_3d(nc_path: str, var_name: str) -> np.ndarray:
    with Dataset(nc_path) as nc:
        v = nc.variables[var_name]
        fv = getattr(v, "_FillValue", None)
        return unmask_float64(v[0, :, :, :], fv)


def load_anom_mask(anom_nc: str, expected_shape: tuple[int, int], tol: float) -> tuple[np.ndarray, int]:
    """Return boolean mask of columns with NO bathymetry anomaly, plus flagged count."""
    with Dataset(anom_nc) as nc:

        candidates = ("depth_anom", "anom", "dz_anom", "bathy_anom")
        var_name = next((k for k in candidates if k in nc.variables), None)
        if var_name is None:
            # Fallback to first non-coordinate variable
            coord_names = set(nc.dimensions.keys())
            var_name = next(k for k in nc.variables.keys() if k not in coord_names)

        v = nc.variables[var_name]
        fv = getattr(v, "_FillValue", None)
        raw = v[0, :, :] if v.ndim == 3 else v[:, :]
        anom = unmask_float64(raw, fv)

        if anom.shape == (expected_shape[0] + 1, expected_shape[1]):
          anom = anom[: expected_shape[0], :]
        if anom.shape != expected_shape:
          raise ValueError(f"Anomaly shape {anom.shape} != expected {expected_shape} in {anom_nc}")

    if anom.shape != expected_shape:
        raise ValueError(f"Anomaly shape {anom.shape} != expected {expected_shape} in {anom_nc}")

    flagged = np.isfinite(anom) & (np.abs(anom) > tol)
    return ~flagged, int(flagged.sum())


def collect_layer_map(records: list[tuple[int, str, int]], field: str) -> dict[int, int]:
    return {layer: rec for rec, name, layer in records if name == field}


def summarize_integral(
    label: str,
    src_int: np.ndarray,
    dst_int: np.ndarray,
    wet_mask: np.ndarray,
    src_int_floored: np.ndarray | None = None,
    lowest_temp: float = -2.0,
    dz_3d: np.ndarray | None = None,
    dst_3d: np.ndarray | None = None,
) -> None:
    valid = wet_mask & np.isfinite(src_int) & np.isfinite(dst_int)
    diff = dst_int[valid] - src_int[valid]
    abs_err = np.abs(diff)
    denom = np.maximum(np.abs(src_int[valid]), 1e-12)
    rel_err = abs_err / denom

    print(f"\n=== {label} Column-Integral Check ===")
    print(f"Wet valid columns:      {int(valid.sum())}")
    print(f"p99 |dst - src| int:    {np.percentile(abs_err, 99):.6e}")
    print(f"rms |dst - src| int:    {np.sqrt(np.mean(diff**2)):.6e}")
    print(f"max |dst - src| int:    {np.max(abs_err):.6e}")
    print(f"p99 relative error:     {np.percentile(rel_err, 99):.6e}")
    print(f"max relative error:     {np.max(rel_err):.6e}")

    if src_int_floored is not None and dz_3d is not None and dst_3d is not None:
        clipped_cells = np.isfinite(dst_3d) & np.isfinite(dz_3d) & (dst_3d <= lowest_temp + 1e-6)
        n_cells = int(clipped_cells.sum())
        affected_cols = np.any(clipped_cells, axis=0) & valid
        floor_delta_col = dst_int - src_int_floored
        global_src_sum = float(np.nansum(src_int_floored[valid]))
        global_dst_sum = float(np.nansum(dst_int[valid]))
        global_shift = global_dst_sum - global_src_sum
        pct_shift = 100.0 * global_shift / max(abs(global_src_sum), 1e-12)

        print(f"Cells at/near floor ({lowest_temp:.1f} C): {n_cells} (expected ~70112 if un-remapped)")
        print(f"Affected wet columns:   {int(affected_cols.sum())}")
        print(f"Global sum(dp*T) raw:   {global_src_sum:.6e}")
        print(f"Global sum(dz*T) out:   {global_dst_sum:.6e}")
        print(f"Floor heat-int shift:   {global_shift:+.6e} ({pct_shift:+.6e}%)")
        if np.any(affected_cols):
            d_aff = floor_delta_col[affected_cols]
            print(f"Affected col delta min/med/max: {np.min(d_aff):+.3e} / {np.median(d_aff):+.3e} / {np.max(d_aff):+.3e}")


def main() -> None:
    ap = argparse.ArgumentParser(description="Verify tracer column integrals vs HYCOM thknss.")
    ap.add_argument("--archv-a", required=True)
    ap.add_argument("--depth-a", required=True)
    ap.add_argument("--dz-nc", required=True)
    ap.add_argument("--temp-nc", required=True)
    ap.add_argument("--saln-nc", required=True)
    ap.add_argument("--anom-nc", default=None, help="Optional depth_anom.nc to also report excluded metrics")
    ap.add_argument("--anom-tol", type=float, default=1e-3, help="Abs anomaly threshold (m) for exclusion")
    ap.add_argument("--idm", type=int, default=4500)
    ap.add_argument("--jdm", type=int, default=3298)
    ap.add_argument("--lowest-temp", type=float, default=-2.0)
    args = ap.parse_args()

    archv_b = args.archv_a[:-2] + ".b" if args.archv_a.endswith(".a") else args.archv_a + ".b"
    padding = 4096
    npad = padding - (args.idm * args.jdm) % padding
    if npad == padding:
        npad = 0

    records = parse_archv_b_records(archv_b)
    dp_recs = collect_layer_map(records, "thknss")
    temp_recs = collect_layer_map(records, "temp")
    saln_recs = collect_layer_map(records, "salin")
    kdm = len(dp_recs)

    depth = read_depth_truncated(args.depth_a, args.idm, args.jdm, npad)
    wet_col = depth > 0.0

    dz_3d = load_mom6_3d(args.dz_nc, "dz")
    temp_3d = load_mom6_3d(args.temp_nc, "temp")
    saln_3d = load_mom6_3d(args.saln_nc, "saln")

    dp_sum = np.zeros_like(depth)
    src_t_int = np.zeros_like(depth)
    src_t_int_floor = np.zeros_like(depth)
    src_s_int = np.zeros_like(depth)

    for l in range(1, kdm + 1):
        dp_m = read_hycom_record(args.archv_a, dp_recs[l], args.idm, args.jdm, npad) / G_HYCOM
        t_src = read_hycom_record(args.archv_a, temp_recs[l], args.idm, args.jdm, npad)
        s_src = read_hycom_record(args.archv_a, saln_recs[l], args.idm, args.jdm, npad)

        valid_dp = wet_col & np.isfinite(dp_m) & (dp_m > 0.0) & (dp_m < SPVAL_THRESH)
        dp_m = np.where(valid_dp, dp_m, 0.0)
        dp_sum += dp_m

        valid_t = valid_dp & np.isfinite(t_src) & (np.abs(t_src) < SPVAL_THRESH)
        t_clean = np.where(valid_t, t_src, 0.0)
        t_floored = np.where(valid_t, np.maximum(t_src, args.lowest_temp), 0.0)

        valid_s = valid_dp & np.isfinite(s_src) & (np.abs(s_src) < SPVAL_THRESH)
        s_clean = np.where(valid_s, s_src, 0.0)

        src_t_int += dp_m * t_clean
        src_t_int_floor += dp_m * t_floored
        src_s_int += dp_m * s_clean

    dz_all_nan = np.all(~np.isfinite(dz_3d), axis=0)
    dz_sum = np.where(dz_all_nan, np.nan, np.nansum(np.where(np.isfinite(dz_3d), dz_3d, 0.0), axis=0))

    dst_t_int = np.where(
        dz_all_nan,
        np.nan,
        np.nansum(np.where(np.isfinite(dz_3d) & np.isfinite(temp_3d), dz_3d * temp_3d, 0.0), axis=0),
    )
    dst_s_int = np.where(
        dz_all_nan,
        np.nan,
        np.nansum(np.where(np.isfinite(dz_3d) & np.isfinite(saln_3d), dz_3d * saln_3d, 0.0), axis=0),
    )

    valid_h = wet_col & np.isfinite(dz_sum) & np.isfinite(dp_sum)
    h_diff = np.abs(dz_sum[valid_h] - dp_sum[valid_h])
    print(f"Column thickness |sum(dz) - sum(dp)| p99/max: {np.percentile(h_diff, 99):.4e} / {np.max(h_diff):.4e} m")

    summarize_integral(
        "TEMP (all wet columns)",
        src_t_int,
        dst_t_int,
        wet_col,
        src_int_floored=src_t_int_floor,
        lowest_temp=args.lowest_temp,
        dz_3d=dz_3d,
        dst_3d=temp_3d,
    )
    summarize_integral("SALN (all wet columns)", src_s_int, dst_s_int, wet_col)

    if args.anom_nc:

        clean_mask, flagged_count = load_anom_mask(args.anom_nc, depth.shape, args.anom_tol)
        excl_wet = wet_col & clean_mask
        print(f"\nAnomaly exclusion ({args.anom_nc}): {flagged_count} cells > {args.anom_tol:g} m excluded.")

        h_diff_excl = np.abs(dz_sum[valid_h & clean_mask] - dp_sum[valid_h & clean_mask])
        print(
            f"Excluded |sum(dz) - sum(dp)| p99/max: "
            f"{np.percentile(h_diff_excl, 99):.4e} / {np.max(h_diff_excl):.4e} m"
        )

        summarize_integral(
            "TEMP (excluding bathymetry anomalies)",
            src_t_int,
            dst_t_int,
            excl_wet,
            src_int_floored=src_t_int_floor,
            lowest_temp=args.lowest_temp,
            dz_3d=dz_3d,
            dst_3d=temp_3d,
        )
        summarize_integral("SALN (excluding bathymetry anomalies)", src_s_int, dst_s_int, excl_wet)


if __name__ == "__main__":
    main()
