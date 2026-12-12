#!/usr/bin/env python3
"""
fetch_argo_profiles_gts.py
Fetches Argo profile index records for a given UTC observation date from the
Ifremer GDAC using Python stdlib urllib.request with exponential backoff retries,
outputs a timestamped summary CSV (argo_counts_<run_stamp>.csv), and generates
a 4-panel global map at 00 UTC.
"""

import argparse
from datetime import datetime, timezone
import io
import os
import socket
import time
import urllib.error
import urllib.request

import matplotlib
matplotlib.use("Agg")  # Headless backend for WCOSS2 cron execution
from matplotlib import colors
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

INDEX_URL = "https://data-argo.ifremer.fr/ar_index_global_prof.txt"
EXPECTED_HEADER_PREFIX = "file,date,latitude,longitude,ocean"

DAC_TO_BULLETIN_HEADER = {
    "aoml": "KWBC",
    "coriolis": "LFVX",
    "bodc": "EGRR",
    "csio": "BABJ",
    "csiro": "AMMC",
    "incois": "DEMS",
    "jma": "RJTD",
    "kma": "RKSL",
    "kiost": "RKSL",
    "kordi": "RKSL",
    "meds": "CWOW",
    "argo_network": "N/A",
}


def parse_target_yyyymmdd(target_date: str | None = None) -> str:
    if not target_date or not str(target_date).strip():
        return datetime.now(timezone.utc).strftime("%Y%m%d")

    s = str(target_date).strip()
    for fmt in ("%Y-%m-%d", "%Y/%m/%d", "%m/%d/%Y", "%m-%d-%Y", "%Y%m%d"):
        try:
            return datetime.strptime(s, fmt).strftime("%Y%m%d")
        except ValueError:
            continue
    raise ValueError(f"Unrecognized date format: '{target_date}'. Use YYYYMMDD or YYYY-MM-DD.")


def fetch_and_clean_argo_profiles(
    yyyymmdd: str,
    url: str = INDEX_URL,
    timeout: int = 120,
    max_attempts: int = 5,
) -> pd.DataFrame:
    """Streams matching lines from Ifremer GDAC with exponential backoff retries."""
    matched_lines = []
    header = None
    last_err = None

    for attempt in range(1, max_attempts + 1):
        matched_lines = []
        header = None
        try:
            print(f"[Attempt {attempt}/{max_attempts}] Fetching {url} ...")
            req = urllib.request.Request(url, headers={"User-Agent": "RTOFS-Argo-Audit/1.0"})
            with urllib.request.urlopen(req, timeout=timeout) as resp:
                for raw_bytes in resp:
                    raw_line = raw_bytes.decode("utf-8", errors="replace").rstrip("\r\n")
                    if not raw_line or raw_line.startswith("#"):
                        continue
                    if header is None:
                        if not raw_line.startswith(EXPECTED_HEADER_PREFIX):
                            raise RuntimeError(
                                f"Unexpected header from {url}: {raw_line[:80]!r}"
                            )
                        header = raw_line
                        continue
                    parts = raw_line.split(",")
                    if len(parts) >= 2 and parts[1].startswith(yyyymmdd):
                        matched_lines.append(raw_line)
            if header is None:
                raise RuntimeError(f"No header found in Argo index file from {url}.")
            last_err = None
            break
        except (urllib.error.URLError, TimeoutError, socket.timeout, OSError, RuntimeError) as exc:
            last_err = exc
            print(f"WARNING: Attempt {attempt} failed: {exc}")
            if attempt < max_attempts:
                sleep_sec = 20 * (2 ** (attempt - 1))  # 20s, 40s, 80s, 160s
                print(f"Retrying in {sleep_sec}s...")
                time.sleep(sleep_sec)

    if last_err is not None:
        raise RuntimeError(
            f"All {max_attempts} attempts to fetch Argo index from {url} failed."
        ) from last_err

    cols = [
        "file", "date", "latitude", "longitude", "ocean",
        "profiler_type", "institution", "date_update",
        "dac", "bulletin_header", "profile_dt", "hour_utc",
    ]
    if not matched_lines:
        return pd.DataFrame(columns=cols)

    csv_buffer = io.StringIO(header + "\n" + "\n".join(matched_lines))
    df = pd.read_csv(
        csv_buffer,
        dtype={
            "file": "string",
            "date": "string",
            "ocean": "string",
            "profiler_type": "string",
            "institution": "string",
            "date_update": "string",
        },
    )

    # Enforce identical coordinate & timestamp validation across CSV and Map
    df["longitude"] = pd.to_numeric(df["longitude"], errors="coerce")
    df["latitude"] = pd.to_numeric(df["latitude"], errors="coerce")
    df["profile_dt"] = pd.to_datetime(df["date"], format="%Y%m%d%H%M%S", errors="coerce")

    raw_count = len(df)
    df = df.dropna(subset=["longitude", "latitude", "profile_dt"]).copy()
    dropped = raw_count - len(df)
    if dropped > 0:
        print(f"WARNING: Dropped {dropped} malformed/missing-coord rows for {yyyymmdd}.")

    df["dac"] = df["file"].str.split("/", n=1).str[0].str.lower()
    df["bulletin_header"] = df["dac"].map(DAC_TO_BULLETIN_HEADER).fillna("N/A")
    df["hour_utc"] = (
        df["profile_dt"].dt.hour
        + df["profile_dt"].dt.minute / 60.0
        + df["profile_dt"].dt.second / 3600.0
    )
    return df


def write_summary_csv(
    df: pd.DataFrame,
    yyyymmdd: str,
    utc_hour: str,
    out_dir: str,
    run_stamp: str | None = None,
) -> str:
    """Writes a CSV containing per-DAC counts and a TOTAL row stamped with run YYYYMMDDHH."""
    hh = str(utc_hour).zfill(2)
    stamp = run_stamp.strip() if (run_stamp and len(run_stamp.strip()) == 10) else f"{yyyymmdd}{hh}"
    run_dt_iso = f"{stamp[:4]}-{stamp[4:6]}-{stamp[6:8]} {stamp[8:10]}:00:00"

    if df.empty:
        summary = pd.DataFrame(columns=["date", "dac", "bulletin_header", "profile_count"])
    else:
        summary = (
            df.groupby(["dac", "bulletin_header"], dropna=False)
            .size()
            .reset_index(name="profile_count")
            .sort_values("profile_count", ascending=False)
        )
        summary.insert(0, "date", run_dt_iso)

    total_row = pd.DataFrame([{
        "date": run_dt_iso,
        "dac": "TOTAL",
        "bulletin_header": "ALL",
        "profile_count": int(len(df)),
    }])
    summary = pd.concat([total_row, summary], ignore_index=True)

    csv_path = os.path.join(out_dir, f"argo_counts_{stamp}.csv")
    summary.to_csv(csv_path, index=False)

    print(f"Profiles validated for obs_date {yyyymmdd} (run {run_dt_iso} UTC): {len(df)}")
    print(summary.to_string(index=False))
    print(f"Saved summary CSV: {csv_path}")
    return csv_path


def plot_global_map(df: pd.DataFrame, yyyymmdd: str, out_dir: str, cmap_name: str = "hsv") -> None:
    """Generates the 4-panel global map (All + Top 3 DACs). Uses Cartopy if installed, else Matplotlib."""
    try:
        import cartopy.crs as ccrs
        import cartopy.feature as cfeature
        has_cartopy = True
    except ImportError:
        has_cartopy = False

    date_iso = f"{yyyymmdd[:4]}-{yyyymmdd[4:6]}-{yyyymmdd[6:8]}"
    top3_dacs = df["dac"].value_counts().head(3).index.tolist() if not df.empty else []

    panels = [("All Profiles", df)]
    for rank in range(3):
        if rank < len(top3_dacs):
            dac_name = top3_dacs[rank]
            b_hdr = DAC_TO_BULLETIN_HEADER.get(dac_name, "N/A")
            panels.append((f"{rank + 1}. {dac_name.upper()} ({b_hdr})", df[df["dac"] == dac_name]))
        else:
            panels.append((f"{rank + 1}. No Data", df.iloc[0:0]))

    cmap = plt.get_cmap(cmap_name)
    norm = colors.Normalize(vmin=0, vmax=24)

    if has_cartopy:
        proj = ccrs.PlateCarree()
        fig, axes = plt.subplots(
            nrows=2, ncols=2, figsize=(16, 9),
            subplot_kw={"projection": proj}, constrained_layout=True,
        )
    else:
        fig, axes = plt.subplots(
            nrows=2, ncols=2, figsize=(16, 9), constrained_layout=True,
        )

    scatter_ref = None
    for ax, (title, sub_df) in zip(axes.flat, panels):
        if has_cartopy:
            ax.set_global()
            ax.add_feature(cfeature.LAND, facecolor="#EAEAEA", edgecolor="none", zorder=1)
            ax.add_feature(cfeature.OCEAN, facecolor="#F7FBFF", zorder=0)
            ax.add_feature(cfeature.COASTLINE, linewidth=0.5, edgecolor="#555555", zorder=2)
            ax.gridlines(draw_labels=False, linewidth=0.35, color="#999999", alpha=0.6, linestyle="--")
            scatter_kwargs = {"transform": ccrs.PlateCarree()}
        else:
            ax.set_xlim(-180, 180)
            ax.set_ylim(-90, 90)
            ax.set_facecolor("#F7FBFF")
            ax.grid(True, linewidth=0.35, color="#999999", alpha=0.6, linestyle="--")
            ax.set_xlabel("Longitude")
            ax.set_ylabel("Latitude")
            scatter_kwargs = {}

        scatter_ref = ax.scatter(
            sub_df["longitude"],
            sub_df["latitude"],
            c=sub_df["hour_utc"],
            cmap=cmap,
            norm=norm,
            s=28,
            alpha=0.88,
            edgecolors="black",
            linewidths=0.35,
            zorder=3,
            **scatter_kwargs,
        )
        ax.set_title(f"{title} — n = {len(sub_df)}", fontsize=11, fontweight="bold")

    cbar = fig.colorbar(
        scatter_ref,
        ax=axes,
        orientation="horizontal",
        fraction=0.045,
        pad=0.04,
        aspect=45,
    )
    cbar.set_ticks([0, 3, 6, 9, 12, 15, 18, 21, 24])
    cbar.set_label(f'Time of Day (UTC Hour, 0–24, cmap="{cmap_name}") — {date_iso}', fontsize=11)

    fig.suptitle(
        f"Argo Profile Locations by Hour of Day — {date_iso} (Total n = {len(df)})",
        fontsize=14,
        fontweight="bold",
    )

    out_map = os.path.join(out_dir, f"argo_4panel_hour_map_{cmap_name}_{yyyymmdd}.png")
    plt.savefig(out_map, dpi=200, bbox_inches="tight")
    plt.close(fig)
    print(f"Saved 00 UTC global map (cartopy={has_cartopy}): {out_map}")


def main() -> None:
    parser = argparse.ArgumentParser(description="Audit Argo global profile counts.")
    parser.add_argument("--date", default=None, help="Target observation date (YYYYMMDD or YYYY-MM-DD). Defaults to today UTC.")
    parser.add_argument("--out-dir", required=True, help="Output directory for CSV and map.")
    parser.add_argument("--utc-hour", default=None, help="Current UTC hour (00-23). Map plots only when '00'.")
    parser.add_argument("--run-stamp", default=None, help="Run timestamp YYYYMMDDHH UTC for CSV filename and date column.")
    args = parser.parse_args()

    os.makedirs(args.out_dir, exist_ok=True)
    yyyymmdd = parse_target_yyyymmdd(args.date)
    utc_hour = str(args.utc_hour if args.utc_hour is not None else datetime.now(timezone.utc).strftime("%H")).zfill(2)

    df = fetch_and_clean_argo_profiles(yyyymmdd)
    write_summary_csv(df, yyyymmdd, utc_hour, args.out_dir, run_stamp=args.run_stamp)

    if utc_hour == "00":
        plot_global_map(df, yyyymmdd, args.out_dir)
    else:
        print(f"Skipping global map generation (current UTC hour is {utc_hour}; runs at 00 UTC only).")


if __name__ == "__main__":
    main()
