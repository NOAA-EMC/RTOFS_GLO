#!/usr/bin/env python3
"""
plot_argo_gts_timeseries.py
Aggregates daily argo_counts_YYYYMMDDHH.csv files (taking the latest UTC cycle
available for each date) and generates a daily time-series chart.
"""

import argparse
import glob
import os

import matplotlib
matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import pandas as pd


def main() -> None:
    parser = argparse.ArgumentParser(description="Plot daily Argo profile count time series.")
    parser.add_argument("--base-dir", required=True, help="Root output directory containing YYYYMMDD subfolders.")
    parser.add_argument("--out-file", required=True, help="Output PNG file path.")
    parser.add_argument("--days", type=int, default=60, help="Trailing number of days to plot (default: 60).")
    args = parser.parse_args()

    pattern = os.path.join(args.base_dir, "*", "argo_counts_*.csv")
    csv_files = sorted(glob.glob(pattern))

    if not csv_files:
        print(f"No summary CSV files found matching: {pattern}")
        return

    frames = []
    for path in csv_files:
        try:
            df = pd.read_csv(path)
            if not df.empty:
                frames.append(df)
        except Exception as exc:
            print(f"Skipping unreadable file {path}: {exc}")

    if not frames:
        print("No valid data found across summary CSVs.")
        return

    all_df = pd.concat(frames, ignore_index=True)
    all_df["timestamp"] = pd.to_datetime(all_df["date"], errors="coerce")
    all_df = all_df.dropna(subset=["timestamp"]).sort_values("timestamp")
    all_df["day"] = all_df["timestamp"].dt.floor("D")

    # Keep only the most recent N days
    unique_days = sorted(all_df["day"].unique())
    if len(unique_days) > args.days:
        cutoff = unique_days[-args.days]
        all_df = all_df[all_df["day"] >= cutoff]

    # Split TOTAL vs individual DACs (keep latest UTC cycle per day)
    total_df = (
        all_df[all_df["dac"] == "TOTAL"]
        .drop_duplicates(subset=["day"], keep="last")
        .sort_values("day")
    )

    dac_df = all_df[all_df["dac"] != "TOTAL"].copy()
    dac_df = dac_df.drop_duplicates(subset=["day", "dac"], keep="last")
    dac_df["dac_label"] = dac_df["dac"].str.upper() + " (" + dac_df["bulletin_header"].fillna("N/A") + ")"

    pivot_dac = (
        dac_df.pivot_table(
            index="day",
            columns="dac_label",
            values="profile_count",
            aggfunc="last",
            fill_value=0,
        )
        .sort_index()
    )

    # Order legend by cumulative volume descending
    col_order = pivot_dac.sum().sort_values(ascending=False).index
    pivot_dac = pivot_dac[col_order]

    fig, (ax_tot, ax_dac) = plt.subplots(
        nrows=2,
        ncols=1,
        figsize=(14, 9),
        sharex=True,
        gridspec_kw={"height_ratios": [1, 1.4]},
        constrained_layout=True,
    )

    # Top Panel: Total Profiles
    ax_tot.plot(
        total_df["day"],
        total_df["profile_count"],
        color="#1B4F72",
        marker="o",
        linewidth=2.2,
        markersize=5,
        label="Total Global Profiles",
    )
    ax_tot.fill_between(total_df["day"], total_df["profile_count"], color="#1B4F72", alpha=0.12)
    ax_tot.set_ylabel("Total Profiles / Day", fontsize=11, fontweight="bold")
    ax_tot.set_title("Daily Argo Profile Counts — Global Total & By DAC", fontsize=14, fontweight="bold")
    ax_tot.grid(True, linestyle="--", alpha=0.5)
    ax_tot.legend(loc="upper left")

    # Bottom Panel: Per-DAC Profiles
    cmap = plt.get_cmap("tab20")
    for idx, col in enumerate(pivot_dac.columns):
        ax_dac.plot(
            pivot_dac.index,
            pivot_dac[col],
            marker="o",
            markersize=3.5,
            linewidth=1.5,
            color=cmap(idx % 20),
            label=col,
        )

    ax_dac.set_ylabel("Profiles / Day by DAC", fontsize=11, fontweight="bold")
    ax_dac.set_xlabel("Date (UTC)", fontsize=11, fontweight="bold")
    ax_dac.grid(True, linestyle="--", alpha=0.5)
    ax_dac.legend(loc="upper left", bbox_to_anchor=(1.01, 1.0), frameon=True, title="DAC (Bulletin)")

    ax_dac.xaxis.set_major_formatter(mdates.DateFormatter("%Y-%m-%d"))
    ax_dac.xaxis.set_major_locator(mdates.AutoDateLocator())
    fig.autofmt_xdate(rotation=30)

    os.makedirs(os.path.dirname(os.path.abspath(args.out_file)), exist_ok=True)
    plt.savefig(args.out_file, dpi=200, bbox_inches="tight")
    plt.close(fig)
    print(f"Saved time-series plot: {args.out_file}")


if __name__ == "__main__":
    main()
