# Argo Global Profile Index Monitoring (GTS / GDAC)

Automated monitoring of daily Argo float profile availability from the Ifremer Global Data Assembly Center (GDAC) index (`https://data-argo.ifremer.fr/ar_index_global_prof.txt`), mapped to GTS bulletin headers by Data Assembly Center (DAC).

## Directory Structure

* **Scripts Directory:** `/RTOFS_GLO/scripts/pre/observations/in-situ/Argo`
* **Output & Log Directory:** `/lfs/h2/emc/couple/noscrub/santha.akella/RTOFS_OM/v2.5/obs_counts/Argo`

### Files

| File | Description |
| :--- | :--- |
| `run_argo_audit.sh` | Entry-point wrapper executed by cron every 6 hours (`00`, `06`, `12`, `18` UTC). Accepts 1 optional date argument (`YYYYMMDD` or `YYYY-MM-DD`); defaults to current UTC date. |
| `fetch_argo_profiles_gts.py` | Streams the Ifremer global profile index, filters out malformed coordinates/timestamps upfront so counts are strictly consistent, writes `argo_counts_<YYYYMMDD>.csv` (total + per-DAC counts with GTS bulletin headers), and generates the 4-panel global spatial map at `00 UTC` only. |
| `plot_argo_gts_timeseries.py` | Executed at `00 UTC` only. Aggregates daily `argo_counts_<YYYYMMDD>.csv` files and generates a 2-panel time-series figure (`argo_gts_daily_timeseries.png`) showing total daily profiles and per-DAC counts. |

---

## Usage

### Manual Execution

Run for the current UTC date:
```bash
/lfs/h2/emc/stmp/santha.akella/RTOFS_GLO/scripts/pre/observations/in-situ/Argo/run_argo_audit.sh
```

Run for a specific historical date (`YYYYMMDD` or `YYYY-MM-DD`):
```bash
/lfs/h2/emc/stmp/santha.akella/RTOFS_GLO/scripts/pre/observations/in-situ/Argo/run_argo_audit.sh 20261207
```

> **Note:** `run_argo_audit.sh` sets `ARGO_OUT_DIR=/lfs/h2/emc/couple/noscrub/santha.akella/RTOFS_OM/v2.5/obs_counts/Argo` and calls `fetch_argo_profiles_gts.py` and `plot_argo_gts_timeseries.py`. Global maps and daily time-series plots are only generated when the current UTC hour is `00`.

---

## Crontab Configuration (WCOSS2)

Scheduled at **5 minutes past** `00`, `06`, `12`, and `18` UTC so the current UTC date is always established. Logs are written to `/lfs/h2/emc/couple/noscrub/santha.akella/RTOFS_OM/v2.5/obs_counts/Argo/cron_argo_gts.log`:

---

## Outputs

All outputs are saved under `/lfs/h2/emc/couple/noscrub/santha.akella/RTOFS_OM/v2.5/obs_counts/Argo`:

* **Every 6 hours (`00`, `06`, `12`, `18` UTC):**
  * `<YYYYMMDD>/argo_counts_<YYYYMMDD>.csv` — Daily profile counts (`TOTAL` + breakdown by DAC and GTS bulletin header).
* **Once daily (`00 UTC` only):**
  * `<YYYYMMDD>/argo_4panel_hour_map_hsv_<YYYYMMDD>.png` — 4-panel global distribution map (All Profiles + Top 3 DACs, colored by UTC observation hour).
  * `argo_gts_daily_timeseries.png` — Rolling multi-day time-series plot of total and per-DAC profile counts.

---

## DAC to GTS Bulletin Header Mapping

| DAC | GTS Bulletin Header | Institution / Region |
| :--- | :--- | :--- |
| `aoml` | `KWBC` | NOAA / AOML (USA) |
| `coriolis` | `LFVX` | Coriolis / Ifremer (France / Europe) |
| `bodc` | `EGRR` | British Oceanographic Data Centre (UK) |
| `csio` | `BABJ` | Second Institute of Oceanography (China) |
| `csiro` | `AMMC` | CSIRO (Australia) |
| `incois` | `DEMS` | INCOIS (India) |
| `jma` | `RJTD` | Japan Meteorological Agency (Japan) |
| `kma` | `RKSL` | Korea Meteorological Administration (Korea) |
| `kiost` | `RKSL` | Korea Institute of Ocean Science & Technology |
| `kordi` | `RKSL` | Korea Ocean Research & Development Institute |
| `meds` | `CWOW` | Marine Environmental Data Section (Canada) |
| `argo_network` | `N/A` | Unassigned / Network-level |
