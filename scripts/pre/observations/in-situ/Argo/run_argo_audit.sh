#!/bin/bash
# run_argo_audit.sh
# Purpose: Fetch Argo global profile index counts (every 6h) and generate
#          global spatial maps + daily time-series plots at 00 UTC.

set -euo pipefail

SCRIPT_DIR=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
CURRENT_UTC_HOUR=$(date -u +%H)

# 1. --- Input Validation (1 optional date argument) ---
# If omitted: at 00 UTC audit yesterday's completed day; at 06/12/18 UTC audit today.
if [[ $# -gt 1 ]]; then
    echo "------------------------------------------------------------------"
    echo "ERROR: Too many arguments."
    echo "Usage: ./run_argo_audit.sh [YYYYMMDD | YYYY-MM-DD]"
    echo "Example: ./run_argo_audit.sh 20261207"
    echo "------------------------------------------------------------------"
    exit 1
fi

if [[ -n "${1:-}" ]]; then
    TARGET_DATE="$1"
elif [[ "${CURRENT_UTC_HOUR}" == "00" ]]; then
    TARGET_DATE=$(date -u -d "yesterday" +%Y%m%d)
else
    TARGET_DATE=$(date -u +%Y%m%d)
fi

# Normalize YYYY-MM-DD to YYYYMMDD if needed
TARGET_DATE_CLEAN="${TARGET_DATE//-/}"

if [[ ! "$TARGET_DATE_CLEAN" =~ ^[0-9]{8}$ ]]; then
    echo "ERROR: Invalid date format '${TARGET_DATE}'. Expected YYYYMMDD or YYYY-MM-DD."
    exit 1
fi

# 2. --- Environment & Output Paths ---
BASE_OUT_DIR="${ARGO_OUT_DIR:-/lfs/h2/emc/couple/noscrub/santha.akella/RTOFS_OM/v2.5/obs_counts/Argo}"
DAILY_OUT_DIR="${BASE_OUT_DIR}/${TARGET_DATE_CLEAN}"
mkdir -p "${DAILY_OUT_DIR}"

module load intel ve/rtofs >/dev/null 2>&1 || true

# Run timestamp (YYYYMMDDHH in UTC) for CSV naming/stamping
RUN_STAMP_UTC=$(date -u +%Y%m%d%H)

echo "------------------------------------------------"
echo ">>> ARGO PROFILE AUDIT FOR OBS DATE: ${TARGET_DATE_CLEAN} (Run: ${RUN_STAMP_UTC} UTC)"
echo ">>> OUTPUT DIR: ${DAILY_OUT_DIR}"
echo "------------------------------------------------"

# 3. --- Run Profile Fetch, Summary CSV, and Conditional 00Z Global Map ---
python3 "${SCRIPT_DIR}/fetch_argo_profiles_gts.py" \
    --date "${TARGET_DATE_CLEAN}" \
    --out-dir "${DAILY_OUT_DIR}" \
    --utc-hour "${CURRENT_UTC_HOUR}" \
    --run-stamp "${RUN_STAMP_UTC}"

# 4. --- Run Time-Series Plotter (00 UTC Only) ---
if [[ "${CURRENT_UTC_HOUR}" == "00" ]]; then
    echo ">>> 00 UTC detected: Updating daily time-series plot..."
    python3 "${SCRIPT_DIR}/plot_argo_gts_timeseries.py" \
        --base-dir "${BASE_OUT_DIR}" \
        --out-file "${BASE_OUT_DIR}/argo_gts_daily_timeseries.png"
fi

echo "------------------------------------------------"
echo ">>> ARGO AUDIT COMPLETE"
echo "------------------------------------------------"
