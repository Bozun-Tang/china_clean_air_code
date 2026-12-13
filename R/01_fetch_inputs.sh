#!/usr/bin/env bash
# 01_fetch_inputs.sh —— download the inputs that need no registration: satellite PM2.5, boundaries, station data, World Bank indicators.
# GBD inputs are NOT downloaded here (they need a free IHME account) — see docs/DATA_ACCESS.md.
# Usage (from the release root): bash R/01_fetch_inputs.sh      Environment: PY (Python 3, default "python").
# Every file is recorded in data_meta/download_manifest.tsv (URL, path, size, SHA-256); completed files are skipped on re-run.
set -uo pipefail
cd "$(dirname "$0")/.."
PYTHON="${PY:-python}"; M="data_meta/download_manifest.tsv"
B="https://satpmdata.s3.us-east-1.amazonaws.com"
mkdir -p data_raw/acag_v6gl03_c0p10 data_raw/acag_v6gl03_c0p10_gl data_raw/boundaries/ne_10m_admin_1 data_raw/cnemc_pangaea data_raw/wb_clean_cooking data_raw/wb_population logs

fetch() {   # <url> <dest_dir> <filename>
  echo "[fetch] $3"
  "$PYTHON" -I -X utf8 py/fetch_parallel.py "$1" "$2" "$3" --manifest "$M" --workers 8 || { echo "[fetch] FAILED: $1" >&2; exit 1; }
}

# 1) ACAG V6.GL.03 satellite PM2.5 (https://satpm.org/, CC BY 4.0):
#    official provincial summary table (national series and populations), 0.1-degree annual rasters (Asia and global tiles)
fetch "$B/V6GL03/RegionSummaries/ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv" data_raw/acag_v6gl03_c0p10 "ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv"
for y in $(seq 1998 2024); do
  fetch "$B/V6GL03/CNNPM25c0p10/Annual/AS/V6GL03.CNNPM25.0p10.AS.${y}01-${y}12.nc" data_raw/acag_v6gl03_c0p10 "V6GL03.CNNPM25.0p10.AS.${y}01-${y}12.nc"
  fetch "$B/V6GL03/CNNPM25c0p10/Annual/GL/V6GL03.CNNPM25.0p10.GL.${y}01-${y}12.nc" data_raw/acag_v6gl03_c0p10_gl "V6GL03.CNNPM25.0p10.GL.${y}01-${y}12.nc"
done

# 2) Boundaries: Natural Earth 10m admin-1 (public domain) and the DataV GeoAtlas national file (provinces; used as a cross-check of the aggregation)
fetch "https://naciscdn.org/naturalearth/10m/cultural/ne_10m_admin_1_states_provinces.zip" data_raw/boundaries "ne_10m_admin_1_states_provinces.zip"
[ -f data_raw/boundaries/ne_10m_admin_1/ne_10m_admin_1_states_provinces.shp ] || \
  "$PYTHON" -I -X utf8 -c "import zipfile,sys; zipfile.ZipFile(sys.argv[1]).extractall(sys.argv[2])" data_raw/boundaries/ne_10m_admin_1_states_provinces.zip data_raw/boundaries/ne_10m_admin_1
fetch "https://geo.datav.aliyun.com/areas_v3/bound/100000_full.json" data_raw/boundaries "datav_100000_full.json"

# 3) Homogenised station PM2.5 in China, 2015-2019 (Bai et al. 2020, ESSD; PANGAEA doi:10.1594/PANGAEA.917557)
fetch "https://doi.pangaea.de/10.1594/PANGAEA.917557?format=zip" data_raw/cnemc_pangaea "PM25_data_in_China.zip"
[ -f "data_raw/cnemc_pangaea/extracted/PM2.5 data in China/Homogenized_PM25_data.txt" ] || \
  "$PYTHON" -I -X utf8 -c "import zipfile,sys; zipfile.ZipFile(sys.argv[1]).extractall(sys.argv[2])" data_raw/cnemc_pangaea/PM25_data_in_China.zip data_raw/cnemc_pangaea/extracted

# 4) World Bank indicators (CC BY 4.0): EG.CFT.ACCS.ZS (access to clean fuels and technologies for cooking) and
#    SP.POP.TOTL (population, total, 2023; the group of countries of 50 million or more in R/89)
"$PYTHON" -I -X utf8 py/fetch_worldbank.py data_processed/wb_clean_cooking_access.csv --json-dir data_raw/wb_clean_cooking --fetch || exit 1
"$PYTHON" -I -X utf8 py/fetch_worldbank.py --ref6 --json-dir data_raw/wb_clean_cooking --fetch || exit 1
"$PYTHON" -I -X utf8 py/fetch_worldbank.py --pop --fetch || exit 1
echo "[fetch] done"
