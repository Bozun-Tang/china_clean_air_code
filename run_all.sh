#!/usr/bin/env bash
# run_all.sh —— reproduce every number, table and figure of the paper from the third-party inputs.
#
# Usage (from the release root, or anywhere):
#   bash run_all.sh                 # all stages, in order
#   bash run_all.sh engine figures  # only the named stages
# Stages, in dependency order:
#   test      self-tests of the avoided-death calculation and of the export reader (synthetic data only; no third-party data needed)
#   inputs    national exposure series, World Bank indicators (clean cooking; population)   (no GBD account needed)
#   gbd       read and check the GBD Results Tool exports; RR and GEMM curves
#   cells     analysis cell tables (China, satellite exposure, lag windows, India)
#   countries reference countries and the household-share test (R/67, R/69, R/71, R/78)
#   engine    avoided deaths by method, endpoints, sensitivity analyses
#   province  satellite PM2.5 aggregated to provinces (slow: raster extraction) and the synthetic control
#   global    204-country ranking (all countries; those of 50 million or more), breakpoint scans, grid comparisons (R/34 needs the province stage)
#   india     China-India comparison and India forward scenarios
#   figures   Figures 1-5 and Supplementary Figures S1-S10 (need all preceding stages)
# Environment: RSCRIPT (default "Rscript"), PY (default "python"), S (Monte Carlo draws, default 2000).
# Third-party data must be in data_raw/ first (see docs/DATA_ACCESS.md). Nothing is downloaded by this script.
set -uo pipefail
cd "$(dirname "$0")"
R="${RSCRIPT:-Rscript}"; PYTHON="${PY:-python}"; S="${S:-2000}"
GHD_PM="data_raw/gbd2023/ghdx_pm_x/IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV"
ACAG_REG="data_raw/acag_v6gl03_c0p10/ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv"
NE_SHP="data_raw/boundaries/ne_10m_admin_1/ne_10m_admin_1_states_provinces.shp"
DP="data_processed/gbd2023"; SA="output/supp_analyses"; MA="output/multi_audit"
# output folders of every stage, created here so that the stages can be run in any order on a fresh copy
mkdir -p "$DP" logs $SA $MA output/validation output/engine_matrix output/global_exposure output/composition output/breakpoint_covid \
         output/burden_national_gbdexpo output/gbd_grid_provinces output/forward_ladder_gbd output/dementia_curve_mode \
         output/gemm_robustness output/saturation_finding output/burden_india output/figures output/synth_control

run() {   # run an R script; stop at the first failure
  echo "[run_all] $(date +%H:%M:%S)  $R $*"
  "$R" "$@" 2>&1 | tee -a "logs/$(basename "$1" .R).log"
  local st=${PIPESTATUS[0]}
  [ "$st" -eq 0 ] || { echo "[run_all] FAILED (exit $st): $*" >&2; exit 1; }
}
py() {
  echo "[run_all] $(date +%H:%M:%S)  $PYTHON -I $*"
  "$PYTHON" -I -X utf8 "$@" || { echo "[run_all] FAILED: $*" >&2; exit 1; }
}
need() { for f in "$@"; do [ -e "$f" ] || { echo "[run_all] missing input: $f (see docs/DATA_ACCESS.md)" >&2; exit 1; }; done; }

stage_test() {
  run R/22_burden_engine_selftest.R     # avoided-death calculation against closed-form solutions
  run R/20a_gbd_load_selftest.R         # export reader on synthetic files of several layouts (zip written by the script itself)
}

stage_inputs() {
  need "$GHD_PM" "$ACAG_REG"
  run R/23_national_exposure.R "$GHD_PM" 6   "$DP/expo_national_gbd.csv"
  run R/23_national_exposure.R "$GHD_PM" 163 "$DP/expo_national_india_gbd.csv"
  run R/55_sat_national_pw.R                                   # ACAG provincial table -> national satellite series
  if [ ! -s data_processed/wb_clean_cooking_access.csv ]; then
    if [ -d data_raw/wb_clean_cooking ] && ls data_raw/wb_clean_cooking/wb_CHN_*.json >/dev/null 2>&1; then
      py py/fetch_worldbank.py data_processed/wb_clean_cooking_access.csv --json-dir data_raw/wb_clean_cooking
    else
      py py/fetch_worldbank.py data_processed/wb_clean_cooking_access.csv --json-dir data_raw/wb_clean_cooking --fetch
    fi
  fi
  if [ ! -s data_processed/wb_population_2023.csv ]; then            # population, total, 2023 (all economies): defines the group of countries of 50 million or more
    if [ -s data_raw/wb_population/SP.POP.TOTL_all_2023.json ] && [ -s data_raw/wb_population/country_list.json ]; then
      py py/fetch_worldbank.py --pop
    else
      py py/fetch_worldbank.py --pop --fetch
    fi
  fi
}

stage_gbd() {
  for q in q1_deaths_num q2_yll_num q5_attr_deaths_num q7_population in1_deaths in5_attr in7_population; do
    if [ ! -s "$DP/$q.csv" ]; then run R/20_gbd_load.R "data_raw/gbd2023/$q" "$q"; fi
  done
  run R/25_check_attr_vs_total.R "$DP/q1_deaths_num.csv" "$DP/q5_attr_deaths_num.csv"
  run R/26_rr_curves.R data_raw/gbd2023/ghdx_rr_x "$DP/rr_curves_pm.csv"
  run R/29_gemm_curves.R data_meta/gemm_params.csv "$DP/rr_curves_gemm.csv"
  # location look-ups derived from two GHDx metadata files (rebuild only when the files are present)
  local cb xl
  cb=$(ls data_raw/gbd2023/ghdx_codebook/*CODEBOOK*.CSV 2>/dev/null | head -1)
  xl=$(ls data_raw/gbd2023/ghdx_location_hierarchy/*LOCATION_HIERARCHY*.XLSX 2>/dev/null | head -1)
  [ -n "$cb" ] && run R/24_ghdx_crosswalk.R "$cb" data_meta/gbd2023_ghdx_location_crosswalk.csv
  [ -n "$xl" ] && py py/location_level3.py "$xl" data_meta/gbd2021_location_hierarchy_level3.csv data_meta/gbd2021_location_hierarchy_all.csv
  need data_meta/gbd2023_ghdx_location_crosswalk.csv data_meta/gbd2021_location_hierarchy_level3.csv data_meta/gbd2021_location_hierarchy_all.csv
}

stage_cells() {
  local Q1="$DP/q1_deaths_num.csv" Q5="$DP/q5_attr_deaths_num.csv" Q7="$DP/q7_population.csv" RR="$DP/rr_curves_pm.csv"
  for L in 1 5 10 15 20; do     # lung-cancer exposure = L-year moving average; L = 10 is the main specification
    [ -s "$DP/cells_lag$L.csv" ] || run R/27_build_cells.R "$Q1" "$Q5" "$Q7" "$DP/expo_national_gbd.csv" "$RR" "$DP/cells_lag$L.csv" "$L"
  done
  [ -s "$DP/cells_satpw_lag10.csv" ] || run R/27_build_cells.R "$Q1" "$Q5" "$Q7" "$DP/expo_national_satpw.csv" "$RR" "$DP/cells_satpw_lag10.csv" 10
  [ -s "$DP/cells_india_gbd_lag10.csv" ] || run R/36_india_cells.R "$DP/in1_deaths.csv" "$DP/in5_attr.csv" "$DP/in7_population.csv" \
      "$DP/expo_national_india_gbd.csv" "$DP/expo_national_gbd.csv" "$RR" "$DP/cells_india_gbd_lag10.csv" 10
}

stage_countries() {
  local tag loc
  for pair in sg:69 be:76 lu:87 fr:80 cz:47 sk:54; do    # reference countries: two exports each (deaths; ambient-PM-attributable deaths)
    tag=${pair%%:*}; loc=${pair##*:}
    [ -s "$MA/cells_audit_$tag.csv" ] || run R/69_extract_to_audit_cells.R "data_raw/gbd2023/multi/${tag}_deaths" "data_raw/gbd2023/multi/${tag}_attr" "$MA/cells_audit_$tag.csv" "$loc"
    run R/67_multi_audit.R "$MA/cells_audit_$tag.csv" "$MA/${tag}_ep2" "$loc" 2013,2023 2013 2023
  done
  [ -s "$MA/cells_audit_IN.csv" ] || run R/69_extract_to_audit_cells.R data_raw/gbd2023/in1_deaths data_raw/gbd2023/in5_attr "$MA/cells_audit_IN.csv" 163
  run R/67_multi_audit.R "$MA/cells_audit_IN.csv" "$MA/in_ep2" 163 2013,2023 2013 2023
  run R/67_multi_audit.R "$DP/cells_lag5.csv" "$MA/cn_ep2" 6 2013,2023 2013 2023
  run R/71_multi_country_table.R
  run R/78_hap_share_test.R data_raw/gbd2023/multi/hap "$DP/cells_lag5.csv" "$MA/cells_audit_IN.csv" "$MA/hap_share"
}

stage_engine() {
  local CUR="$DP/cells_lag10_curves.csv" GEMM="$DP/rr_curves_gemm.csv" L3=data_meta/gbd2021_location_hierarchy_level3.csv
  run R/49_engine_matrix.R "$DP/cells_lag10.csv" "$DP/cells_satpw_lag10.csv" "$CUR" "$GEMM" output/engine_matrix "$S"
  run R/56_matrix_extras.R
  run R/56b_yll_matrix_fix.R
  run R/86_death_error_persistence.R "$S"            # death-count error persistence, with the cumulative path by year (Appendix 14, Table S13)
  run R/87_province_aggregation.R "$ACAG_REG"         # curves applied province by province (Appendix 14, Table S14)
  run R/64_supp_analyses.R "$GHD_PM" "$L3" "$S" 10000
  run R/63_p1_fixes.R "$GHD_PM" "$L3" "$S" 10000
  run R/53_asr.R "$DP/cells_lag10.csv" output/engine_matrix/asr_hold2013.csv
  run R/54_yll_endpoints.R "$DP/cells_lag10.csv" data_raw/gbd2023/q2_yll_num output/engine_matrix/yll_endpoints.csv
  run R/28_burden_national_test.R "$DP/cells_lag10.csv" output/burden_national_gbdexpo "$S"
  run R/28b_observed_decomposition.R "$DP/cells_lag10.csv" output/burden_national_gbdexpo/decomposition_observed_2013_2023.csv
  run R/30_forward_ladder.R "$DP/cells_lag10.csv" "$CUR" "$GEMM" "$DP/expo_national_gbd.csv" output/forward_ladder_gbd/table_ladder.csv
  run R/45_gemm_main.R "$DP/cells_lag10.csv" "$CUR" "$GEMM" output/gemm_robustness
  run R/43_break_covid.R "$DP/expo_national_gbd.csv" "$DP/expo_national_satpw.csv" "$DP/cells_lag10.csv" output/breakpoint_covid
  run R/60_composition_paf.R
  run R/62_audit_extras.R "$S"
  run R/66_station_adjudicate.R "data_raw/cnemc_pangaea/extracted/PM2.5 data in China" "$SA/station_tri.csv"   # folder that holds Homogenized_PM25_data.txt and Goelocation.txt
  run R/83_sens_v017.R "$S"
  run R/84_sg_excl_v017.R
  run R/31_saturation.R "$DP/rr_curves_pm.csv" "$DP/cells_lag10.csv" output/saturation_finding/curve_values.csv
  run R/44_dementia_curve.R data_raw/gbd2023/cn_dementia_deaths_543 "$DP/rr_curves_pm.csv" "$DP/expo_national_gbd.csv" output/dementia_curve_mode
}

stage_global() {
  need "$NE_SHP"
  run R/38_global_exposure.R "$GHD_PM" data_meta/gbd2023_ghdx_location_crosswalk.csv output/global_exposure "$DP/expo_national_gbd.csv" "$DP/expo_national_india_gbd.csv"
  run R/85_archive_location_census.R "$GHD_PM" data_meta/gbd2023_ghdx_location_crosswalk.csv data_meta/gbd2021_location_hierarchy_all.csv output/global_exposure
  run R/48_country_rank204.R
  run R/50_rank_uncertainty.R "$GHD_PM" data_meta/gbd2021_location_hierarchy_level3.csv output/global_exposure/rank_uncertainty.csv 10000
  if [ -s data_raw/wb_population/country_list.json ]; then
    py py/gbd204_iso3.py                            # GBD locations -> ISO3 codes of the World Bank (data_meta/gbd204_iso3_worldbank.csv)
  else
    echo "[run_all] World Bank country list not downloaded: keeping the shipped data_meta/gbd204_iso3_worldbank.csv"
  fi
  need data_processed/wb_population_2023.csv data_meta/gbd204_iso3_worldbank.csv
  run R/89_rank_pop50m.R                              # ranking among the countries of 50 million or more (Results 3.2, Figure 3B, Appendix 2)
  run R/90_exposure_diff_intervals.R "$GHD_PM" output/global_exposure/exposure_diff_intervals.csv   # China-India exposure differences with intervals (Results 3.4, Appendix 8)
  run R/51_sat_global_rank.R data_raw/acag_v6gl03_c0p10_gl "$NE_SHP" output/global_exposure/sat_rank_all.csv
  run R/39_grid_asia_divergence.R data_raw/gbd2023/ghdx_pm_x data_raw/acag_v6gl03_c0p10_gl "$NE_SHP" output/global_exposure/grid_asia_divergence.csv
  run R/34_gbd_tif_provinces.R data_raw/gbd2023/ghdx_pm_x data_processed/pm_province_area_ne_v6gl03.csv output/gbd_grid_provinces
}

stage_india() {
  run R/37_india_burden.R "$DP/cells_india_gbd_lag10.csv" "$DP/cells_lag10.csv" output/burden_india "$S"
  run R/52_india_context.R "$DP/cells_india_gbd_lag10.csv" "$DP/cells_lag10.csv" "$DP/cells_india_gbd_lag10_curves.csv" "$DP/rr_curves_gemm.csv" output/burden_india "$S"
  run R/70_india_forward.R "$DP/cells_india_gbd_lag10.csv" "$DP/cells_india_gbd_lag10_curves.csv" "$DP/rr_curves_gemm.csv" "$DP/expo_national_india_gbd.csv" output/burden_india/india_forward_ladder.csv "$S"
}

stage_province() {
  need "$NE_SHP" data_raw/boundaries/datav_100000_full.json data_processed/policy_targets.csv
  local RX='V6GL03[.]CNNPM25[.]0p10[.]AS[.][0-9]{6}-[0-9]{6}'
  run R/03_exposure_aggregate.R data_raw/acag_v6gl03_c0p10 "$RX" data_processed/pm_province_area_ne_v6gl03.csv - ne
  run R/03_exposure_aggregate.R data_raw/acag_v6gl03_c0p10 "$RX" data_processed/pm_province_area_datav_v6gl03.csv - datav
  run R/05_build_panel.R
  run R/58_jjj_synth.R          # also draws Figure S7 through R/82_synth_figure.R
}

stage_figures() {
  run R/59_figure_panels.R      # Figures 1-5 and Supplementary Figure S5 (Figure 3B needs the output of R/89)
  run R/79_share_figure.R       # Supplementary Figure S2
  run R/88_supp_figures.R       # Supplementary Figures S1, S3, S4, S6, S8, S9 and S10 (drawn from the output tables of the preceding stages)
}

stages="test inputs gbd cells countries engine province global india figures"
[ $# -gt 0 ] && stages="$*"
for st in $stages; do
  if declare -F "stage_$st" >/dev/null; then "stage_$st"; else echo "[run_all] unknown stage: $st" >&2; exit 2; fi
done
echo "[run_all] done: $stages"
