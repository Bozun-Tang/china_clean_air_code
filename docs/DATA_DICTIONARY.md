# Data dictionary

约定：value/lower/upper 一律是"点估计 / 95% 不确定区间下界 / 上界"，单位见表级 unit；计数单位是"例"，另有说明的除外。
方法代号（论文里称 method；输出文件里的列名与文件夹名仍写作 engine，没有改）：A = GBD 暴露 × 锚定，2 岁及以上、六病因（主分析；GBD 没有 2 岁以下的归因，五个成人病因从 25 岁起，文件里的标签写作 all_6）；B = 卫星暴露 × 锚定，同口径；
C = GBD 暴露 × 纯曲线（公开曲线按 TMREL 归一），25 岁及以上、五病因（无糖尿病，文件里的键写作 T2DM）；D = 卫星暴露 × 纯曲线，25+、五病因；
E = GEMM 曲线（Burnett 2018），25+、五病因。锚定方法把情景 PAF 锚定到 GBD 自己的归因：PAF0 = 1 − (1 − PAF_obs)·RR(C_obs)/RR(C0)。

Paths are relative to `reference_outputs/` (outputs of `run_all.sh`) or to the release root (`aggregates/`). "Paper" refers to the main text, tables and figures of the paper; S-numbers refer to its supplementary material.

## Output tables

### `output/engine_matrix/engine_matrix.csv`

**Avoided deaths by method, scope and metric (Figure 2A, Tables S9 and S16)**

Produced by `R/49_engine_matrix.R`. Units: deaths (count).
Deaths avoided in each year relative to exposure held at its 2013 level (main scenario, method A), and the same quantity under four alternative methods (the six methods of the paper). Lung cancer uses 10-year moving-average exposure.

| Field | Definition |
|---|---|
| `engine` | Method A-E (the column keeps its original name, engine; see the conventions at the top of this document). |
| `scope` | all_6 = ages 2 years and over, six causes (IHD, stroke, COPD, lung cancer and diabetes mellitus from 25 years, LRI from 2 years; no attribution is published below 2 years, so this is the full published scope; all_6 is the label used in the files); 25+_5 = ages 25+, five causes (no diabetes mellitus). |
| `metric` | annual = avoided deaths in that year; cum_2014_2023 = cumulative 2014-2023; cum_2014_2019 = cumulative 2014-2019. |
| `year` | Calendar year (missing for cumulative metrics). |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/engine_matrix/by_cause_full_years.csv`

**Avoided deaths by cause and year, method A (Figures 1C and S4, Appendix 6, Table S3)**

Produced by `R/56_matrix_extras.R`. Units: deaths (count).
Draw-level estimate by cause, 2014-2023; "Total" includes diabetes mellitus (T2DM in this file; <100 per year). The interval of the Total row is the 2.5th and 97.5th percentile of the joint draws of method A (the same draws as the annual rows of engine_matrix.csv), so it is narrower than the sum of the per-cause bounds, whose errors partly cancel; the Total value equals the sum of the causes. Until 2026-12-07 the Total row carried the summed bounds.

| Field | Definition |
|---|---|
| `cause` | IHD, Stroke, COPD, Lung cancer, LRI, T2DM, Total. T2DM is the label used in the files for diabetes mellitus (GBD 2023 cause 587, all types). |
| `year` | Calendar year. |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/engine_matrix/by_cause_ui_key_years.csv`

**Avoided deaths by cause in the key years, method A (the key years of Table S3; Figure S4A)**

Produced by `R/49_engine_matrix.R`. Units: deaths (count).
2017, 2019, 2020 and 2023.

| Field | Definition |
|---|---|
| `year` | Calendar year. |
| `cause` | Cause (no Total row). |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/engine_matrix/hold2013_annual_total_draws.csv`

**Monte Carlo draws of annual avoided deaths, method A (Figure 1A)**

Produced by `R/49_engine_matrix.R`. Units: deaths (count).
One row per year 2011-2023; V1-V2000 are the joint draws. The 95% band in Figure 1A is the 2.5th-97.5th percentile across draws.

| Field | Definition |
|---|---|
| `year` | Calendar year. |
| `V1 … V2000` | Joint Monte Carlo draws: one column per draw (V1 to V2000). |

### `output/engine_matrix/ladder_ui.csv`

**Forward ladder: deaths avoidable per year by lowering 2023 exposure to a target level (Figure 5A, Appendix 9, Table S17)**

Produced by `R/49_engine_matrix.R`. Units: deaths (count).
Instantaneous exposure change from 32.0 µg/m³; rung = target annual-mean PM2.5 (µg/m³): 25, 20, 15, 10, 5 = WHO interim targets and guideline; 2.4 = TMREL floor.

| Field | Definition |
|---|---|
| `rung` | Target PM2.5 concentration (µg/m³). |
| `engine` | Method A (ages 2+, six causes), C or E (ages 25+, five causes). |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/engine_matrix/engine_Aprime.csv`

**Matched-scope cross-check (row A-prime of the six methods in Figure 2A and Table S16)**

Produced by `R/63_p1_fixes.R`. Units: deaths (count).
Method A restricted to ages 25+ and five causes, i.e. the scope of methods C and E; compares anchoring with the pure-curve method on identical cells.

| Field | Definition |
|---|---|
| `year` | Calendar year. |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/engine_matrix/yll_matrix.csv`

**Life-years avoided, by method (Figures 1D and S4, Appendix 6, Table S4)**

Produced by `R/56b_yll_matrix_fix.R`. Units: life-years (count).
Avoided deaths in each cell multiplied by that cell's years of life lost per death (GBD 2023 YLLs); interval scaled from the cause-level death draws.

| Field | Definition |
|---|---|
| `engine` | Method A-E. |
| `metric` | annual = life-years avoided in that year; cum_2014_2023; cum_2014_2019. |
| `year` | Calendar year (missing for cumulative metrics). |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/engine_matrix/yll_endpoints.csv`

**Life-years avoided, annual series and cumulative totals to 2019 and 2023, method A**

Produced by `R/54_yll_endpoints.R`. Units: life-years (count).
Point estimates; 2011-2013 are pre-policy years (no counterfactual difference, values reflect exposure fluctuations around 2013).

| Field | Definition |
|---|---|
| `year` | Calendar year. |
| `yll_avoided` | Life-years avoided in the year. |
| `cum_all` | Cumulative from 2014. |
| `cum_2019` | Cumulative 2014-2019 (missing after 2019). |

### `output/engine_matrix/crude_rates.csv`

**Crude avoided-death rate per 100,000 population, method A (Figure 1E, Appendix 1, Table S9)**

Produced by `R/56_matrix_extras.R`. Units: per 100,000 population.
Annual median of the draws divided by the GBD all-age population of the same year.

| Field | Definition |
|---|---|
| `year` | Calendar year. |
| `rate` | Avoided deaths per 100,000 population. |
| `rate_lo` | Lower 95% bound. |
| `rate_hi` | Upper 95% bound. |

### `output/engine_matrix/asr_hold2013.csv`

**Age-standardised avoided-death rate, method A (Figure 1E, Appendix 1, Table S9)**

Produced by `R/53_asr.R`. Units: per 100,000 population.
Direct standardisation to China's 2013 age structure.

| Field | Definition |
|---|---|
| `year` | Calendar year. |
| `asr` | Age-standardised avoided deaths per 100,000. |

### `output/engine_matrix/population_total.csv`

**All-age population of the cells, by year**

Produced by `R/56_matrix_extras.R`. Units: persons.
Sum of the cell populations (GBD 2023, ages in the analysis).

| Field | Definition |
|---|---|
| `year` | Calendar year. |
| `pop` | Population (persons). |

### `output/engine_matrix/paf_bias_sensitivity.csv`

**Sensitivity of method A to bias in the published attribution level (Figure 2C, Appendix 7, "Attribution level")**

Produced by `R/56_matrix_extras.R`. Units: deaths (count) and percent.
The published PAF is shifted by a constant level, a linear drift, or an amount proportional to the cumulative exposure decline; the estimate is rescaled by the factorisation in Methods.

| Field | Definition |
|---|---|
| `scenario` | Bias scenario. |
| `y2023` | Avoided deaths in 2023 under the scenario. |
| `pct23` | Change in 2023 relative to the primary estimate (%). |
| `cum` | Cumulative 2014-2023 under the scenario. |
| `pctcum` | Change in the cumulative total (%). |

### `output/engine_matrix/sat_weighting_sensitivity.csv`

**Sensitivity of the national satellite series to the population-weighting scheme (Appendix 3, item 4)**

Produced by `R/62_audit_extras.R`. Units: µg/m³ and µg/m³ per year.
ACAG provincial population-weighted means aggregated to the national value with ACAG yearly populations, populations fixed at 2013 or 2023, or equal province weights.

| Field | Definition |
|---|---|
| `scheme` | Weighting scheme. |
| `y13` | National value in 2013 (µg/m³). |
| `y23` | National value in 2023 (µg/m³). |
| `slope` | Average annual change 2013-2023 (µg/m³ per year). |

### `output/engine_matrix/exposure_draw_corr.csv`

**Cumulative 2014-2023 avoided deaths with independent and fully persistent exposure errors (Appendix 14, "Exposure-error persistence")**

Produced by `R/62_audit_extras.R`. Units: deaths (count).
ind = exposure errors drawn independently each year (default); pers = one exposure draw per cell shared across years.

| Field | Definition |
|---|---|
| `draws` | ind or pers. |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |
| `width` | upper - lower. |

### `output/engine_matrix/death_error_persistence.csv`

**Avoided deaths and life-years of method A under three assumptions about the correlation of death-count errors across years, with the cumulative path by year (Figures 1B, 2D, and S9, Appendix 14, Table S13)**

Produced by `R/86_death_error_persistence.R`. Units: deaths (count); life-years (count).
The curve and exposure draws are those of the main analysis; only the correlation of the death-count draws changes. independent = a separate draw for every cell and year, as in the draws of the main analysis; persistent_cell = one death-count draw per age × sex × cause cell for all years (the main paper reports cumulative totals with this interval); shared_cause = one draw per cause for all cells and years (an extreme). The independent rows reproduce method A in engine_matrix.csv and yll_matrix.csv.

| Field | Definition |
|---|---|
| `analysis` | independent, persistent_cell or shared_cause. |
| `rho` | Within-cluster correlation of the death-count errors (0 or 1). |
| `n_clusters` | Number of error clusters (missing for independent). |
| `metric` | annual = one year; cum_2014_2023; cum_2014_2019; cum_path = cumulative from 2014 up to the year of the row (Figure 1B uses the persistent_cell rows). |
| `year` | Calendar year (the last year of the period for cumulative metrics). |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |
| `rel_lower` | lower / value - 1. |
| `rel_upper` | upper / value - 1. |
| `yll_value` | Life-years avoided over the period (cumulative metrics only). |
| `yll_lower` | Lower bound of the 95% interval of the life-years. |
| `yll_upper` | Upper bound. |
| `yll_rel_lower` | yll_lower / yll_value - 1. |
| `yll_rel_upper` | yll_upper / yll_value - 1. |

### `output/engine_matrix/province_aggregation.csv`

**Avoided deaths of method B with the curves applied to national mean exposure and to provinces (Figures 2D and S10, Appendix 14, Table S14)**

Produced by `R/87_province_aggregation.R`. Units: deaths (count); µg/m³; million persons.
Point estimates, no draws; exposure is the satellite product (ACAG V6.GL.03). A_national = curves applied to the national population-weighted mean exposure (method B as published); A_level = each province at its own 2013 exposure with the national decline; A_decline = the national 2013 exposure with the decline observed in each province; A_province = each province at its own 2013 exposure and with its own decline, the unattributed deaths of each national cell being allocated to provinces in proportion to population. The last row sums the years 2014-2023.

| Field | Definition |
|---|---|
| `metric` | annual = one year; cumulative 2014-2023 = sum over the years. |
| `year` | Calendar year (missing for the cumulative row). |
| `x_nat` | National population-weighted exposure of the year (µg/m³). |
| `x_nat_cf` | National population-weighted exposure of 2013, weighted by the population of the year (µg/m³). |
| `pop_million` | Population of the 31 provinces (millions). |
| `sd_prov_2013` | Population-weighted standard deviation of the 2013 exposure across provinces (µg/m³). |
| `sd_prov` | Same for the exposure of the year. |
| `mean_change` | Population-weighted mean change of exposure since 2013 (µg/m³). |
| `sd_change` | Population-weighted standard deviation of that change. |
| `r_level_change` | Population-weighted correlation of the 2013 exposure with the change since 2013. |
| `A_national` | Avoided deaths with the curves applied to national mean exposure. |
| `A_level` | Provincial 2013 levels, national decline. |
| `A_decline` | National level, provincial declines. |
| `A_province` | Province by province. |
| `ratio_level` | A_level / A_national. |
| `ratio_decline` | A_decline / A_national. |
| `ratio` | A_province / A_national. |

### `output/engine_matrix/province_aggregation_by_cause_2023.csv`

**Avoided deaths in 2023 by cause, curves applied to national mean exposure and province by province, method B (Figure S10C, Appendix 14)**

Produced by `R/87_province_aggregation.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `cause` | Cause. |
| `A_national` | Curves applied to national mean exposure. |
| `A_province` | Each province at its own exposure. |
| `ratio` | A_province / A_national. |

### `output/supp_analyses/sens_v017.csv`

**Sensitivity of the 2019 and 2023 endpoints and of the 2013 exposure level (Figures 2B and S8, Results 3.1-3.3, Table S10)**

Produced by `R/83_sens_v017.R`. Units: deaths (count).
Method A re-run with one input changed at a time: primary = as published; anchor_up = 2013 exposure raised to the value in detail (µg/m³); share_jump_removed = 2023 published PAF rescaled so that the ambient share is the 2022 value (0.824) or its 2013-2022 linear trend (0.839); deaths_2019_base = death counts of every year replaced by the 2019 cell values.

| Field | Definition |
|---|---|
| `analysis` | Analysis family. |
| `detail` | Variant. |
| `metric` | annual, cum_2014_2019 or cum_2014_2023. |
| `year` | Endpoint year (2017, 2019, 2020, 2023 for annual). |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |
| `deaths` | Deaths in the cells of that year (sum). |
| `paf` | Deaths-weighted published PAF of that year. |

### `output/supp_analyses/engine_age_anchored19.csv`

**Method A with age-specific relative risks from the GBD 2019 curves (Figure 2C, Appendix 7, "Age-specific anchoring")**

Produced by `R/64_supp_analyses.R`. Units: deaths (count).
IHD and stroke use age-specific GBD 2019 curves (ages 25-95); other causes use the GBD 2019 all-age curves. Last row = cumulative 2014-2023.

| Field | Definition |
|---|---|
| `year` | Calendar year (missing for the cumulative row). |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/supp_analyses/lag_sweep.csv`

**Avoided deaths in 2023 and cumulative 2014-2023 under lung-cancer exposure windows of 1, 5, 10, 15 and 20 years (Figure 2C, Appendix 7, "Lung-cancer lag window")**

Produced by `R/64_supp_analyses.R`. Units: deaths (count).
Method A with the moving-average window of lung-cancer exposure varied; the 10-year window (lag = 10) is the main specification, and its row equals method A in engine_matrix.csv. Point estimates, no draws.

| Field | Definition |
|---|---|
| `lag` | Length of the moving-average window in years (1 = current-year exposure; 10 = main specification). |
| `lc_2023` | Avoided lung-cancer deaths in 2023. |
| `total_2023` | Avoided deaths from all six causes in 2023. |
| `cum` | Cumulative avoided deaths 2014-2023. |

### `output/supp_analyses/engine_trend.csv`

**Counterfactuals that extrapolate the pre-2013 exposure trend (Appendix 1)**

Produced by `R/64_supp_analyses.R`. Units: deaths (count).
trend_1998 and trend_2003 = linear trend of 1998-2012 or 2003-2012 extrapolated after 2013; reported as methodological references only.

| Field | Definition |
|---|---|
| `scenario` | Counterfactual. |
| `metric` | y2023 = 2023; cum2014_23 = cumulative 2014-2023. |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/supp_analyses/calibration_2013.csv`

**Published versus pure-curve PAF in 2013 (Appendix 7, "Uncertainty decomposition and calibration")**

Produced by `R/64_supp_analyses.R`. Units: proportion.
What anchoring absorbs: paf_curve is the PAF implied by the public curves at the official 2013 exposure (51.7 µg/m³).

| Field | Definition |
|---|---|
| `cause_id` | GBD cause id. |
| `cause` | Cause. |
| `paf_pub` | Published ambient-PM PAF (deaths-weighted). |
| `paf_curve` | Pure-curve PAF. |
| `ratio` | paf_pub / paf_curve. |

### `output/supp_analyses/variance_components.csv`

**Draw-level variance of method A for each combination of uncertainty sources**

Produced by `R/64_supp_analyses.R`. Units: variance (deaths²).
Flags rr (curve draws), ex (exposure draws), dd (death-count draws) say which sources vary; y23 = variance of the 2023 total, cum = variance of the cumulative 2014-2023 total.

| Field | Definition |
|---|---|
| `rr` | TRUE if curve uncertainty is on. |
| `ex` | TRUE if exposure uncertainty is on. |
| `dd` | TRUE if death-count sampling is on. |
| `y23` | Variance of the 2023 total. |
| `cum` | Variance of the cumulative total. |

### `output/supp_analyses/variance_shapley.csv`

**Three-factor Shapley shares of the draw-level variance, method A (Appendix 7)**

Produced by `R/64_supp_analyses.R`. Units: share of total variance.
The three shares add to 1 (Shapley additivity; asserted by the script). Rounded: deaths 88% and curves 12% for 2023; curves 54% and deaths 46% for the cumulative total.

| Field | Definition |
|---|---|
| `component` | Uncertainty source. |
| `y23_share` | Share for the 2023 total. |
| `cum_share` | Share for the cumulative 2014-2023 total. |

### `output/supp_analyses/rank_mc_yearcorr.csv`

**Ranking probabilities with within-country correlation of exposure errors (Appendix 2)**

Produced by `R/64_supp_analyses.R`. Units: probability.
Monte Carlo over the published exposure intervals (10,000 draws); rho = correlation between a country's 2013 and 2023 exposure errors.

| Field | Definition |
|---|---|
| `rho` | Within-country correlation of the 2013 and 2023 errors. |
| `P1` | P(China ranks first in absolute decline). |
| `Ptop3` | P(China in the top three). |
| `Pcn_gt_sg` | P(China's decline exceeds Singapore's). |
| `sd_cn` | Standard deviation of China's annualised decline (µg/m³ per year). |
| `sd_sg` | Same for Singapore. |

### `output/supp_analyses/station_tri.csv`

**Three-way comparison of national PM2.5, 2015-2019: ground stations, GBD, satellite, official city means (Figure 4B, Results 3.3, Appendix 3 item 5)**

Produced by `R/66_station_adjudicate.R`. Units: µg/m³.
Stations = homogenised 1,309-site dataset, province-population-weighted after point-in-province assignment; GBD and satellite = national population-weighted series; mee_city = official annual mean of the monitored cities (338/339 cities).

| Field | Definition |
|---|---|
| `year` | Year. |
| `station_pw` | Station network, population-weighted mean. |
| `gbd` | GBD 2023 national exposure. |
| `sat` | Satellite national series (ACAG V6.GL.03). |
| `mee_city` | Official city mean (missing in 2015). |
| `station_minus_gbd` | station_pw - gbd. |
| `station_minus_sat` | station_pw - sat. |

### `output/supp_analyses/station_tri_2013.csv`

**Ground-based adjudication of the 2013 level (Appendix 3 item 5)**

Produced by `R/66_station_adjudicate.R`. Units: µg/m³.
station_adjudicated = the 2013 74-city mean (72) bridged by the 2015 station/74-city ratio.

| Field | Definition |
|---|---|
| `year` | 2013. |
| `station_adjudicated` | Station-equivalent 2013 value. |
| `gbd` | GBD 2013 exposure. |
| `sat` | Satellite 2013 exposure. |

### `output/multi_audit/hap_share_aggregate.csv`

**Attributable deaths and PAFs of ambient and household PM2.5, five adult causes combined, China and India 2011-2023 (Figures S2 and S3, Results 3.6, Table 1, Table S15)**

Produced by `R/78_hap_share_test.R`. Units: deaths (count), proportion, µg/m³.
Deaths-weighted aggregates of the cell table. paf_pm = paf_oap + paf_hap; share_oap = paf_oap / paf_pm. oap_lo, oap_hi, hap_lo and hap_hi are sums of the published lower and upper bounds (over cells, and over causes where more than one enters), so they are wider than an interval of the sum would be, and oap_lo and oap_hi are empty where the cell table carries no published interval; none of the figures of the paper uses these four columns.

| Field | Definition |
|---|---|
| `location_id` | GBD location id (6 China, 163 India). |
| `location` | Country. |
| `year` | Year. |
| `x` | Official ambient PM2.5 (µg/m³). |
| `deaths` | Deaths from the five causes, ages 25+. |
| `oap` | Deaths attributed to ambient PM2.5. |
| `oap_lo` | Lower bound of oap. |
| `oap_hi` | Upper bound of oap. |
| `hap` | Deaths attributed to household air pollution from solid fuels. |
| `hap_lo` | Lower bound of hap. |
| `hap_hi` | Upper bound of hap. |
| `paf_oap` | oap / deaths. |
| `paf_hap` | hap / deaths. |
| `paf_pm` | paf_oap + paf_hap. |
| `share_oap` | Ambient share of the total-PM2.5 PAF. |
| `lrr_oap` | -ln(1 - paf_oap). |
| `lrr_pm` | -ln(1 - paf_pm). |
| `access_pct` | World Bank: population with access to clean cooking (%). |
| `p_solid` | 1 - access_pct/100 (proxy for the share using solid fuels). |
| `d_req` | Change in ln RR that the public curves require for the ambient exposure change 2013-2023 (deaths-weighted over causes; same value on every row of a country). |
| `pe_hap_over_e` | (1 - share_oap)/share_oap = P_HAP·E_HAP / E_OAP implied by the split. |
| `pe_hap` | x × pe_hap_over_e. |
| `e_hap_implied` | pe_hap / p_solid (µg/m³). |

### `output/multi_audit/hap_share_by_cause.csv`

**Attributable deaths and PAFs by cause, China and India 2011-2023 (Figure S3E, Table S2)**

Produced by `R/78_hap_share_test.R`. Units: deaths (count), proportion.
comparable = TRUE for the five adult causes (ambient cells are ages 25+, the same scope as the household attribution); LRI is listed only (household all ages, ambient ages 2+).

| Field | Definition |
|---|---|
| `location_id` | GBD location id. |
| `location` | Country. |
| `year` | Year. |
| `cause_id` | GBD cause id. |
| `cause` | Cause. |
| `deaths` | Deaths. |
| `oap` | Ambient-PM-attributable deaths. |
| `oap_lo` | Lower bound. |
| `oap_hi` | Upper bound. |
| `n_cells` | Number of age-sex cells (24 for adult causes, 34 for LRI). |
| `hap` | Household-air-pollution-attributable deaths. |
| `hap_lo` | Lower bound. |
| `hap_hi` | Upper bound. |
| `comparable` | TRUE for the five adult causes. |
| `paf_oap` | oap / deaths. |
| `paf_hap` | hap / deaths. |
| `paf_pm` | paf_oap + paf_hap. |
| `share_oap` | paf_oap / paf_pm. |

### `output/multi_audit/hap_share_endpoints.csv`

**Endpoint changes and decomposition: ambient, household and total-PM2.5 attribution (Figure S2E, Table S15)**

Produced by `R/78_hap_share_test.R`. Units: deaths (count), proportion, µg/m³.
pair = 2013-2023 or first-last (2011-2023). d_req and the two ratios use each pair's own window, weighted by the baseline-year deaths (the first-last rows were corrected on 2026-12-10; they had used the 2013-2023 denominator). oap1_if_share0 = ambient-attributable deaths in the later year had the ambient share stayed at its earlier value.

| Field | Definition |
|---|---|
| `location` | Country. |
| `pair` | Years compared. |
| `year0` | Earlier year. |
| `year1` | Later year. |
| `x0` | Ambient PM2.5 in the earlier year. |
| `x1` | Ambient PM2.5 in the later year. |
| `paf_oap0` | Ambient PAF, earlier year. |
| `paf_oap1` | Ambient PAF, later year. |
| `paf_pm0` | Total-PM2.5 PAF, earlier year. |
| `paf_pm1` | Total-PM2.5 PAF, later year. |
| `share0` | Ambient share, earlier year. |
| `share1` | Ambient share, later year. |
| `oap0` | Ambient-attributable deaths, earlier year. |
| `oap1` | Ambient-attributable deaths, later year. |
| `hap0` | Household-attributable deaths, earlier year. |
| `hap1` | Household-attributable deaths, later year. |
| `pm0` | oap0 + hap0. |
| `pm1` | oap1 + hap1. |
| `deaths0` | Deaths, earlier year. |
| `deaths1` | Deaths, later year. |
| `oap1_if_share0` | share0 × paf_pm1 × deaths1. |
| `d_ln_paf_oap` | ln(paf_oap1) - ln(paf_oap0). |
| `d_ln_paf_pm` | ln(paf_pm1) - ln(paf_pm0). |
| `d_lrr_oap` | Change in -ln(1 - paf_oap). |
| `d_lrr_pm` | Change in -ln(1 - paf_pm). |
| `d_ln_share` | ln(share1) - ln(share0). |
| `check` | ln paf_oap change - ln paf_pm change - ln share change (0 by identity). |
| `d_req` | Change in ln RR required by the public curves for ambient exposure alone. |
| `ratio_oap` | d_lrr_oap / d_req. |
| `ratio_pm` | d_lrr_pm / d_req. |
| `paf_pm_lo0` | Lower bound of paf_pm0 (from the published intervals). |
| `paf_pm_hi0` | Upper bound of paf_pm0. |
| `paf_pm_lo1` | Lower bound of paf_pm1. |
| `paf_pm_hi1` | Upper bound of paf_pm1. |

### `output/multi_audit/hap_share_share_constancy.csv`

**Constancy of the ambient share across the five adult causes (Figures S3C and D, Results 3.6, first check, Table 1)**

Produced by `R/78_hap_share_test.R`. Units: proportion.

| Field | Definition |
|---|---|
| `location` | Country. |
| `year` | Year. |
| `s_min` | Smallest ambient share across causes. |
| `s_max` | Largest ambient share across causes. |
| `s_ratio` | s_max / s_min. |
| `n_causes` | Number of causes (5). |

### `output/multi_audit/hap_share_required.csv`

**Change in ln RR required by the public curves for ambient exposure alone, 2013-2023, by cause (Appendix 5, Table S15)**

Produced by `R/78_hap_share_test.R`. Units: ln RR.

| Field | Definition |
|---|---|
| `location_id` | GBD location id. |
| `cause_id` | GBD cause id. |
| `cause` | Cause. |
| `d_req` | Required change in ln RR at the official exposures. |
| `w0` | 2013 deaths of the cause (weight). |

### `output/multi_audit/multi_country_summary.csv`

**Reference-country check, one row per country, 2013-2023 (Figure S2C and D, Results 3.6, Table S15, Appendix 5)**

Produced by `R/71_multi_country_table.R`. Units: see column definitions.
Six causes, ages 2+, both sexes. "Required" changes are what the public GBD 2023 curves need at the official exposures; "observed" changes come from the published attribution. The inversion columns (inv_*, fvu_*, rss_*, kf*, kappa*, slope_*) belong to the implied-exposure calculation described in Appendix 5 of the paper.

| Field | Definition |
|---|---|
| `tag` | cn = China; in = India; sg, be, lu, fr, cz, sk = Singapore, Belgium, Luxembourg, France, Czechia, Slovakia (reference countries). |
| `id` | GBD location id. |
| `name` | Country. |
| `group` | Role of the country in the check. |
| `x0` | Official ambient PM2.5 in 2013 (µg/m³). |
| `x1` | Official ambient PM2.5 in 2023 (µg/m³). |
| `dx_official` | x1 - x0. |
| `slope_official` | dx_official / (2023 - 2013). |
| `off_rel` | dx_official / x0. |
| `paf0_raw` | Published ambient PAF in 2013 (deaths-weighted, six causes). |
| `paf1_raw` | Published ambient PAF in 2023. |
| `paf1_adj` | 2023 PAF with 2013 death weights. |
| `dpaf` | paf1_raw - paf0_raw. |
| `dpaf_comp` | Part of dpaf due to the changing cell composition (population ageing). |
| `dpaf_within` | Part of dpaf within cells. |
| `share_within` | dpaf_within / dpaf. |
| `rreff0` | 1/(1 - paf0_raw), effective RR in 2013. |
| `rreff1` | 1/(1 - paf1_raw), effective RR in 2023. |
| `dlnrr_obs` | Observed change in ln RR of the published attribution (deaths-weighted). |
| `dlnrr_exp6` | Change in ln RR required by the public curves, six causes (2013 death weights). |
| `dlnrr_exp5` | Same, five causes without diabetes mellitus. |
| `response_ratio` | dlnrr_obs / dlnrr_exp6. |
| `within_median` | Median within-cell change in ln RR. |
| `n_wrong_sign` | Number of causes whose within-cell median change has the wrong sign. |
| `paf0_t2dm` | Published PAF of diabetes mellitus (T2DM in the field name) in 2013. |
| `paf1_t2dm` | Published PAF of diabetes mellitus (T2DM) in 2023. |
| `paf1_t2dm_adj` | 2023 PAF of diabetes mellitus (T2DM) with 2013 death weights. |
| `inv0_shared` | Implied 2013 exposure of the unconstrained inversion (µg/m³). |
| `inv1_shared` | Implied 2023 exposure of the unconstrained inversion. |
| `slope_inv` | Annualised change of the implied path. |
| `slope_lo` | Same under the lower curve. |
| `slope_hi` | Same under the upper curve. |
| `out_n_y0` | Number of years tested from 2013. |
| `out_y0` | Years with the official exposure outside the implied band. |
| `mad_out_y0` | Mean absolute distance outside the band. |
| `out_n_2011` | Number of years tested from 2011. |
| `out_2011` | Years outside the band from 2011. |
| `kf0` | k-free implied exposure in 2013 with the GBD 2019 curves. |
| `kf1` | Same in 2023. |
| `slope_kfree` | Annualised change of the k-free path. |
| `kappa_mult` | Global scale factor of the GBD 2019 four-cause inversion. |
| `kf_out_2011` | Years with the official exposure outside the k-free interval. |
| `kf_n_2011` | Number of years tested. |
| `exp_dlrr_ihd` | Required change in ln RR, IHD. |
| `exp_dlrr_stroke` | Required change, stroke. |
| `exp_dlrr_copd` | Required change, COPD. |
| `exp_dlrr_lc` | Required change, lung cancer. |
| `exp_dlrr_lri` | Required change, LRI. |
| `mean_abs_exp5` | Mean absolute required change over the five causes. |
| `rss_shared_min` | Residual sum of squares at the best implied path. |
| `rss_shared_official` | Residual sum of squares at the official path. |
| `tss_shared` | Total sum of squares (flat path). |
| `fvu_min` | Fraction of variance unexplained, best path. |
| `fvu_official` | Fraction of variance unexplained, official path. |
| `rss_official_over_min` | rss_shared_official / rss_shared_min. |
| `inv_y1_given_off_y0` | Implied 2023 exposure when 2013 is fixed at its official value (the quantity plotted in Figure S2D). |
| `fvu_y1_given_off_y0` | Fraction of variance unexplained for that conditional inversion. |
| `inv_y0_given_off_y1` | Implied 2013 exposure when 2023 is fixed at its official value. |
| `fvu_y0_given_off_y1` | Fraction of variance unexplained for that inversion. |
| `lrr_shrink_inv` | Change in ln RR of the IHD curve along the implied path. |
| `above_band_2013` | TRUE if the official 2013 exposure lies above the implied band. |
| `below_band_2013` | TRUE if below. |
| `above_band_2023` | TRUE if the official 2023 exposure lies above the band. |
| `below_band_2023` | TRUE if below. |
| `wrong_k` | Causes with a wrong-signed change among those with |required change| >= 0.01. |
| `wrong_m` | Number of such causes. |
| `best_rel` | Relative change of the implied path. |
| `kf_rel` | Relative change of the k-free path. |
| `cond1_gap` | inv_y1_given_off_y0 - x1. |
| `cond0_gap` | inv_y0_given_off_y1 - x0. |
| `cond1_rel` | (inv_y1_given_off_y0 - x0)/x0. |

### `output/multi_audit/multi_country_within.csv`

**Within-cell changes in ln RR by cause and country, 2013-2023 (Figure S2C, Appendix 5)**

Produced by `R/71_multi_country_table.R`. Units: ln RR.
A cell = cause × age group × sex; only cells present in both years.

| Field | Definition |
|---|---|
| `tag` | cn = China; in = India; sg, be, lu, fr, cz, sk = Singapore, Belgium, Luxembourg, France, Czechia, Slovakia (reference countries). |
| `location` | Country. |
| `cause` | Cause. |
| `n` | Number of cells. |
| `med_d` | Median within-cell change in ln RR. |
| `mean_d` | Mean within-cell change. |
| `q05` | 5th percentile. |
| `q95` | 95th percentile. |
| `exp_d` | Change required by the public curve at the official exposures. |
| `wrong_sign` | TRUE if the median change has the opposite sign to exp_d. |
| `share_right` | Share of cells whose change has the sign of exp_d. |

### `output/supp_analyses/sg_excl_v017.csv`

**Reference-country check pooled with and without Singapore (Appendix 14, Table S11)**

Produced by `R/84_sg_excl_v017.R`. Units: see column definitions.
Aggregates are deaths-weighted across countries; dobs and req use the same definition as multi_country_summary.csv.

| Field | Definition |
|---|---|
| `set` | six = six reference countries; five_excl_sg = without Singapore. |
| `n_countries` | Number of countries. |
| `n_strata` | Country-cause strata with |required change| >= 0.01. |
| `n_wrong` | Strata with a wrong-signed median change. |
| `paf0` | Pooled published PAF, 2013. |
| `paf1` | Pooled published PAF, 2023. |
| `dobs` | Observed change in ln RR (pooled). |
| `req` | Required change in ln RR (2013 deaths-weighted). |
| `ratio` | dobs / req. |
| `gap_min` | Smallest |implied 2023 exposure - official 2023 exposure| (µg/m³). |
| `gap_max` | Largest. |

### `output/supp_analyses/sg_diag_v017.csv`

**Diagnostics for the Singapore shortfall (Appendix 14)**

Produced by `R/84_sg_excl_v017.R`. Units: see column definitions.

| Field | Definition |
|---|---|
| `tag` | cn = China; in = India; sg, be, lu, fr, cz, sk = Singapore, Belgium, Luxembourg, France, Czechia, Slovakia (reference countries). |
| `x0` | Official exposure 2013. |
| `x1` | Official exposure 2023. |
| `x0s` | Mean official exposure 2012-2014. |
| `x1s` | Mean official exposure 2021-2023. |
| `x12` | Official exposure 2012. |
| `x14` | Official exposure 2014. |
| `x_lo` | Lowest official exposure 2008-2023. |
| `x_hi` | Highest. |
| `x_sd` | Standard deviation of the official series 2008-2023. |
| `x2013` | Official exposure 2013. |
| `x2015` | Official exposure 2015. |
| `n_higher_2013` | Number of years since 2008 with a higher exposure than 2013. |
| `n_since` | Number of years since 2008 (16). |
| `dobs` | Observed change in ln RR (as in multi_country_summary.csv). |
| `req` | Required change. |
| `ratio` | dobs / req. |
| `ratio_smooth` | dobs with the required change evaluated at three-year-mean exposures. |
| `wr_min` | Smallest within-cause deaths-weighted ratio (five informative causes). |
| `wr_max` | Largest. |
| `wr_t2dm` | Same for diabetes mellitus (T2DM). |
| `n_informative` | Number of causes with |required change| >= 0.01. |
| `n_wrong` | Number of those with a wrong-signed median change. |

### `output/composition/composition_paf_six.csv`

**Aggregate PAF of the six causes: raw and standardised to 2013 death weights (Appendix 5)**

Produced by `R/60_composition_paf.R`. Units: proportion.

| Field | Definition |
|---|---|
| `year` | Year. |
| `raw` | Deaths-weighted PAF with current-year weights. |
| `adj` | PAF with 2013 cell weights. |

### `output/composition/composition_paf_t2dm.csv`

**Aggregate diabetes mellitus PAF (T2DM in the file name): raw and standardised to 2013 death weights (Appendix 5)**

Produced by `R/60_composition_paf.R`. Units: proportion.

| Field | Definition |
|---|---|
| `year` | Year. |
| `raw` | Deaths-weighted PAF with current-year weights. |
| `adj` | PAF with 2013 cell weights. |

### `output/composition/within_stratum_dlrr.csv`

**Within-cell changes in effective ln RR, China, 2013-2023 (Appendix 5)**

Produced by `R/60_composition_paf.R`. Units: ln RR.

| Field | Definition |
|---|---|
| `cause_id` | GBD cause id. |
| `age_id` | GBD age-group id. |
| `sex_id` | 1 male, 2 female. |
| `lrr13` | -ln(1 - paf_obs) in 2013. |
| `lrr23` | Same in 2023. |
| `d` | lrr23 - lrr13. |

### `output/engine_matrix/paf_jump_decomposition_2022_2023.csv`

**Decomposition of the 2022-2023 change of the aggregate PAF into composition and within-cell change (Appendix 14, "COVID-era registration")**

Produced by `R/62_audit_extras.R`. Units: change in PAF (proportion).

| Field | Definition |
|---|---|
| `change` | total = observed change; composition = change if only cell weights changed; within = change within cells. |
| `paf_change` | Change in the deaths-weighted PAF. |

### `output/engine_matrix/paf_by_cause_2013_2022_2023.csv`

**Published ambient PAF by cause in 2013, 2022 and 2023 (Appendix 14, "COVID-era registration")**

Produced by `R/62_audit_extras.R`. Units: proportion.

| Field | Definition |
|---|---|
| `year` | Year. |
| `cause_id` | GBD cause id. |
| `paf` | Ambient-attributable deaths / deaths. |

### `output/burden_national_gbdexpo/decomposition_observed_2013_2023.csv`

**Decomposition of the change in observed ambient-attributable deaths, 2013-2023, into population, death rate and PAF (Figure 1F, Results 3.1)**

Produced by `R/28b_observed_decomposition.R`. Units: deaths (count).
Shapley decomposition of deaths = population × rate × PAF over cells; total = population + rate + paf.

| Field | Definition |
|---|---|
| `scope` | six causes, five adult causes, or a single cause. |
| `cells` | Number of age-sex-cause cells. |
| `total` | Change in attributable deaths. |
| `population` | Part due to population growth and ageing. |
| `rate` | Part due to changing cause-specific death rates. |
| `paf` | Part due to changing PAFs. |

### `output/global_exposure/table_country_trajectories.csv`

**Official ambient PM2.5 by country and year for the 21-country context (Figure 3A, Appendix 2)**

Produced by `R/38_global_exposure.R`. Units: µg/m³.

| Field | Definition |
|---|---|
| `country` | Country. |
| `location_id` | GBD location id. |
| `year` | Year. |
| `mean` | Population-weighted annual mean. |
| `lower` | Lower bound of the 95% interval. |
| `upper` | Upper bound. |

### `output/global_exposure/table_policy_windows.csv`

**Exposure change over policy windows by country (Figure 3A, Appendix 2)**

Produced by `R/38_global_exposure.R`. Units: µg/m³ and µg/m³ per year.

| Field | Definition |
|---|---|
| `country` | Country. |
| `pm1990` | Exposure in 1990. |
| `pm2000` | Exposure in 2000. |
| `pm2010` | Exposure in 2010. |
| `pm2011` | Exposure in 2011. |
| `pm2012` | Exposure in 2012. |
| `pm2013` | Exposure in 2013. |
| `pm2017` | Exposure in 2017. |
| `pm2020` | Exposure in 2020. |
| `pm2023` | Exposure in 2023. |
| `d13_23_yr` | Annualised change 2013-2023. |
| `rel13_23_pct_yr` | Relative change per year 2013-2023 (%). |
| `d90_00_yr` | Annualised change 1990-2000. |
| `rel90_00_pct_yr` | Relative change per year 1990-2000 (%). |
| `d00_10_yr` | Annualised change 2000-2010. |
| `rel00_10_pct_yr` | Relative change per year 2000-2010 (%). |
| `d10_13_yr` | Annualised change 2010-2013. |
| `best_start` | First year of the country's best pre-2013 decade. |
| `best_d_yr` | Annualised change over that decade. |

### `output/global_exposure/country204_decline_ranking.csv`

**Ranking of the 204 GBD countries and territories by absolute decline 2013-2023 (Figure 3C, Appendix 2)**

Produced by `R/48_country_rank204.R`. Units: µg/m³.

| Field | Definition |
|---|---|
| `location_id` | GBD location id. |
| `location_name` | Country or territory. |
| `level` | Level in the GBD location hierarchy (3). |
| `parent_id` | Parent location id. |
| `y13` | Exposure in 2013. |
| `y23` | Exposure in 2023. |
| `ann` | Annualised change 2013-2023 (µg/m³ per year). |

### `output/global_exposure/archive_location_census_by_level.csv`

**Locations in the exposure archive by category (Appendix 3)**

Produced by `R/85_archive_location_census.R`. Units: count of locations.
The archive's summary table covers 925 locations. The paper uses the 204 countries and territories only (R/48).

| Field | Definition |
|---|---|
| `category` | Global; super-region; region; country or territory (level 3 of the GBD location hierarchy); subnational units of levels 4 and 5; identifiers that are in no location hierarchy. |
| `locations` | Number of identifiers in the summary table. |
| `listed_in_codebook` | Of these, the number listed in the record's own codebook. |

### `output/global_exposure/archive_location_census_totals.csv`

**Locations in the exposure archive and in its codebook: totals (Appendix 3)**

Produced by `R/85_archive_location_census.R`. Units: count.

| Field | Definition |
|---|---|
| `item` | Quantity counted. |
| `n` | Count. |

### `output/global_exposure/rank_uncertainty.csv`

**Ranking probabilities and China's best pre-2013 decade (Appendix 2)**

Produced by `R/50_rank_uncertainty.R`. Units: see values.

| Field | Definition |
|---|---|
| `metric` | Quantity. |
| `value` | Value (probability, rank, year or slope). |

### `output/global_exposure/rank_pop50m.csv`

**Ranking of the countries with populations of 50 million or more in 2023 by absolute decline 2013-2023 (Results 3.2, Figure 3B, Appendix 2)**

Produced by `R/89_rank_pop50m.R`. Units: µg/m³; µg/m³ per year.
Population is World Bank indicator SP.POP.TOTL for 2023; countries are attached to GBD locations through data_meta/gbd204_iso3_worldbank.csv. se treats the published 2013 and 2023 intervals as independent normal draws, as in R/50.

| Field | Definition |
|---|---|
| `location_id` | GBD location id. |
| `location_name` | Country or territory (GBD name). |
| `iso3` | ISO3 country code (World Bank). |
| `population_2023` | Population in 2023. |
| `pm2013` | Exposure in 2013. |
| `pm2023` | Exposure in 2023. |
| `ann` | Annualised change 2013-2023 (µg/m³ per year). |
| `se` | Standard error of the annualised change from the published 95% intervals. |
| `rank_in_group` | Rank within the group by absolute decline (1 = largest decline). |
| `rank_204` | Rank among all 204 countries and territories. |

### `output/global_exposure/rank_pop50m_summary.csv`

**Ranking among the countries of 50 million or more: summary (Results 3.2, Appendix 2)**

Produced by `R/89_rank_pop50m.R`. Units: see values.

| Field | Definition |
|---|---|
| `metric` | Quantity. |
| `value` | Value (count, probability, country name or slope). |

### `output/global_exposure/rank_pop50m_thresholds.csv`

**Probability that China has the largest absolute decline among countries above a population threshold (Appendix 2)**

Produced by `R/89_rank_pop50m.R`. Units: see values.

| Field | Definition |
|---|---|
| `threshold_millions` | Population threshold (millions). |
| `n_countries` | Number of countries above the threshold. |
| `P_china_first` | Probability that China has the largest decline (10,000 draws). |
| `runner_up` | Country with the second-largest decline. |

### `output/global_exposure/exposure_diff_intervals.csv`

**Exposure differences between China and India with 95% intervals composed from the published country-year intervals (Results 3.4, Appendix 8)**

Produced by `R/90_exposure_diff_intervals.R`. Units: µg/m³.
Analytic, without draws: each published 95% interval is read as a normal standard deviation ((upper - lower)/3.92), the two terms are treated as independent, and the interval is the difference plus or minus 1.96 standard errors, as in R/50 and R/89. Each row is location_b minus location_a.

| Field | Definition |
|---|---|
| `comparison` | change 2013-2023 (one location, two years) or difference in the same year (two locations, one year). |
| `location_a` | Location of the term being subtracted. |
| `year_a` | Year of the term being subtracted. |
| `mean_a` | Published mean exposure. |
| `lower_a` | Published lower bound of the 95% interval. |
| `upper_a` | Published upper bound of the 95% interval. |
| `location_b` | Location of the other term. |
| `year_b` | Year of the other term. |
| `mean_b` | Published mean exposure. |
| `lower_b` | Published lower bound of the 95% interval. |
| `upper_b` | Published upper bound of the 95% interval. |
| `difference` | mean_b minus mean_a. |
| `se` | Standard error of the difference. |
| `lower` | Lower bound of the 95% interval of the difference. |
| `upper` | Upper bound of the 95% interval of the difference. |

### `output/global_exposure/rank_mc_extended.csv`

**Ranking probabilities with and without Singapore and Luxembourg (Appendix 2)**

Produced by `R/63_p1_fixes.R`. Units: probability.

| Field | Definition |
|---|---|
| `scenario` | all 204 or excluding Singapore and Luxembourg. |
| `P_rank1` | P(China ranks first). |
| `P_top3` | P(China in the top three). |

### `output/global_exposure/sat_rank_all.csv`

**Ranking under satellite exposure, all Natural Earth country units (Appendix 2)**

Produced by `R/51_sat_global_rank.R`. Units: µg/m³.

| Field | Definition |
|---|---|
| `adm0` | Natural Earth country/territory code. |
| `y13` | Area-weighted mean 2013. |
| `y23` | Area-weighted mean 2023. |
| `ann` | Annualised change. |

### `output/global_exposure/grid_asia_divergence.csv`

**GBD gridded versus satellite PM2.5 for Asian countries (Appendix 3)**

Produced by `R/39_grid_asia_divergence.R`. Units: µg/m³.

| Field | Definition |
|---|---|
| `country` | Country. |
| `year` | Year. |
| `ACAG` | Satellite, area-weighted. |
| `GBD` | GBD gridded exposure, area-weighted. |
| `diff` | GBD - ACAG. |

### `output/breakpoint_covid/breakpoint_scan_gbd.csv`

**Breakpoint scan of the GBD exposure series (Results 3.2)**

Produced by `R/43_break_covid.R`. Units: see columns.
Piecewise-linear fits with one or two breakpoints; the minimum BIC gives the dating.

| Field | Definition |
|---|---|
| `model` | 1bp = one breakpoint, 2bp = two breakpoints. |
| `tau1` | First breakpoint year. |
| `tau2` | Second breakpoint year (missing for 1bp). |
| `rss` | Residual sum of squares. |
| `bic` | Bayesian information criterion. |

### `output/breakpoint_covid/breakpoint_scan_satellite.csv`

**Breakpoint scan of the satellite exposure series (Results 3.2)**

Produced by `R/43_break_covid.R`. Units: see columns.

| Field | Definition |
|---|---|
| `model` | 1bp or 2bp. |
| `tau1` | First breakpoint year. |
| `tau2` | Second breakpoint year. |
| `rss` | Residual sum of squares. |
| `bic` | Bayesian information criterion. |

### `output/breakpoint_covid/table_covid_defense.csv`

**Deaths, attributable deaths and avoided deaths around the pandemic years (Appendix 14, "COVID-era registration")**

Produced by `R/43_break_covid.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `year` | Year. |
| `deaths` | Six-cause deaths. |
| `attr` | Ambient-attributable deaths. |
| `pop` | Population. |
| `rate` | deaths / pop. |
| `paf` | attr / deaths. |
| `avoided` | Avoided deaths, method A. |
| `avoided_per_100k` | avoided / pop × 100,000. |

### `output/gbd_grid_provinces/gbd_vs_sat_province_years.csv`

**GBD gridded versus satellite PM2.5 by province (Appendix 3)**

Produced by `R/34_gbd_tif_provinces.R`. Units: µg/m³.

| Field | Definition |
|---|---|
| `adcode` | Provincial administrative code. |
| `year` | Year. |
| `name` | Province (Natural Earth name). |
| `pm_area_gbd` | GBD gridded exposure, area-weighted. |
| `pm_area_sat` | Satellite exposure, area-weighted. |
| `name_cn` | Province (Chinese name). |
| `diff` | pm_area_gbd - pm_area_sat. |

### `output/synth_control/sc_series.csv`

**Synthetic control for the Beijing-Tianjin-Hebei region: actual and synthetic exposure (Appendix 10, Figure S7)**

Produced by `R/58_jjj_synth.R`. Units: µg/m³.

| Field | Definition |
|---|---|
| `year` | Year. |
| `actual` | Exposure in Beijing-Tianjin-Hebei. |
| `synthetic` | Synthetic control (20 donor provinces). |
| `synthetic_nbexcl` | Synthetic control excluding the neighbours Henan and Liaoning. |

### `output/synth_control/placebo.csv`

**In-space placebos of the synthetic control (Appendix 10)**

Produced by `R/58_jjj_synth.R`. Units: µg/m³.

| Field | Definition |
|---|---|
| `donor` | Donor province. |
| `pre` | Pre-2013 RMSPE. |
| `post_mean` | Mean post-2013 gap. |

### `output/synth_control/sc_results.csv`

**Summary measures of the synthetic control (Appendix 10)**

Produced by `R/58_jjj_synth.R`. Units: see values.

| Field | Definition |
|---|---|
| `metric` | Measure. |
| `value` | Value. |

### `output/burden_india/table_china_india_comparison.csv`

**China and India on the same method and anchor years (Figure 3D and E, Results 3.4, Table S5)**

Produced by `R/37_india_burden.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `year` | Year. |
| `avoided` | Avoided deaths. |
| `country` | China or India. |
| `scenario` | hold_2011, hold_2013 or china_path (India on China's relative exposure path). |

### `output/burden_india/table_ui_india_china_path.csv`

**India on China's relative exposure path: uncertainty interval (Figure 3E, Results 3.4, Table S5)**

Produced by `R/37_india_burden.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `year` | Year. |
| `cause` | Cause or TOTAL. |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/burden_india/table_point_india.csv`

**India: point estimates by scenario, year and cause**

Produced by `R/37_india_burden.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `scenario` | hold_2011, hold_2013 or china_path. |
| `year` | Year. |
| `cause_id` | GBD cause id. |
| `cause` | Cause. |
| `avoided` | Avoided deaths. |
| `attr_obs` | Ambient-attributable deaths. |
| `deaths` | Deaths. |
| `paf_obs` | attr_obs / deaths. |

### `output/burden_india/india_engine_sensitivity.csv`

**India on China's path under three methods (Figure S6A, Appendix 8)**

Produced by `R/52_india_context.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `engine` | GBD_anchored_all6 = method A; GBD_curve_25_5 = method C; GEMM_25_5 = method E. |
| `scope` | all_6 or 25+_5. |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/burden_india/india_china_age_baseline.csv`

**Share of avoided deaths at ages 65+ and baseline six-cause mortality, China and India (Appendix 8)**

Produced by `R/52_india_context.R`. Units: proportion and per 100,000.

| Field | Definition |
|---|---|
| `who` | China or India. |
| `avoid65` | Share of avoided deaths at ages 65+. |
| `rate_bl` | Baseline six-cause mortality per 100,000 (2013). |

### `output/burden_india/india_forward_ladder.csv`

**India: deaths avoidable per year by lowering 2023 exposure to a target level (Figure S6B, Table S6, Appendix 8)**

Produced by `R/70_india_forward.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `engine` | GBD_anchored, GBD_curve_tmrel or GEMM_curve. |
| `scope` | all_6 or 25+_5. |
| `class` | Level class of the target. |
| `label` | Target label. |
| `rung` | Target PM2.5 (µg/m³). |
| `avoidable` | Avoidable deaths per year. |
| `lower` | Lower 95% bound. |
| `upper` | Upper 95% bound. |

### `output/forward_ladder_gbd/table_ladder.csv`

**China: forward ladder by method and cause (Figure 5, Appendix 9, Table S17)**

Produced by `R/30_forward_ladder.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `engine` | GBD_anchored, GBD_curve_tmrel or GEMM_curve. |
| `ages` | all or 25+. |
| `cause` | Cause or TOTAL. |
| `avoidable` | Avoidable deaths per year. |
| `rung` | Target PM2.5 (µg/m³). |
| `x` | Target PM2.5 (numeric). |

### `output/gemm_robustness/table_engine_main_scenario.csv`

**Comparison of methods on the main scenario by year and cause (Figure S1, Appendix 4, Table S1)**

Produced by `R/45_gemm_main.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `year` | Year. |
| `cause_id` | GBD cause id (missing for TOTAL). |
| `cause` | Cause or TOTAL. |
| `avoided` | Avoided deaths. |
| `engine` | GBD_anchored, GBD_curve_tmrel or GEMM_curve. |
| `ages` | all_6causes or 25+_5causes. |

### `output/burden_national_gbdexpo/table_point_by_cause.csv`

**China: point estimates of avoided deaths by scenario, year and cause (Figure 1A and F)**

Produced by `R/28_burden_national_test.R`. Units: deaths (count).
Scenario definitions are in R/27_build_cells.R: hold_2013 (main), hold_2012, hold_mean_2011_2013, trend_1998, trend_2003.

| Field | Definition |
|---|---|
| `scenario` | Counterfactual scenario. |
| `year` | Year. |
| `cause_id` | GBD cause id (missing for TOTAL). |
| `cause` | Cause or TOTAL. |
| `avoided` | Avoided deaths. |
| `attr_obs` | Ambient-attributable deaths. |
| `deaths` | Deaths. |
| `paf_obs` | attr_obs / deaths. |
| `beyond` | Deaths in cells where exposure exceeds the curve grid. |

### `output/burden_national_gbdexpo/table_ui_hold_2013.csv`

**China: uncertainty intervals by cause under hold-2013 in three years**

Produced by `R/28_burden_national_test.R`. Units: deaths (count).

| Field | Definition |
|---|---|
| `year` | Year (2017, 2020, 2023). |
| `cause` | Cause or TOTAL. |
| `value` | Point estimate (count of deaths unless the table says otherwise). |
| `lower` | Lower bound of the 95% uncertainty interval (2,000 joint draws). |
| `upper` | Upper bound of the 95% uncertainty interval (2,000 joint draws). |

### `output/dementia_curve_mode/table_dementia_curve_mode.csv`

**Dementia: curve-mode sensitivity (Appendix 7)**

Produced by `R/44_dementia_curve.R`. Units: deaths (count).
No published attribution exists for dementia; PAF = 1 - 1/RR with the public curve. The interval reflects curve uncertainty only.

| Field | Definition |
|---|---|
| `year` | Year. |
| `deaths` | Dementia deaths (ages 40+). |
| `avoided` | Avoided deaths. |
| `avoided_lo` | Lower bound (curve lower / upper). |
| `avoided_hi` | Upper bound. |

### `output/saturation_finding/curve_values.csv`

**RR at selected concentrations for the diabetes mellitus (T2DM in the files) and dementia curves (Figure S5, Appendix 7)**

Produced by `R/31_saturation.R`. Units: RR relative to TMREL.

| Field | Definition |
|---|---|
| `cause` | T2DM (diabetes mellitus) or Dementia. |
| `x` | PM2.5 (µg/m³). |
| `rr` | Relative risk. |

## Summary series shipped in `aggregates/`

### `aggregates/expo_national_satpw.csv`

**China: satellite PM2.5 (ACAG V6.GL.03), national population-weighted, 1998-2024**

Source: ACAG regional summary file; R/55_sat_national_pw.R.

| Field | Definition |
|---|---|
| `year` | Year. |
| `pm` | Mean (µg/m³). |

### `aggregates/wb_clean_cooking_access.csv`

**Access to clean fuels and technologies for cooking, China and India 2010-2024**

Source: World Bank indicator EG.CFT.ACCS.ZS; py/fetch_worldbank.py (CC BY 4.0).

| Field | Definition |
|---|---|
| `iso3` | ISO3 country code. |
| `year` | Year. |
| `access_pct` | Percent of the population. |
| `source_file` | Cached API response the value came from. |

### `aggregates/wb_population_2023.csv`

**Population, total, 2023, all economies**

Source: World Bank indicator SP.POP.TOTL; py/fetch_worldbank.py (CC BY 4.0); used by R/89.

| Field | Definition |
|---|---|
| `iso3` | ISO3 country code. |
| `economy` | Economy name (World Bank). |
| `region_id` | World Bank region code; aggregates carry no code and are not listed. |
| `population` | Population in 2023. |
