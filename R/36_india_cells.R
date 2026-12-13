# 36_india_cells.R —— 印度全国级负担差格子表（与 27 号同构；location=163）
# 情景：hold_2011 / hold_2013（印度停在当年水平）；china_path（把中国的相对暴露路径应用到印度的 2013 基准：
#       x_cf(t) = 印度2013 × 中国GBD序列(t)/中国GBD序列(2013)——"如果印度经历中国式的下降"）
# 肺癌滞后 L=5（与中国同口径）
# 用法: Rscript R/36_india_cells.R <in1_csv> <in5_csv> <in7_csv> <expo_india_csv> <expo_china_csv> <rr_csv> <out_csv> [lag=5]

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 7) stop("usage: Rscript R/36_india_cells.R <in1> <in5> <in7> <expo_in> <expo_cn> <rr> <out> [lag]")
lag_L <- if (length(a) >= 8) as.integer(a[8]) else 5L
CAUSES <- c(IHD = 493L, Stroke = 494L, COPD = 509L, `Lung cancer` = 426L, LRI = 322L, T2DM = 587L)
AGE_PART <- c(6:21, 34L)

q1 <- fread(a[1]); q5 <- fread(a[2]); q7 <- fread(a[3])
ex_in <- fread(a[4]); setorder(ex_in, year)
ex_cn <- fread(a[5]); setorder(ex_cn, year)
rr <- fread(a[6])

d <- q1[metric == "Number" & sex %in% c("Male", "Female") & cause_id %in% CAUSES & age_id %in% AGE_PART,
        .(year, sex_id, age_id, age, cause_id, deaths = value, deaths_lo = lower, deaths_hi = upper)]
an <- q5[metric == "Number" & sex %in% c("Male", "Female") & cause_id %in% CAUSES & age_id %in% AGE_PART,
         .(year, sex_id, age_id, cause_id, attr = value)]
cells <- an[d, on = .(year, sex_id, age_id, cause_id), nomatch = NULL]
cells[, paf_obs := attr / deaths]
stopifnot(cells[, all(is.finite(paf_obs))], cells[, all(paf_obs >= 0 & paf_obs < 1)])
pop <- q7[metric == "Number" & sex %in% c("Male", "Female") & age_id %in% AGE_PART, .(year, sex_id, age_id, pop = value)]
cells <- pop[cells, on = .(year, sex_id, age_id)]

# 情景序列（1990 起的完整序列供滞后；印度 GBD 序列 1990-2023 全有）
lag_series <- function(v, L) as.numeric(stats::filter(v, rep(1 / L, L), sides = 1))
mk_lagged <- function(dt) dt[, .(year, pm_lag = lag_series(pm, lag_L),
                                 pm0_lag = lag_series(pm0, lag_L),
                                 pm_lag_lo = lag_series(pm_lo, lag_L), pm_lag_hi = lag_series(pm_hi, lag_L))]
mk_plain <- function(dt) dt[, .(year, pm_lag = pm, pm0_lag = pm0,
                                pm_lag_lo = pm_lo, pm_lag_hi = pm_hi)]

scen_defs <- list(
  hold_2011 = function(e) e[, pm0 := e[year == 2011]$pm],
  hold_2013 = function(e) e[, pm0 := e[year == 2013]$pm],
  china_path = function(e) {
    cn13 <- ex_cn[year == 2013]$pm
    e[, pm0 := ex_in[year == 2013]$pm * ex_cn[year == year]$pm / cn13]   # 中国相对路径 × 印度 2013 基准
  }
)
out <- list()
for (sc in names(scen_defs)) {
  e0 <- copy(ex_in); scen_defs[[sc]](e0)
  lagged <- mk_lagged(e0)
  for (ca in names(CAUSES)) {
    z <- copy(cells[cause_id == CAUSES[ca]])
    e <- if (ca == "Lung cancer") lagged[!is.na(pm_lag)] else mk_plain(e0)
    z <- z[e, on = .(year), nomatch = NULL]
    z[, `:=`(scenario = sc, cause = ca, x_obs = pm_lag, x_cf = pm0_lag,
             x_obs_lo = pm_lag_lo, x_obs_hi = pm_lag_hi)]
    out[[length(out) + 1L]] <- z
  }
}
allc <- rbindlist(out, use.names = TRUE)
allc[, grp := .GRP, by = .(scenario, year, cause_id)]
allc[, cl := .GRP, by = .(scenario, cause_id)]
setorder(allc, scenario, year, cause_id, sex_id, age_id)

curve_long <- rr[, .(cause_id, age_id = NA_integer_, sex_id = NA_integer_, x, rr, rr_lo, rr_hi)]
ages <- unique(allc$age_id); sexes <- unique(allc$sex_id)
curve_rep <- rbindlist(lapply(ages, function(ag) rbindlist(lapply(sexes, function(sx)
  curve_long[, .(cause_id, age_id = ag, sex_id = sx, x, rr, rr_lo, rr_hi)]))))
fwrite(allc, a[7])
fwrite(curve_rep, sub("[.]csv$", "_curves.csv", a[7]))
cat(sprintf("wrote %s | %d rows | scenarios: %s | years %d-%d | lag_L = %d\n",
    a[7], nrow(allc), paste(names(scen_defs), collapse = ", "), min(allc$year), max(allc$year), lag_L))
cat(sprintf("china_path 情景 2017/2020/2023 的印度反事实暴露：%.1f / %.1f / %.1f µg/m³（观测 %.1f / %.1f / %.1f）\n",
    ex_in[year == 2013]$pm * ex_cn[year == 2017]$pm / ex_cn[year == 2013]$pm,
    ex_in[year == 2013]$pm * ex_cn[year == 2020]$pm / ex_cn[year == 2013]$pm,
    ex_in[year == 2013]$pm * ex_cn[year == 2023]$pm / ex_cn[year == 2013]$pm,
    ex_in[year == 2017]$pm, ex_in[year == 2020]$pm, ex_in[year == 2023]$pm))
