# 27_build_cells.R —— 构建全国级负担差分析格子表（Q1 死亡 × Q5 锚 × Q7 人口 × 暴露序列 × RR 曲线）
# 设计要点：
#   病因 6 个：IHD(493) 卒中(494) COPD(509) 肺癌(426) LRI(322) T2DM(587)；HHD 不归因、痴呆不在 Q1/Q5、491 是聚合不入
#   格子 = Q1 中"Q5 有锚"的 (year, sex, age, cause)：年龄用互斥分区 {6..21, 34}(2-4 岁 Q5 有锚)；婴儿组(2/3/388/389/238)无锚不入主分析（敏感性另测）
#   paf_obs = Q5 归因死亡 / Q1 死亡（引擎锚定模式）
#   肺癌暴露用滞后 L 年均值（其他病因当年值）；情景序列同样滞后
#   情景内部生成：hold_2012 / hold_2013 / hold_mean_2011_2013 / trend_1998 / trend_2003（OLS 外推）
# 用法: Rscript R/27_build_cells.R <q1_csv> <q5_csv> <q7_csv> <expo_csv(year,pm[,pm_lo,pm_hi])> <rr_curves_csv> <out_cells_csv> [lag=5]

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 6) stop("usage: Rscript R/27_build_cells.R <q1> <q5> <q7> <expo> <rr> <out> [lag]")
lag_L <- if (length(a) >= 7) as.integer(a[7]) else 5L
CAUSES <- c(IHD = 493L, Stroke = 494L, COPD = 509L, `Lung cancer` = 426L, LRI = 322L, T2DM = 587L)
AGE_PART <- c(6:21, 34L)                        # 有 Q5 锚的互斥年龄分区（tool id）

q1 <- fread(a[1]); q5 <- fread(a[2]); q7 <- fread(a[3])
ex <- fread(a[4]); rr <- fread(a[5])
stopifnot(all(c("year", "pm") %in% names(ex)))

# ---- 死亡与锚 ----
d <- q1[metric == "Number" & sex %in% c("Male", "Female") & cause_id %in% CAUSES & age_id %in% AGE_PART,
        .(year, sex_id, age_id, age, cause_id, deaths = value, deaths_lo = lower, deaths_hi = upper)]
an <- q5[metric == "Number" & sex %in% c("Male", "Female") & cause_id %in% CAUSES & age_id %in% AGE_PART,
         .(year, sex_id, age_id, cause_id, attr = value)]
cells <- an[d, on = .(year, sex_id, age_id, cause_id), nomatch = NULL]   # 以锚为准：无锚的格子不入
cells[, paf_obs := attr / deaths]
stopifnot(cells[, all(is.finite(paf_obs))], cells[, all(paf_obs >= 0 & paf_obs < 1)])

# ---- 人口（分解用；Q7 与 Q1 同为 tool 年龄 id 体系）----
pop <- q7[metric == "Number" & sex %in% c("Male", "Female") & age_id %in% AGE_PART, .(year, sex_id, age_id, pop = value)]
cells <- pop[cells, on = .(year, sex_id, age_id)]                        # 左连接：允许人口缺（分解时另行检查）

# ---- 暴露与情景 ----
setorder(ex, year)
yrs_avail <- ex[, range(year)]
lag_series <- function(v, L) as.numeric(stats::filter(v, rep(1 / L, L), sides = 1))
mk_lagged <- function(dt) {                                                   # 返回带滞后列的表（肺癌用）
  lagged <- dt[, .(year, pm_lag = lag_series(pm, lag_L), pm0_lag = lag_series(pm0, lag_L),
                   pm_lag_lo = if ("pm_lo" %in% names(dt)) lag_series(pm_lo, lag_L) else NA_real_,
                   pm_lag_hi = if ("pm_hi" %in% names(dt)) lag_series(pm_hi, lag_L) else NA_real_)]
  lagged
}
mk_plain <- function(dt) dt[, .(year, pm_lag = pm, pm0_lag = pm0,
                                 pm_lag_lo = if ("pm_lo" %in% names(dt)) pm_lo else NA_real_,
                                 pm_lag_hi = if ("pm_hi" %in% names(dt)) pm_hi else NA_real_)]
expo_join <- function(cells, e0, lagged) {
  e <- if (lagged) mk_lagged(e0) else mk_plain(e0)
  e <- e[!is.na(pm_lag)]
  cells[e, on = .(year), nomatch = NULL]
}

scen_defs <- list(
  hold_2012 = function(e) e[, pm0 := e[year == 2012]$pm],
  hold_2013 = function(e) e[, pm0 := e[year == 2013]$pm],
  hold_mean_2011_2013 = function(e) e[, pm0 := e[year %in% 2011:2013, mean(pm)]]
)
for (ystart in c(1998, 2003)) scen_defs[[sprintf("trend_%d", ystart)]] <- local({
  ys <- ystart; function(e) {
    fit <- lm(pm ~ year, data = e[year >= ys & year <= 2012])
    e[, pm0 := predict(fit, newdata = .SD)]
  }
})
out <- list()
for (sc in names(scen_defs)) {
  e0 <- copy(ex); scen_defs[[sc]](e0)
  lagged <- mk_lagged(e0)
  for (ca in names(CAUSES)) {
    z <- expo_join(cells[cause_id == CAUSES[ca]], e0, ca == "Lung cancer")
    z[, `:=`(scenario = sc, cause = ca, x_obs = pm_lag, x_cf = pm0_lag,
             x_obs_lo = pm_lag_lo, x_obs_hi = pm_lag_hi)]
    out[[length(out) + 1L]] <- z
  }
}
allc <- rbindlist(out, use.names = TRUE)
allc[, `:=`(grp = .GRP, cl = .GRP), by = .(scenario, year, cause_id)]     # grp: 分组到情景×年×病因；cl: 曲线随机数按病因×情景分组在引擎里处理
allc[, cl := .GRP, by = .(scenario, cause_id)]
setorder(allc, scenario, year, cause_id, sex_id, age_id)

# ---- 曲线复制到 (age, sex) 组合（公开曲线无年龄性别维度；锚定模式对整体缩放不变）----
curve_long <- rr[, .(cause_id, age_id = NA_integer_, sex_id = NA_integer_, x, rr, rr_lo, rr_hi)]
ages <- unique(allc$age_id); sexes <- unique(allc$sex_id)
curve_rep <- rbindlist(lapply(ages, function(ag) rbindlist(lapply(sexes, function(sx)
  curve_long[, .(cause_id, age_id = ag, sex_id = sx, x, rr, rr_lo, rr_hi)]))))
fwrite(allc, a[6])
fwrite(curve_rep, sub("[.]csv$", "_curves.csv", a[6]))
cat(sprintf("wrote %s | %d rows | scenarios: %s | years %d-%d | cells/scenario-year-cause: %d | lag_L(肺癌) = %d\n",
    a[6], nrow(allc), paste(names(scen_defs), collapse = ", "), min(allc$year), max(allc$year),
    uniqueN(allc[, .(sex_id, age_id, cause_id)]), lag_L))
cat(sprintf("覆盖检查：真被排除的婴儿分区 {2,3,388,389,238} 的死亡数（2013 年，M+F）= %s；其中 LRI = %s\n",
    format(q1[metric == "Number" & sex != "Both" & cause_id %in% CAUSES & year == 2013 & age_id %in% c(2L, 3L, 388L, 389L, 238L), sum(value)], big.mark = ","),
    format(q1[metric == "Number" & sex != "Both" & cause_id == 322L & year == 2013 & age_id %in% c(2L, 3L, 388L, 389L, 238L), sum(value)], big.mark = ",")))
