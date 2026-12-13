# 56_matrix_extras.R —— 补四/二2 配套计算：
#   (1) Table 1 全年份分病因（draw-level，2014-2023）
#   (2) 五格引擎 YLL 矩阵：2026-12-11 起只在 _56b_lag10.R（发布包 56b_yll_matrix_fix.R）里计算，那个脚本紧接在本脚本后面运行。
#       这里原有的一段把按“年 → 组”排序的缩放向量沿按组号排列的抽样矩阵回收，五个引擎都错位（三个还报回收警告），
#       写出的 yll_matrix.csv 随即被 56b 覆盖，所以没有任何输出受影响；删去是为了不在发布包里留一段算错的代码。
#   (3) Appendix A 粗率重建（A 年度中位数 / GBD 全年龄人口 ×1e5）
#   (4) PAF 偏倚敏感性：水平±10%、线性漂移±5%、暴露相关偏倚 ±10%（因式分解标度法）
# 用法: Rscript R/56_matrix_extras.R
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
od <- "output/engine_matrix"

cg <- fread("data_processed/gbd2023/cells_lag10.csv")
curves <- fread("data_processed/gbd2023/cells_lag10_curves.csv")
C_gbd <- build_curve(curves, step = 0.5, xmax = 300)
zA <- cg[scenario == "hold_2013"]                                   # 引擎 A：GBD 暴露 × 锚定引擎（粗率与 PAF 偏倚两段也用它）

# ---------- (1) Table 1 全年份分病因（引擎 A） ----------
zA[, avoided := avoided_point(zA, C_gbd, "anchored")$avoided]
outc <- list()
for (cc in sort(unique(zA$cause_id))) {
  z <- zA[cause_id == cc]
  dr <- sim_avoided(z, C_gbd, "anchored", S = 2000L)
  pt <- z[, .(pt = sum(avoided)), by = year]
  for (yy in pt$year) {
    s <- summarise_draws(pt[year == yy]$pt, matrix(dr[unique(z[, .(grp, year)])[year == yy]$grp, ], 1))
    outc[[length(outc) + 1L]] <- data.table(cause = unique(z$cause), year = yy,
      value = s$value, lower = s$lower, upper = s$upper)
  }
  cat("cause", cc, "done\n")
}
byc <- rbindlist(outc); setorder(byc, year, cause)
# 合计行的 95% 区间取引擎 A 的联合抽样（R/49 写出的 engine_matrix.csv）：各病因的上下界直接相加不是合计的区间，
# 各病因的死亡数抽样误差在合计里部分抵消；点估计为各病因之和，与 engine_matrix 的逐年值逐一对拍
totr <- fread(file.path(od, "engine_matrix.csv"))[engine == "A" & metric == "annual" & year %in% byc$year,
      .(cause = "Total", year, value_em = value, lower, upper)]
totr <- byc[, .(value = sum(value)), by = year][totr, on = "year"]
stopifnot(nrow(totr) == uniqueN(byc$year), max(abs(totr$value - totr$value_em)) < 0.01)
totr[, value_em := NULL]
fwrite(rbind(byc, totr), file.path(od, "by_cause_full_years.csv"))
cat("== 全年份分病因（千）==\n"); print(dcast(rbind(byc, totr)[year >= 2014], year ~ cause,
      value.var = "value", fun.aggregate = function(v) round(v / 1e3, 1)))

# ---------- (3) Appendix A 粗率 ----------
q7 <- fread("data_processed/gbd2023/q7_population.csv")
pop <- q7[age_id == 22 & sex == "Both", .(year, pop = value)]
fwrite(pop, file.path(od, "population_total.csv"))   # 粗率的分母，单独存表
em <- fread(file.path(od, "engine_matrix.csv"))[engine == "A" & metric == "annual" & year >= 2014]
cr <- pop[em, on = "year"][, .(year, rate = value / pop * 1e5,
                               rate_lo = lower / pop * 1e5, rate_hi = upper / pop * 1e5)]
fwrite(cr, file.path(od, "crude_rates.csv"))
cat("== 粗率（每 10 万人）==\n"); print(cr[, lapply(.SD, function(v) round(v, 1))])

# ---------- (4) PAF 偏倚敏感性（因式分解标度） ----------
z <- cg[scenario == "hold_2013"]
z[, avoided := avoided_point(z, C_gbd, "anchored")$avoided]
base_t  <- z[year == 2023, sum(avoided)]
base_c  <- z[year >= 2014, sum(avoided)]
scen <- function(fun, nm) {
  z[, p2 := fun(paf_obs, year, x_obs, x_cf)]
  z[, av2 := avoided * (1 - p2) / (1 - paf_obs)]
  data.table(scenario = nm,
    y2023 = z[year == 2023, sum(av2)], pct23 = z[year == 2023, sum(av2)] / base_t - 1,
    cum   = z[year >= 2014, sum(av2)],  pctcum = z[year >= 2014, sum(av2)] / base_c - 1)
}
dmax <- z[, max((x_cf - x_obs) / x_cf)]
pb <- rbindlist(list(
  scen(function(p, yr, xo, xc) p * 1.10, "level +10%"),
  scen(function(p, yr, xo, xc) p * 0.90, "level −10%"),
  scen(function(p, yr, xo, xc) p * (1 + 0.05 * (yr - 2013) / 10), "drift +5% (2013→2023)"),
  scen(function(p, yr, xo, xc) p * (1 - 0.05 * (yr - 2013) / 10), "drift −5%"),
  scen(function(p, yr, xo, xc) p * (1 + 0.10 * ((xc - xo) / xc) / dmax), "exposure-correlated +10%"),
  scen(function(p, yr, xo, xc) p * (1 - 0.10 * ((xc - xo) / xc) / dmax), "exposure-correlated −10%")))
pb[, `:=`(y2023 = round(y2023), pct23 = round(pct23, 4), cum = round(cum), pctcum = round(pctcum, 4))]
fwrite(pb, file.path(od, "paf_bias_sensitivity.csv"))
cat("== PAF 偏倚敏感性（base 2023 =", round(base_t), "cum =", round(base_c), "==\n"); print(pb[])
