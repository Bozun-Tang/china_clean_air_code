# 64_supp_analyses.R —— 4.x 补强五件（全部不换主分析，只加稳健性）：
#   S1 (4.4) 排名 MC：年内(2013 vs 2023)相关抽样 r∈{0,0.5,0.9}——相关使降幅方差缩小（配对效应）
#        ＋P(中国降幅>新加坡) 直接对比；跨国独立保留（对排名保守）
#   S2 (4.6) A 格不确定度 Shapley 方差分解（曲线/暴露/死亡 2^3 组合）＋2013 校准因子
#   S3 (4.1) 年龄别锚定：RR 比值用 GBD 2019 年龄特异 IHD/卒中曲线（唯一公开年龄别发布）＋其余 2019 全年龄曲线
#   S4 (4.7) 趋势反事实数字：trend_1998 / trend_2003 主引擎跑出
#   S5 (4.5) 肺癌 lag 扫描 0/5/10/15/20（点估计）
# 用法: Rscript R/64_supp_analyses.R <pm_summary_csv> <level3_csv> [S=2000] [B=10000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
S <- if (length(a) >= 3) as.integer(a[3]) else 2000L
B <- if (length(a) >= 4) as.integer(a[4]) else 10000L
od <- "output/supp_analyses"; dir.create(od, recursive = TRUE, showWarnings = FALSE)
curves23 <- fread("data_processed/gbd2023/cells_lag10_curves.csv")
C23 <- build_curve(curves23, step = 0.5, xmax = 300)
CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")

# ---- S1 排名：年内相关 ----
pm <- fread(a[1]); h <- fread(a[2])
d <- pm[location_id %in% h$location_id & year_id %in% c(2013, 2023)]
w <- dcast(d, location_id ~ year_id, value.var = c("mean", "lower", "upper"))
setnames(w, c("location_id", "m13", "m23", "l13", "l23", "u13", "u23"))
w <- h[w, on = "location_id"]
w[, `:=`(s13 = (u13 - l13) / 3.92, s23 = (u23 - l23) / 3.92)]
mc_r <- function(r) {
  w2 <- copy(w)[, sd_d := sqrt(s13^2 + s23^2 - 2 * r * s13 * s23)]
  cn <- w2[location_id == 6]; oth <- w2[location_id != 6]
  set.seed(20261204)
  dcn <- rnorm(B, cn$m13 - cn$m23, cn$sd_d)                    # 正号=降幅
  D_ot <- t(sapply(seq_len(nrow(oth)), function(i) rnorm(B, oth$m13[i] - oth$m23[i], oth$sd_d[i])))
  below <- colSums(D_ot < rep(dcn, each = nrow(D_ot)))          # 降幅比中国小的国家数；rank = nrow-below+1
  sg <- w2[location_id == 69]
  psg <- pnorm((cn$m13 - cn$m23 - (sg$m13 - sg$m23)) / sqrt(cn$sd_d^2 + sg$sd_d^2))
  c(P1 = mean(below == nrow(D_ot)), Ptop3 = mean(below >= nrow(D_ot) - 2), Pcn_gt_sg = psg,
    sd_cn = cn$sd_d, sd_sg = sg$sd_d)
}
S1 <- rbindlist(lapply(c(0, 0.5, 0.9), function(r) { z <- as.data.table(as.list(mc_r(r))); z[, rho := r][] }))
setcolorder(S1, "rho")
cat("== S1 排名 MC：年内相关 r（B=10000）==\n"); print(S1[, lapply(.SD, round, 4)])
fwrite(S1, file.path(od, "rank_mc_yearcorr.csv"))

# ---- S2 A 格 Shapley 方差分解 ＋ 2013 校准 ----
cA <- fread("data_processed/gbd2023/cells_lag10.csv")[scenario == "hold_2013"]
kA <- unique(cA[, .(grp, year)])[order(grp)]
totvar <- function(rr = TRUE, ex = TRUE, dd = TRUE) {
  dr <- sim_avoided(cA, C23, "anchored", S = S, use_rr_ui = rr, draw_exposure = ex, draw_deaths = dd)
  g23 <- kA[year == 2023L]$grp; gc <- kA[year %in% 2014:2023]$grp
  c(y23 = var(colSums(dr[g23, ])), cum = var(colSums(dr[gc, ])))
}
combos <- CJ(rr = c(TRUE, FALSE), ex = c(TRUE, FALSE), dd = c(TRUE, FALSE))
V <- rbindlist(lapply(seq_len(nrow(combos)), function(i) {
  v <- totvar(combos$rr[i], combos$ex[i], combos$dd[i])
  data.table(rr = combos$rr[i], ex = combos$ex[i], dd = combos$dd[i], y23 = v["y23"], cum = v["cum"])
}))
shap <- function(fac, met) {                                     # 三因子 Shapley：对 6 种次序平均边际贡献
  perms <- list(c("rr","ex","dd"), c("rr","dd","ex"), c("ex","rr","dd"),
                c("ex","dd","rr"), c("dd","rr","ex"), c("dd","ex","rr"))
  val <- function(on) V[rr == ("rr" %in% on) & ex == ("ex" %in% on) & dd == ("dd" %in% on)][[met]]
  tot <- 0
  for (p in perms) for (j in 1:3) if (p[j] == fac)
    tot <- tot + (val(p[1:j]) - val(if (j == 1) character(0) else p[1:(j - 1)])) / length(perms)   # j = 1 时前缀须为空集（p[1:0] 会取到 p[1]）
  tot
}
S2s <- rbindlist(lapply(c("rr", "ex", "dd"), function(f)
  data.table(component = c("RR curves", "Exposure UI", "Deaths UI")[match(f, c("rr", "ex", "dd"))],
             y23_share = shap(f, "y23") / V[rr == TRUE & ex == TRUE & dd == TRUE]$y23,
             cum_share = shap(f, "cum") / V[rr == TRUE & ex == TRUE & dd == TRUE]$cum)))
cat("\n== S2 A 格不确定度 Shapley 份额（2023 年/累计）==\n")
print(S2s[, .(component, y23_share = round(y23_share, 3), cum_share = round(cum_share, 3))])
vfull <- V[rr == TRUE & ex == TRUE & dd == TRUE]
cat(sprintf("恒等式检查：ΣShapley/Var(full) = %.3f / %.3f（应=1/1）\n",
    sum(S2s$y23_share), sum(S2s$cum_share)))
# 2026-12-06：此前的循环实现把 j = 1 的前缀写成 p[1:0]（R 里等于 p[1]），因子排在首位时边际贡献被算成 0，三项合计只有 0·67；
# 现在按空集处理，并断言 Shapley 的可加性（三项之和恰为总方差）
stopifnot(abs(sum(S2s$y23_share) - 1) < 1e-8, abs(sum(S2s$cum_share) - 1) < 1e-8)
fwrite(V, file.path(od, "variance_components.csv"))     # 份额所依据的方差表，与份额同一次运行写出
print(V[, .(rr, ex, dd, y23 = round(y23 / 1e6, 2), cum = round(cum / 1e12, 3))])
fwrite(S2s, file.path(od, "variance_shapley.csv"))
# 2013 校准：公开曲线纯 PAF(51.7) vs GBD 发布 PAF
c13 <- cA[year == 2013L]
ap13 <- avoided_point(copy(c13)[, `:=`(x_obs = x_cf, x_cf = x_cf)], C23, "curve")
c13[, paf_curve := ap13$paf_cf]
cal <- c13[, .(paf_pub = sum(attr) / sum(deaths), paf_curve = sum(deaths * paf_curve) / sum(deaths)), by = cause_id]
cal[, ratio := paf_pub / paf_curve][, cause := CAUSE_NAMES[as.character(cause_id)]]
cat("\n== 2013 校准（死亡加权 PAF：GBD 发布 vs 公开曲线@51.7）==\n")
print(cal[, .(cause, paf_pub = round(paf_pub, 3), paf_curve = round(paf_curve, 3), ratio = round(ratio, 2))])
fwrite(cal, file.path(od, "calibration_2013.csv"))

# ---- S3 年龄别锚定（2019 曲线族）----
fl <- list.files("data_raw/gbd2019_pm_risk", pattern = "^IHME_GBD_2019_PM_RISK_SUMM_.*[.]CSV$", full.names = TRUE)
rd19 <- function(f) {
  base <- tolower(sub("^.*SUMM_", "", basename(f))); base <- sub("_y2021.*$", "", base)
  parts <- strsplit(base, "_")[[1]]; age <- suppressWarnings(as.integer(parts[length(parts)]))
  cause2019 <- if (is.na(age)) base else paste(parts[-length(parts)], collapse = "_")
  CMAP <- c(cvd_ihd = 493L, cvd_stroke = 494L, resp_copd = 509L, neo_lung = 426L, lri = 322L, t2_dm = 587L)
  if (!(cause2019 %in% names(CMAP))) return(NULL)
  z <- fread(f)
  data.table(cause_id = CMAP[cause2019], agebin = if (is.na(age)) -1L else age,
             x = z$exposure_spline, rr = z$mean, rr_lo = z$lower, rr_hi = z$upper)
}
r19 <- rbindlist(lapply(fl, rd19))
cS3 <- copy(cA)
a0 <- as.integer(sub("^([0-9]+).*$", "\\1", cS3$age))
cS3[, agebin19 := fifelse(cause_id %in% c(493L, 494L), pmin(95L, pmax(25L, a0 - (a0 %% 5))), -1L)]
uni <- unique(cS3[, .(cause_id, age_id, sex_id, agebin19)])
setnames(uni, "agebin19", "agebin")
cur19 <- r19[uni, on = .(cause_id, agebin), allow.cartesian = TRUE][
  , .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)]
cat(sprintf("\nS3 曲线表：%d 行（%d 组合）\n", nrow(cur19), uniqueN(cur19[, .(cause_id, age_id, sex_id)])))
C19 <- build_curve(cur19, step = 0.5, xmax = 300)
cS3[, avoided := avoided_point(cS3, C19, "anchored")$avoided]
dr19 <- sim_avoided(cS3, C19, "anchored", S = S)
k19 <- unique(cS3[, .(grp, year)])[order(grp)]
t19 <- cS3[, .(pt = sum(avoided)), by = year]
S3 <- rbindlist(lapply(c(2017L, 2019L, 2020L, 2023L), function(yy) {
  g <- k19[year == yy]$grp; s <- summarise_draws(t19[year == yy]$pt, matrix(colSums(dr19[g, ]), 1))
  data.table(year = yy, value = s$value, lower = s$lower, upper = s$upper)
}))
g <- k19[year %in% 2014:2023]$grp
s <- summarise_draws(t19[year %in% 2014:2023, sum(pt)], matrix(colSums(dr19[g, ]), 1))
S3 <- rbind(S3, data.table(year = NA_integer_, value = s$value, lower = s$lower, upper = s$upper))
cat("== S3 年龄别锚定（2019 曲线；例/年）==\n")
print(S3[, .(year, value = round(value), lo = round(lower), hi = round(upper))])
lc19 <- cS3[cause_id == 426L & year == 2023L, sum(avoided)]
cat(sprintf("肺癌 2023：%.0f（主分析见 output/engine_matrix/engine_matrix.csv）\n", lc19))
fwrite(S3, file.path(od, "engine_age_anchored19.csv"))

# ---- S4 趋势反事实 ----
S4 <- rbindlist(lapply(c("trend_1998", "trend_2003"), function(sc) {
  z <- cA0 <- fread("data_processed/gbd2023/cells_lag10.csv")[scenario == sc]
  z[, avoided := avoided_point(z, C23, "anchored")$avoided]
  dr <- sim_avoided(z, C23, "anchored", S = S)
  kz <- unique(z[, .(grp, year)])[order(grp)]
  tz <- z[, .(pt = sum(avoided)), by = year]
  rbind(
    data.table(scenario = sc, metric = "y2023",
               value = tz[year == 2023L]$pt, lower = quantile(colSums(dr[kz[year == 2023L]$grp, ]), .025), upper = quantile(colSums(dr[kz[year == 2023L]$grp, ]), .975)),
    data.table(scenario = sc, metric = "cum2014_23",
               value = tz[year %in% 2014:2023, sum(pt)], lower = quantile(colSums(dr[kz[year %in% 2014:2023]$grp, ]), .025), upper = quantile(colSums(dr[kz[year %in% 2014:2023]$grp, ]), .975)))
}))
cat("\n== S4 趋势反事实（例）==\n"); print(S4[, .(scenario, metric, value = round(value), lo = round(lower), hi = round(upper))])
fwrite(S4, file.path(od, "engine_trend.csv"))

# ---- S5 肺癌 lag 扫描（点估计）----
# 2026-12-05 更正：L = 5 一档此前误读 cells_lag10.csv（改写 10 年滞后版时把主规格文件名全局替换所致），使表中"5 年"一行重复了 10 年值；
#   5 年窗口的格子表是 cells_lag5.csv（27 号脚本 lag = 5）。lag 列改为窗口长度 L 本身（此前写 L − 1，与稿件的"5/10/15/20 年"叫法不一致）。
S5 <- rbindlist(lapply(c(1L, 5L, 10L, 15L, 20L), function(L) {
  z <- fread(if (L == 5L) "data_processed/gbd2023/cells_lag5.csv" else sprintf("data_processed/gbd2023/cells_lag%d.csv", L))[scenario == "hold_2013"]
  z[, avoided := avoided_point(z, C23, "anchored")$avoided]
  data.table(lag = L,
             lc_2023 = z[cause_id == 426L & year == 2023L, sum(avoided)],
             total_2023 = z[year == 2023L, sum(avoided)],
             cum = z[year %in% 2014:2023, sum(avoided)])
}))
cat("\n== S5 肺癌 lag 扫描（点估计）==\n"); print(S5[, .(lag, lc_2023 = round(lc_2023), total_2023 = round(total_2023), cum = round(cum))])
fwrite(S5, file.path(od, "lag_sweep.csv"))
