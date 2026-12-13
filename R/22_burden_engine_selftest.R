# 22_burden_engine_selftest.R —— 负担差计算引擎（gbd_burden.R）的自测：用有封闭解的小例子逐项核对
# 合成数据只用于验证公式与程序，不是真实数据，不写出任何结果文件
# 用法: Rscript R/22_burden_engine_selftest.R
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
options(width = 200)
res <- list()
chk <- function(id, ok, detail = "") { res[[id]] <<- list(ok = isTRUE(ok), detail = detail); cat(sprintf("%-46s %s  %s\n", id, if (isTRUE(ok)) "ok" else "FAIL", detail)) }

# ---- 小例子：2 个地点 × 2010–2018 × 3 个年龄组 × 2 个性别 × 2 个病因；RR(x) = 1 + β·max(x − 5, 0) ----
beta <- data.table(cause_id = c(493L, 493L, 511L, 511L), age_id = c(7L, 13L, 7L, 13L), b = c(0.010, 0.020, 0.004, 0.006))
rr_exact <- function(cause, age, x) { b <- beta[.(cause, age), on = .(cause_id, age_id), b]; ifelse(is.na(b), 1, 1 + b * pmax(x - 5, 0)) }   # 没有曲线的年龄组 RR = 1
xs <- c(0, seq(5, 150, by = 1))
curve <- rbindlist(lapply(seq_len(nrow(beta)), function(i) rbindlist(lapply(1:3, function(s)
  data.table(cause_id = beta$cause_id[i], age_id = beta$age_id[i], sex_id = s, x = xs, rr = 1 + beta$b[i] * pmax(xs - 5, 0))))))
curve[, `:=`(rr_lo = 1 + 0.8 * (rr - 1), rr_hi = 1 + 1.2 * (rr - 1))]
C <- build_curve(curve)
yr <- 2010:2018
expo <- data.table(location_id = c(rep(1L, 9), rep(2L, 9)), year = rep(yr, 2),
                   x_obs = c(80, 82, 84, 90, 85, 75, 65, 55, 50, 50, 51, 52, 55, 54, 50, 45, 40, 38))
cells <- CJ(location_id = 1:2, year = yr, age_id = c(7L, 13L, 6L), sex_id = 2:3, cause_id = c(493L, 511L))
cells <- merge(cells, expo, by = c("location_id", "year"))
cells[, x_cf := x_obs[year == 2013][1], by = location_id]                                # 情景：保持 2013 年水平
set.seed(7)
cells[, deaths := round(1000 + 100 * age_id + 10 * sex_id + 500 * (cause_id == 511) + 20 * (year - 2010) + 300 * location_id)]
cells[, `:=`(deaths_lo = round(0.8 * deaths), deaths_hi = round(1.25 * deaths))]
cells[, `:=`(rr_obs = rr_exact(cause_id, age_id, x_obs), rr_cf = rr_exact(cause_id, age_id, x_cf), pop = 10000 + 100 * age_id + 50 * sex_id + 10 * (year - 2010) + 500 * location_id)]
cells[, paf_obs := paf(rr_obs)]
cells[, `:=`(attr = deaths * paf_obs, attr_lo = deaths_lo * paf_obs, attr_hi = deaths_hi * paf_obs)]
cells[, grp := .GRP, by = .(cause_id, location_id, year)]
cells[, cl := .GRP, by = .(cause_id, location_id)]
cells[order(cause_id, location_id, year, age_id, sex_id)]

# T1 纯曲线点估计 = 死亡数 × [1/RR(实际) − 1/RR(情景)]（无曲线的年龄组为 0）
ap <- avoided_point(cells, C, mode = "curve")
exp1 <- cells[age_id != 6L, deaths * (1 / rr_obs - 1 / rr_cf)]
chk("T1 curve mode equals closed form", max(abs(ap$avoided[cells$age_id != 6L] - exp1)) < 1e-8 && all(ap$avoided[cells$age_id == 6L] == 0),
    sprintf("max abs diff %.2e | cells beyond curve: %d", max(abs(ap$avoided[cells$age_id != 6L] - exp1)), ap$beyond))

# T2 锚定模式：当 PAF_obs 来自同一条曲线时，应与纯曲线模式完全一致
aa <- avoided_point(cells, C, mode = "anchored")
chk("T2 anchored == curve when PAF_obs from curve", max(abs(aa$avoided - ap$avoided)) < 1e-10, sprintf("max abs diff %.2e", max(abs(aa$avoided - ap$avoided))))

# T2b 锚定模式不依赖曲线在 TMREL 处的定义：把整条曲线同乘一个常数（改变参照），锚定结果应不变
C2 <- C; C2$mean <- C2$mean * 1.5; C2$lo <- C2$lo * 1.5; C2$hi <- C2$hi * 1.5
chk("T2b anchored invariant to RR reference", max(abs(avoided_point(cells, C2, "anchored")$avoided - aa$avoided)) < 1e-10, "")

# T3 情景 = 实际 → 避免死亡恰为 0
z <- copy(cells); z[, x_cf := x_obs]
chk("T3 zero avoided when cf = observed", max(abs(avoided_point(z, C, "anchored")$avoided)) < 1e-12, "")

# T4 对称分解：与 Shapley 公式（按联盟求和，另一种独立写法）逐项一致
p0 <- cells$pop; m0 <- cells$deaths / cells$pop; f0 <- cells$paf_obs
set.seed(11); p1 <- p0 * runif(nrow(cells), 0.9, 1.3); m1 <- m0 * runif(nrow(cells), 0.8, 1.1); f1 <- pmin(f0 * runif(nrow(cells), 0.6, 1.1), 0.9)
d <- decomp3(p0, m0, f0, p1, m1, f1)
v <- function(S) { P <- if (1 %in% S) p1 else p0; M <- if (2 %in% S) m1 else m0; F <- if (3 %in% S) f1 else f0; sum(P * M * F) }
fact <- factorial
shap <- sapply(1:3, function(i) { tot <- 0; for (r in 0:2) { others <- setdiff(1:3, i); if (r == 0) sub <- list(numeric(0)) else sub <- combn(others, r, simplify = FALSE)
  for (S in sub) { w <- fact(r) * fact(3 - r - 1) / fact(3); tot <- tot + w * (v(c(S, i)) - v(S)) } }; tot })
chk("T4 decomposition equals Shapley formula", max(abs(unlist(d[2:4]) - shap)) < 1e-12 && abs(sum(unlist(d[2:4])) - d$total) < 1e-12,
    sprintf("effects: population %.1f, rate %.1f, paf %.1f | total %.1f", d$population, d$rate, d$paf, d$total))
d_only_pop <- decomp3(p0, m0, f0, p1, m0, f0); d_swap <- decomp3(p1, m1, f1, p0, m0, f0)
chk("T4b only population changes / swapping periods negates", abs(d_only_pop$population - d_only_pop$total) < 1e-12 && abs(d_only_pop$rate) < 1e-12 && abs(d_only_pop$paf) < 1e-12 &&
      max(abs(unlist(d_swap[2:4]) + unlist(d[2:4]))) < 1e-12, "")

# T5 滞后均值
chk("T5 lag_mean", isTRUE(all.equal(lag_mean(1:5, 3), c(NA, NA, 2, 3, 4))) && isTRUE(all.equal(lag_mean(c(2, 4, 6), 1), c(2, 4, 6))), "")

# T6 对数正态近似：均值等于点估计，分位数与给定区间接近
fl <- fit_lognorm(c(100, 0, 50), c(70, 0, 40), c(140, 0, 45))                      # 第 3 个例子：点估计落在区间外，UI 不可用
fc <- fit_lognorm_check(fl, c(70, NA, 40), c(140, NA, 45))
chk("T6 lognormal fit", abs(mean(exp(rnorm(2e6, fl$mu[1], fl$sigma[1]))) - 100) < 0.5 && fc$lo_ratio[1] > 0.9 && fc$hi_ratio[1] < 1.1 && fl$sigma[2] == 0 && is.na(fl$sigma[3]) && is.na(fl$sigma[3]),
    sprintf("lo ratio %.3f | hi ratio %.3f | sigma of invalid-UI cell: %s", fc$lo_ratio[1], fc$hi_ratio[1], fl$sigma[3]))

# T7 抽样：只开死亡数的不确定度时，单格子的均值与区间应回到解析值
one <- cells[location_id == 1L & year == 2015L & age_id == 13L & sex_id == 2L & cause_id == 493L][, grp := 1L]
pt <- avoided_point(one, C, "anchored")$avoided
d1 <- sim_avoided(one, C, "anchored", S = 4000L, draw_exposure = FALSE, use_rr_ui = FALSE, draw_deaths = TRUE)
s1 <- summarise_draws(pt, d1)
frac <- 1 / one$rr_obs - 1 / one$rr_cf
chk("T7 deaths-only simulation reproduces analytics", abs(s1$sim_mean / pt - 1) < 0.01 && abs(s1$lower / (one$deaths_lo * frac) - 1) < 0.05 && abs(s1$upper / (one$deaths_hi * frac) - 1) < 0.05,
    sprintf("point %.1f | sim mean %.1f | UI [%.1f, %.1f] vs analytic [%.1f, %.1f]", pt, s1$sim_mean, s1$lower, s1$upper, one$deaths_lo * frac, one$deaths_hi * frac))

# T8 全部不确定度打开：均值接近点估计，区间更宽，点估计落在区间内，且同一种子可复现
gA <- copy(cells); gA[, grp := .GRP, by = .(cause_id)]                                   # 每个病因一组（1 = 缺血性心脏病，2 = 肺癌）
pt_all <- gA[, .(s = sum(avoided_point(.SD, C, "anchored")$avoided)), by = grp][order(grp)]$s
dA <- sim_avoided(gA, C, "anchored", S = 2000L, seed = 5L); dB <- sim_avoided(gA, C, "anchored", S = 2000L, seed = 5L)
sA <- summarise_draws(pt_all, dA)
chk("T8 full simulation: reproducible, mean near point, point inside UI", identical(dA, dB) && all(abs(sA$sim_mean / sA$value - 1) < 0.03) && all(sA$lower < sA$value & sA$value < sA$upper) && all(sA$upper - sA$lower > 0.05 * sA$value),
    paste(sprintf("%s: point %.0f, UI [%.0f, %.0f]", c("IHD", "lung"), sA$value, sA$lower, sA$upper), collapse = " | "))

# T9 同一次抽样内加总：同样的格子、同样的种子，按病因分两组抽，再逐次相加，应与合并为一组抽完全相同
g1 <- copy(cells); g1[, grp := 1L]; g2 <- copy(cells); g2[, grp := .GRP, by = .(cause_id)]
d1g <- sim_avoided(g1, C, "anchored", S = 200L, seed = 3L); d2 <- sim_avoided(g2, C, "anchored", S = 200L, seed = 3L)
chk("T9 within-draw aggregation is exact", max(abs(colSums(d2) - d1g[1, ])) < 1e-8, sprintf("max abs diff %.2e", max(abs(colSums(d2) - d1g[1, ]))))

# T10 单调性（曲线范围内严格递增；超出曲线表范围后因平推而不再变化）与超出曲线范围的计数
xm <- seq(10, 400, length.out = 40); av <- sapply(xm, function(v) { q <- copy(one); q[, x_cf := v]; sum(avoided_point(q, C, "anchored")$avoided) })
b <- avoided_point({ q <- copy(one); q[, x_cf := 400]; q }, C, "anchored")$beyond
chk("T10 monotone in counterfactual exposure; beyond count", all(diff(av[xm <= 150]) > 0) && all(diff(av) >= -1e-9) && b == nrow(one), sprintf("beyond = %d of %d cells", b, nrow(one)))

# T11 YLL / 死亡数 → 标准预期寿命；summarise_draws 的列
le <- le_from_gbd(c(1000, 2500), c(100, 100))
chk("T11 le_from_gbd / summarise_draws columns", isTRUE(all.equal(le, c(10, 25))) && all(c("value", "sim_mean", "sim_median", "lower", "upper") %in% names(s1)), "")

ok <- all(vapply(res, function(r) r$ok, logical(1)))
cat(sprintf("\nENGINE SELFTEST %s (%d checks, %d failed)\n", if (ok) "OK" else "FAILED", length(res), sum(!vapply(res, function(r) r$ok, logical(1)))))
if (!ok) quit(status = 1)
