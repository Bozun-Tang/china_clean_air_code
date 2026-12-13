# 83_sens_v017.R —— 2026-12-05 审稿意见回应用的敏感性分析（只写 output/supp_analyses/sens_v017.csv，不覆盖任何既有输出）
#   先逐项复现 R/49 引擎 A（GBD 暴露 × 锚定，全年龄六病因，肺癌 10 年滞后）的已发表数字，对不上就停；然后：
#   (1) 2013 锚点上调：C0 = 51.75 + δ，δ ∈ {1, 2, 3, 4.3}（约 52.7 / 53.7 / 54.7 / 56.0 µg/m³），其余输入不变；
#       另按两条站点反推规则定 δ（见 1b），得到与规则一一对应的锚点 53.6 / 55.5
#   (2) 2023 年家庭份额跳升的反事实：2023 年 PAF_obs × s'/s_2023；s' 取 2013–2022 线性趋势外推值，另报 s' = 2022 年值
#   (3) 固定死亡基数：各年格子死亡数（含上下界）取 2019 年同格子的值
#   每次都同时给点估计与 2,000 次联合抽样的 95% UI（与主估计同一种子，抽样误差可比）。
# 用法（项目根目录）: Rscript R/83_sens_v017.R [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
S <- if (length(commandArgs(trailingOnly = TRUE)) >= 1) as.integer(commandArgs(trailingOnly = TRUE)[1]) else 2000L
od <- "output/supp_analyses"; dir.create(od, showWarnings = FALSE)

cg <- fread("data_processed/gbd2023/cells_lag10.csv")                 # 主引擎矩阵（R/_56_lag10.R）所用的格子表；cells_lag5.csv 是肺癌滞后处理更正前的版本
curves <- fread("data_processed/gbd2023/cells_lag10_curves.csv")
C <- build_curve(curves, step = 0.5, xmax = 300)
z0 <- cg[scenario == "hold_2013"]
yrs <- sort(unique(z0$year)); z0[, grp := match(year, yrs)]
C0 <- unique(z0[year == 2013, x_cf])
stopifnot(nrow(z0) == 2002L, length(yrs) == 13L, yrs[1] == 2011L, yrs[13] == 2023L, length(C0) == 1L, abs(C0 - 51.75) < 0.05)

KEY <- c(2017L, 2019L, 2020L, 2023L)
run <- function(zz, analysis, detail) {
  ap <- avoided_point(zz, C, "anchored")
  pt <- zz[, pt := ap$avoided][, .(pt = sum(pt)), by = year]
  dr <- sim_avoided(zz, C, "anchored", S = S)                 # 行 = grp = 年份；种子与 R/49 相同
  rows <- list()
  for (yy in KEY) {
    s <- summarise_draws(pt[year == yy]$pt, matrix(dr[match(yy, yrs), ], 1))
    rows[[length(rows) + 1L]] <- data.table(metric = "annual", year = yy, value = s$value, lower = s$lower, upper = s$upper)
  }
  for (per in list(list(y = 2014:2023, nm = "cum_2014_2023"), list(y = 2014:2019, nm = "cum_2014_2019"))) {
    s <- summarise_draws(pt[year %in% per$y, sum(pt)], matrix(colSums(dr[match(per$y, yrs), , drop = FALSE]), 1))
    rows[[length(rows) + 1L]] <- data.table(metric = per$nm, year = max(per$y), value = s$value, lower = s$lower, upper = s$upper)
  }
  rbindlist(rows)[, `:=`(analysis = analysis, detail = detail,
                         deaths = c(sapply(KEY, function(yy) zz[year == yy, sum(deaths)]), zz[year %in% 2014:2023, sum(deaths)], zz[year %in% 2014:2019, sum(deaths)]),
                         paf = c(sapply(KEY, function(yy) zz[year == yy, sum(paf_obs * deaths) / sum(deaths)]),
                                 zz[year %in% 2014:2023, sum(paf_obs * deaths) / sum(deaths)], zz[year %in% 2014:2019, sum(paf_obs * deaths) / sum(deaths)]))]
}

# ---- 0. 复现引擎 A ----
base <- run(copy(z0), "primary", "as published")
em <- fread("output/engine_matrix/engine_matrix.csv")[engine == "A"]
pub <- rbind(em[metric == "annual" & year %in% KEY][order(year), .(metric, year, value, lower, upper)],
             em[metric == "cum_2014_2023", .(metric, year, value, lower, upper)],
             em[metric == "cum_2014_2019", .(metric, year, value, lower, upper)])
setcolorder(base, names(pub))
stopifnot(nrow(base) == nrow(pub), max(abs(base$value - pub$value)) < 1, max(abs(base$lower - pub$lower)) < 1, max(abs(base$upper - pub$upper)) < 1)
b23 <- base[metric == "annual" & year == 2023L]; b19 <- base[metric == "annual" & year == 2019L]
stopifnot(round(b23$value / 1000, 1) == 422.5, round(b19$value / 1000, 1) == 255.5, round(b23$lower / 1000, 1) == 387.3, round(b23$upper / 1000, 1) == 455.7,
          round(base[metric == "cum_2014_2023"]$value / 1000) == 2336)
cat("== 0. 引擎 A 复现：与 output/engine_matrix/engine_matrix.csv 逐项一致 ==\n")

res <- list(base)

# ---- 1. 2013 锚点上调 ----
for (d in c(1, 2, 3, 4.3)) {
  zz <- copy(z0); zz[, x_cf := x_cf + d]
  res[[length(res) + 1L]] <- run(zz, "anchor_up", sprintf("C0=%.1f", C0 + d))
}
# ---- 1b. 站点反推的 2013 年水平（两条规则；附录 3 的官方城市均值 2016 = 47、2023 = 30 µg/m³）----
#   规则一：GBD 2016 年水平 + 按"城市均值降幅 / GBD 降幅"放大的 2013–2016 降幅；规则二：GBD 2013 年水平 + 城市均值超出 GBD 的降幅
st <- fread("output/supp_analyses/station_tri.csv")
g16 <- st[year == 2016L]$gbd; g23 <- unique(z0[year == 2023L & cause_id != 426L, x_obs]); x23 <- 30     # 肺癌格子用滞后暴露，排除后其余格子同值
rr_dec <- (47 - x23) / (g16 - g23)
bc_a <- g16 + (C0 - g16) * rr_dec; bc_b <- C0 + ((47 - x23) - (g16 - g23))
stopifnot(length(g23) == 1L, abs(g23 - 32.0) < 0.05, abs(bc_a - 53.556) < 0.001, abs(bc_b - 55.461) < 0.001, abs(rr_dec - 1.279) < 0.001)
for (bc in c(rule_1 = bc_a, rule_2 = bc_b)) {
  zz <- copy(z0); zz[, x_cf := as.numeric(bc)]
  res[[length(res) + 1L]] <- run(zz, "anchor_up", sprintf("C0=%.1f", bc))
}

# ---- 2. 2023 年份额跳升的反事实 ----
hs <- fread("output/multi_audit/hap_share_aggregate.csv")[location == "China" & year %in% 2013:2023][order(year)]
s23 <- hs[year == 2023L]$share_oap; s22 <- hs[year == 2022L]$share_oap
s_tr <- unname(predict(lm(share_oap ~ year, data = hs[year <= 2022L]), newdata = data.frame(year = 2023L)))
stopifnot(abs(s23 - 0.8954) < 5e-4, abs(s22 - 0.8241) < 5e-4, s_tr > 0.83, s_tr < 0.86)
for (sp in c(s22, s_tr)) {
  zz <- copy(z0); zz[year == 2023L, paf_obs := paf_obs * sp / s23]
  res[[length(res) + 1L]] <- run(zz, "share_jump_removed", sprintf("s2023=%.3f (x%.3f)", sp, sp / s23))
}

# ---- 3. 固定死亡基数（2019 年格子值）----
d19 <- z0[year == 2019L, .(sex_id, age_id, cause_id, d = deaths, lo = deaths_lo, hi = deaths_hi)]
zz <- copy(z0)
zz[d19, on = .(sex_id, age_id, cause_id), `:=`(deaths = i.d, deaths_lo = i.lo, deaths_hi = i.hi)]
stopifnot(nrow(zz) == nrow(z0), abs(zz[year == 2023L, sum(deaths)] - z0[year == 2019L, sum(deaths)]) < 1)
res[[length(res) + 1L]] <- run(zz, "deaths_2019_base", "deaths of every year set to the 2019 cell values")

out <- rbindlist(res)
fwrite(out, file.path(od, "sens_v017.csv"))

# ---- 摘要 ----
k3 <- function(v) sprintf("%.1f", v / 1000)
f <- function(r) sprintf("%s (%s–%s)", k3(r$value), k3(r$lower), k3(r$upper))
show <- function(a, d = NULL) {
  r <- if (is.null(d)) out[analysis == a] else out[analysis == a & detail == d]
  cat(sprintf("%-19s %-44s 2017 %-20s 2019 %-20s 2023 %-20s cum14-23 %-20s cum14-19 %s\n", a, r$detail[1],
              f(r[metric == "annual" & year == 2017L]), f(r[metric == "annual" & year == 2019L]), f(r[metric == "annual" & year == 2023L]),
              f(r[metric == "cum_2014_2023"]), f(r[metric == "cum_2014_2019"])))
}
cat("\n== 千人：点估计（95% UI）==\n"); show("primary")
cat("\n-- 1. 2013 锚点上调 --\n"); for (d in unique(out[analysis == "anchor_up"]$detail)) show("anchor_up", d)
cat("\n-- 2. 2023 年份额跳升的反事实 --\n"); for (d in unique(out[analysis == "share_jump_removed"]$detail)) show("share_jump_removed", d)
cat("\n-- 3. 固定死亡基数（2019）--\n"); show("deaths_2019_base")
cat(sprintf("\n份额：2022 %.4f，2023 %.4f，趋势外推 %.4f\n", s22, s23, s_tr))
b <- out[analysis == "primary"]
cat(sprintf("每例死亡的避免比例 u_t：2019 %.2f%%，2023 %.2f%%；六病因死亡数 2019 %.2f 百万，2023 %.2f 百万（+%.1f%%）\n",
            100 * b[metric == "annual" & year == 2019L]$value / b[metric == "annual" & year == 2019L]$deaths,
            100 * b[metric == "annual" & year == 2023L]$value / b[metric == "annual" & year == 2023L]$deaths,
            b[metric == "annual" & year == 2019L]$deaths / 1e6, b[metric == "annual" & year == 2023L]$deaths / 1e6,
            100 * (b[metric == "annual" & year == 2023L]$deaths / b[metric == "annual" & year == 2019L]$deaths - 1)))
cat("written output/supp_analyses/sens_v017.csv\n")
