# 63_p1_fixes.R —— P0 补遗：(a) 真 matched-scope 锚定 25+/5 病因（A′ 格，交叉验证用）
#   (b) 排名 MC 扩展：P(top-3) 与剔除两个城市型经济体（新加坡、卢森堡）后的 P(第一)
# 用法: Rscript R/63_p1_fixes.R <pm_summary_csv> <level3_csv> [S=2000] [B=10000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
S <- if (length(a) >= 3) as.integer(a[3]) else 2000L
B <- if (length(a) >= 4) as.integer(a[4]) else 10000L
for (d in c("output/engine_matrix", "output/global_exposure")) dir.create(d, recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）

# ---- (a) A′：GBD 暴露 × 锚定 × 25+/5 病因（与 C/E 同口径）----
cells <- fread("data_processed/gbd2023/cells_lag10.csv")[scenario == "hold_2013" & age_id >= 10L & cause_id != 587L]
curves <- fread("data_processed/gbd2023/cells_lag10_curves.csv")
C_gbd <- build_curve(curves, step = 0.5, xmax = 300)
cells[, avoided := avoided_point(cells, C_gbd, "anchored")$avoided]
dr <- sim_avoided(cells, C_gbd, "anchored", S = S)
key <- unique(cells[, .(grp, year)])[order(grp)]
tot <- cells[, .(pt = sum(avoided)), by = year]
YRS <- c(2017L, 2019L, 2020L, 2023L)
resA <- rbindlist(lapply(sort(unique(cells$year)), function(yy) {
  g <- key[year == yy]$grp
  s <- summarise_draws(tot[year == yy]$pt, matrix(colSums(dr[g, ]), 1))
  data.table(year = yy, value = s$value, lower = s$lower, upper = s$upper)
}))
cat("== (a) A′ GBD暴露×锚定×25+/5（与 C/E 同口径；例/年）==\n")
print(resA[year %in% YRS][, .(year, value = round(value), lo = round(lower), hi = round(upper))])
c_eng <- 456.9e3; gemm <- 543.0e3
cat(sprintf("2023: A′ %.1f万 vs C(纯曲线) %.1f万 → 差 %.1f%% | vs E(GEMM) %.1f万 → GEMM 高 %.1f%%\n",
    resA[year == 2023]$value / 1e3, c_eng / 1e3, 100 * (c_eng / resA[year == 2023]$value - 1),
    gemm / 1e3, 100 * (gemm / resA[year == 2023]$value - 1)))
fwrite(resA, "output/engine_matrix/engine_Aprime.csv")

# ---- (b) 排名 MC 扩展 ----
pm <- fread(a[1]); h <- fread(a[2])
d <- pm[location_id %in% h$location_id & year_id %in% c(2013, 2023)]
w <- dcast(d, location_id ~ year_id, value.var = c("mean", "lower", "upper"))
setnames(w, c("location_id", "m13", "m23", "l13", "l23", "u13", "u23"))
w <- h[w, on = "location_id"]; setnames(w, "location_name", "nm")
w[, `:=`(s13 = (u13 - l13) / 3.92, s23 = (u23 - l23) / 3.92)][, sd_d := sqrt(s13^2 + s23^2)]
run_mc <- function(pool) {
  cn <- pool[location_id == 6]; oth <- pool[location_id != 6]
  set.seed(20261204)
  dcn <- rnorm(B, cn$m23 - cn$m13, cn$sd_d)
  D_ot <- t(sapply(seq_len(nrow(oth)), function(i) rnorm(B, oth$m23[i] - oth$m13[i], oth$sd_d[i])))
  above <- colSums(D_ot > rep(dcn, each = nrow(D_ot)))       # 比中国更不负（降幅更小）的国家数
  c(p1 = mean(above == nrow(D_ot)), top3 = mean(above >= nrow(D_ot) - 2))   # rank = nrow-above+1
}
full <- run_mc(w)
noCity <- run_mc(w[!location_id %in% c(69L, 251L)])          # 69=Singapore, 251=Luxembourg
out <- data.table(scenario = c("all 204", "excl. Singapore & Luxembourg"),
                  P_rank1 = c(full["p1"], noCity["p1"]), P_top3 = c(full["top3"], noCity["top3"]))
cat("\n== (b) 排名 MC（B=10000，独立正态=保守）==\n"); print(out)
fwrite(out, "output/global_exposure/rank_mc_extended.csv")
sg <- w[location_id == 69]
cat(sprintf("对照：中国 −%.2f/yr [sd %.2f]；新加坡 −%.2f/yr [sd %.2f]\n",
    (w[location_id == 6]$m13 - w[location_id == 6]$m23) / 10, w[location_id == 6]$sd_d / 10,
    (sg$m13 - sg$m23) / 10, sg$sd_d / 10))
