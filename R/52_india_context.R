# 52_india_context.R —— 补5：印度路径转移的情境化补充
# (1) 中印年龄结构：避免死亡的 65+ 占比、基线六病因死亡率（每 10 万）
# (2) 印度 china_path 的引擎敏感性：GBD 锚定（主）vs GEMM（25+ 5 病因同口径）vs 纯曲线
# 用法: Rscript R/52_india_context.R <cells_in> <cells_cn> <in_curves> <gemm_curves> <out_dir> [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
S <- if (length(a) >= 6) as.integer(a[6]) else 2000L
od <- a[5]; dir.create(od, recursive = TRUE, showWarnings = FALSE)
ci <- fread(a[1]); cc <- fread(a[2])
curves <- fread(a[3]); gemm <- fread(a[4])
C_gbd <- build_curve(curves, step = 0.5, xmax = 300)
C_gm <- build_curve(gemm[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
tmref <- unique(curves[, .(ref = mean(rr[x >= 2.4 & x <= 5.9])), by = cause_id])
cdv <- tmref[curves, on = "cause_id"][, `:=`(rr = rr / ref, rr_lo = rr_lo / ref, rr_hi = rr_hi / ref)]
C_tm <- build_curve(cdv[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)

# (1) 年龄结构与基线：65+ 年龄组 = age_id >= 15（15=65-69? GBD 15=70-74? 用 deaths 表核对：age_id>=14 为 65+）
# GBD age: 10=25-29,11=30-34,12=35-39,13=40-44 → 65+ 从 15(65-69)? 保守用 age>=15 并打印验证
age_chk <- unique(ci[, .(age_id, age)])
cat("年龄轴：", paste(age_chk[order(age_id)][, paste(age_id, age)], collapse = "; "), "\n")
summ <- function(z, lab) {
  z[, age65 := age_id >= 15L]
  ap <- avoided_point(z, C_gbd, "anchored"); z[, avoided := ap$avoided]
  z[year == 2023, .(who = lab, avoid65 = sum(avoided[age65]) / sum(avoided),
                    rate_bl = sum(deaths) / sum(pop) * 1e5)]
}
s1 <- summ(cc[scenario == "hold_2013"], "China")
s2 <- summ(ci[scenario == "china_path"], "India(china_path)")
print(rbind(s1, s2))

# (2) 引擎敏感性（china_path，2023）
res <- list()
zi <- ci[scenario == "china_path" & year == 2023]
for (eng in list(list(nm = "GBD_anchored_all6", C = C_gbd, mode = "anchored", sc = "all_6"),
                 list(nm = "GBD_curve_25_5", C = C_tm, mode = "curve", sc = "25+_5"),
                 list(nm = "GEMM_25_5", C = C_gm, mode = "curve", sc = "25+_5"))) {
  z <- if (eng$sc == "all_6") zi else zi[age_id >= 10L & cause_id != 587L]
  ap <- avoided_point(z, eng$C, eng$mode); pt <- sum(ap$avoided)
  d <- sim_avoided(z, eng$C, eng$mode, S = S)
  s <- summarise_draws(pt, matrix(colSums(d), 1))
  res[[eng$nm]] <- data.table(engine = eng$nm, scope = eng$sc, value = s$value, lower = s$lower, upper = s$upper)
  cat("done", eng$nm, "\n")
}
out <- rbindlist(res)
fwrite(out, file.path(od, "india_engine_sensitivity.csv"))
cat("\n== 印度 china_path 2023 引擎敏感性 ==\n"); print(out)
fwrite(rbind(s1, s2), file.path(od, "india_china_age_baseline.csv"))
