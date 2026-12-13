# 30_forward_ladder.R —— 前看"边际收益阶梯"：2023 年暴露降到 WHO 各级阈值各值多少避免死亡
# 三套引擎对比：(a) GBD 曲线锚定模式（主）；(b) GBD 曲线纯曲线模式（TMREL 归一，25+ 与 GEMM 对齐口径）；
#               (c) GEMM 纯曲线模式（Burnett 2018 含中国队列参数；仅 25+；无 T2DM）
# 前看情景 = 即时暴露改变（当年值，不用肺癌滞后——滞后只适用于回看历史情景，报告注明）
# 用法: Rscript R/30_forward_ladder.R <cells_csv> <gbd_curves_csv> <gemm_curves_csv> <expo_csv> <out_csv>
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 5) stop("usage: Rscript R/30_forward_ladder.R <cells> <gbd_curves> <gemm_curves> <expo> <out>")
dir.create(dirname(a[5]), recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）
cells <- fread(a[1])
gbd_curves <- fread(a[2]); gemm_curves <- fread(a[3])
ex <- fread(a[4]); setorder(ex, year)
CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")

# 2023 年格子（任一情景行共享同一套死亡/锚；取 hold_2013 的行再覆盖暴露为当年值）
z0 <- cells[scenario == "hold_2013" & year == 2023]
x23 <- ex[year == 2023]$pm
z0[, `:=`(x_obs = x23, x_cf = NA_real_, x_obs_lo = NA_real_, x_obs_hi = NA_real_)]

# 曲线对象：GBD 原始（锚定用）、GBD TMREL 归一（纯曲线用）、GEMM
C_gbd <- build_curve(gbd_curves, step = 0.5, xmax = 300)
tmrel_ref <- gbd_curves[between(x, 2.4, 5.9), .(ref = mean(rr)), by = cause_id]
gbd_tm <- gbd_curves[tmrel_ref, on = "cause_id"][, `:=`(rr = rr / ref, rr_lo = rr_lo / ref, rr_hi = rr_hi / ref)]
C_gbd_tm <- build_curve(gbd_tm[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
C_gemm <- build_curve(gemm_curves[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)

RUNGS <- c(25, 20, 15, 10, 5, 2.4)                                  # WHO 2021 IT-2/中间档/IT-3/IT-4/AQG/TMREL 下限
res <- list()
for (rg in RUNGS) {
  z <- copy(z0); z[, x_cf := rg]
  ap <- avoided_point(z, C_gbd, "anchored"); z[, avoidable := -(ap$avoided)]   # (a) 全年龄锚定；降暴露 → 可再避免为正
  agg <- z[, .(avoidable = sum(avoidable)), by = cause_id][, cause := CAUSE_NAMES[as.character(cause_id)]]
  res[[length(res) + 1L]] <- agg[, .(engine = "GBD_anchored", ages = "all", cause, avoidable, rung = rg, x = x23)]
  z25 <- z[age_id >= 10L]                                            # (b)(c) 25+ 对齐口径
  ap2 <- avoided_point(z25, C_gbd_tm, "curve"); z25[, avoidable := -(ap2$avoided)]
  agg2 <- z25[, .(avoidable = sum(avoidable)), by = cause_id][, cause := CAUSE_NAMES[as.character(cause_id)]]
  res[[length(res) + 1L]] <- agg2[, .(engine = "GBD_curve_tmrel", ages = "25+", cause, avoidable, rung = rg, x = x23)]
  z5 <- z25[cause_id != 587L]                                        # GEMM 无 T2DM
  if (nrow(z5)) {
    ap3 <- avoided_point(z5, C_gemm, "curve"); z5[, avoidable := -(ap3$avoided)]
    agg3 <- z5[, .(avoidable = sum(avoidable)), by = cause_id][, cause := CAUSE_NAMES[as.character(cause_id)]]
    res[[length(res) + 1L]] <- agg3[, .(engine = "GEMM_curve", ages = "25+", cause, avoidable, rung = rg, x = x23)]
  }
}
r <- rbindlist(res, fill = TRUE)
setorder(r, engine, rung, cause)
tot <- r[, .(cause = "TOTAL", avoidable = sum(avoidable)), by = .(engine, ages, rung, x)]
r <- rbind(r, tot, fill = TRUE)
fwrite(r, a[5])

cat(sprintf("2023 年暴露 x = %.1f µg/m³（临时卫星序列；正式版换 GBD 暴露）\n\n== 阶梯总表（可再避免死亡，全病因合计）==\n", x23))
print(dcast(r[cause == "TOTAL"], engine + ages ~ rung, value.var = "avoidable"))
cat("\n== 分阶梯增量（每再降一档新增可避免死亡）==\n")
inc <- r[cause == "TOTAL"][order(rung)][, .(rung, avoidable, inc = avoidable - shift(avoidable)), by = .(engine, ages)]
print(dcast(inc, engine + ages ~ rung, value.var = "inc"))
cat("\n== GEMM 分病因（降到 15 µg/m³ 一档）==\n")
print(r[engine == "GEMM_curve" & rung == 15][order(-avoidable)])
