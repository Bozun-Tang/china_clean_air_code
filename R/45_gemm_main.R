# 45_gemm_main.R —— F：主情景（hold_2013，2014-2023 轨迹）的曲线族稳健性
# 三引擎同口径对照：(a) GBD 锚定 全年龄 6 病因（主分析参照）
#                   (b) GBD 曲线(TMEML 归一) 25+ 5 病因（无 T2DM）
#                   (c) GEMM 曲线（Burnett 2018 含中国队列）25+ 5 病因
# 回答审稿人：换曲线族，"PM 下降避免 40+ 万/年"的结论是否保持
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 4) stop("usage: Rscript R/45_gemm_main.R <cells> <gbd_curves> <gemm_curves> <out_dir>")
dir.create(a[4], recursive = TRUE, showWarnings = FALSE)
cells <- fread(a[1])
gbd_curves <- fread(a[2]); gemm_curves <- fread(a[3])
CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")

C_gbd <- build_curve(gbd_curves, step = 0.5, xmax = 300)
tmrel_ref <- gbd_curves[between(x, 2.4, 5.9), .(ref = mean(rr)), by = cause_id]
gbd_tm <- gbd_curves[tmrel_ref, on = "cause_id"][, `:=`(rr = rr / ref, rr_lo = rr_lo / ref, rr_hi = rr_hi / ref)]
C_gbd_tm <- build_curve(gbd_tm[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
C_gemm <- build_curve(gemm_curves[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)

z <- cells[scenario == "hold_2013" & year >= 2014]
res <- list()
run1 <- function(zz, C, mode, eng, ages) {
  ap <- avoided_point(zz, C, mode); zz <- copy(zz); zz[, avoided := ap$avoided]
  agg <- zz[, .(avoided = sum(avoided)), by = .(year, cause_id)][, cause := CAUSE_NAMES[as.character(cause_id)]]
  agg[, `:=`(engine = eng, ages = ages)]
}
res[["a"]] <- run1(z, C_gbd, "anchored", "GBD_anchored", "all_6causes")
z25 <- z[age_id >= 10L & cause_id != 587L]
res[["b"]] <- run1(z25, C_gbd_tm, "curve", "GBD_curve_tmrel", "25+_5causes")
res[["c"]] <- run1(z25, C_gemm, "curve", "GEMM_curve", "25+_5causes")
r <- rbindlist(res)
tot <- r[, .(cause = "TOTAL", avoided = sum(avoided)), by = .(engine, ages, year)]
r <- rbind(r, tot, fill = TRUE)
fwrite(r, file.path(a[4], "table_engine_main_scenario.csv"))

cat("== hold_2013 年度避免死亡（三引擎，万/年）==\n")
print(dcast(r[cause == "TOTAL" & year %in% c(2014, 2017, 2020, 2023)], engine + ages ~ year, value.var = "avoided"))
cat("\n== 2023 分病因（b vs c 同口径 25+ 5 病因）==\n")
print(dcast(r[year == 2023 & engine != "GBD_anchored"], cause ~ engine, value.var = "avoided"))
cat("\n注意：锚定版(全年龄6病因)与曲线版(25+5病因)口径不同，比值看量级而非差值。\n")
