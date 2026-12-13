# 31_saturation.R —— 发现③：GBD 2023 公开 RR 曲线的"饱和段"及其政策含义
# T2DM 曲线在 ~35 µg/m³ 后 RR 恒为 ~1.395；痴呆曲线在 ~35 后趋于 ~1.70（痴呆不在 Q1/Q5，只报曲线事实）
# 含义：当人群暴露高于饱和点时，暴露下降在该曲线下不产生任何归因获益变化
# 用法: Rscript R/31_saturation.R <rr_curves_csv> <cells_csv> <out_csv>

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("usage: Rscript R/31_saturation.R <rr_curves> <cells> <out>")
dir.create(dirname(a[3]), recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）
rr <- fread(a[1]); cells <- fread(a[2])

tab <- rr[cause_id %in% c(587L, 558L) & x %in% c(0, 2.4, 5.9, 10, 15, 20, 30, 34, 36, 40, 50, 100),
          .(cause = c(`587` = "T2DM", `558` = "Dementia")[as.character(cause_id)], x, rr)][order(cause, x)]
cat("== 曲线取值（GBD 2023 公开 MEAN 曲线）==\n")
print(dcast(tab, cause ~ x, value.var = "rr"))

# 饱和点定义：RR 首次达到其最大值的 99.9% 时的暴露
sat_from <- function(cid) {
  z <- rr[cause_id == cid][order(x)]
  z[x >= min(z$x[rr >= 0.999 * max(z$rr)])]$x[1]
}
sat_pt <- rr[cause_id == 587L & x == 35]$rr
flat_from <- sat_from(587L); flat_dem <- sat_from(558L)
cat(sprintf("\nT2DM: RR(35) = %.4f；RR 达到最大值 99.9%% 的暴露 = %.0f µg/m³；痴呆同口径 = %.0f µg/m³\n", sat_pt, flat_from, flat_dem))

cells <- cells[scenario == "hold_2013" & cause_id == 587L & year %in% c(2013, 2017, 2020, 2023)]
expo <- cells[, .(x_obs = x_obs[1], x_cf = x_cf[1], t2dm_deaths = sum(deaths), attr = sum(attr)), by = year]
cat("\n== T2DM 政策期事实（hold_2013）==\n"); print(expo)
fwrite(tab, a[3])
cat(sprintf("\nwrote %s\n结论要点：\n", a[3]))
cat(sprintf("  - T2DM 曲线在 %.0f µg/m³ 起饱和于 RR≈%.3f：暴露从 44.6（2013）降到 35 的整个前半段，锚定公式中 RR(C_obs)=RR(C_0)，归因获益恒为 0\n", flat_from, sat_pt))
cat("  - 2023 年全国暴露 32.2 才刚低于饱和点 → 第一阶段政策（2013–2019）对 T2DM 的归因获益 ≈ 0（管线实测 0–40 例/年）\n")
cat("  - 痴呆曲线同样在 ~35 后近饱和（RR 1.66→1.70）；痴呆未入 Q1/Q5，本分析未量化，作为叙事要点报告\n")
cat("  - 政策信息：清洁空气对糖尿病/痴呆获益的显现需要暴露降到 ~35 以下——即 2020 年以后的治理阶段\n")
