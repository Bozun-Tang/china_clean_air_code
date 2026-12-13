# 70_india_forward.R —— 5.6 印度前看情景：固定 2023 年人口与死亡数，环境 PM2.5 降到各档位每年可避免多少死亡
#   引擎：A GBD 锚定（全年龄、六病因）｜C GBD 公开曲线 TMREL 归一（25+、五病因）｜E GEMM（25+、五病因）
#   前看 = 即时暴露改变（不用肺癌滞后，同 R/30/R/49）；前看不给暴露 UI（同 R/49 阶梯）
#   注意：GBD 发布的"环境 PM 归因"= 总 PM 归因按环境/家庭暴露比例拆分后的份额；家庭固体燃料份额下降会推高它，
#         所以 A 的锚里混有家庭份额成分。印度 2023 年仍有约两成人口使用固体烹饪燃料，A 仅作对照，以 C/E 为主。
# 用法: Rscript R/70_india_forward.R <cells> <gbd_curves> <gemm_curves> <expo> <out_csv> [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 5) stop("usage: Rscript R/70_india_forward.R <cells> <gbd_curves> <gemm_curves> <expo> <out> [S]")
S <- if (length(a) >= 6) as.integer(a[6]) else 2000L
CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")
cells <- fread(a[1]); curves <- fread(a[2]); gemm <- fread(a[3]); ex <- fread(a[4]); setorder(ex, year)
C_gbd <- build_curve(curves, step = 0.5, xmax = 300)
tmrel_ref <- curves[between(x, 2.4, 5.9), .(ref = mean(rr)), by = cause_id]
cdiv <- tmrel_ref[curves, on = "cause_id"]
C_tm <- build_curve(cdiv[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
C_gm <- build_curve(gemm[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
x13 <- ex[year == 2013]$pm; x23 <- ex[year == 2023]$pm; slope <- (x23 - x13) / 10
z0 <- cells[scenario == "hold_2013" & year == 2023]
z0[, `:=`(x_obs = x23, x_cf = NA_real_, x_obs_lo = NA_real_, x_obs_hi = NA_real_)]
d23 <- z0[, .(deaths = sum(deaths), attr = sum(attr)), by = cause_id][, cause := CAUSE_NAMES[as.character(cause_id)]]

rg <- data.table(
  rung = c(x23 * 0.8, x23 * 0.7, x23 * 0.6, 35, 25, 15, 10, 5, x23 + 7 * slope, x23 + 12 * slope),
  class = c(rep("cut", 3), rep("who", 5), rep("trend", 2)),
  label = c("-20% vs 2023", "-30% vs 2023", "-40% vs 2023", "WHO IT-1 (35)", "WHO IT-2 (25)", "WHO IT-3 (15)", "WHO IT-4 (10)", "WHO AQG (5)",
            "current trend, 2030", "current trend, 2035"))
setorder(rg, -rung)
eng <- list(A = list(mode = "anchored", C = C_gbd, scope = "all ages, six causes"),
            C = list(mode = "curve", C = C_tm, scope = "25+, five causes"),
            E = list(mode = "curve", C = C_gm, scope = "25+, five causes"))
res <- list(); byc <- list()
for (i in seq_len(nrow(rg))) {
  z <- copy(z0); z[, x_cf := rg$rung[i]]
  for (k in names(eng)) {
    zz <- if (k == "A") z else z[age_id >= 10L & cause_id != 587L]
    d <- sim_avoided(zz, eng[[k]]$C, eng[[k]]$mode, S = S)
    pt <- -sum(avoided_point(zz, eng[[k]]$C, eng[[k]]$mode)$avoided)
    s <- summarise_draws(pt, matrix(colSums(d), 1))
    s[, `:=`(lower = -upper, upper = -lower)]                # 抽样的是 avoided（前看为负），可避免死亡的 UI 取负并换序
    res[[length(res) + 1L]] <- data.table(engine = k, scope = eng[[k]]$scope, class = rg$class[i], label = rg$label[i], rung = rg$rung[i],
                                          avoidable = s$value, lower = s$lower, upper = s$upper)
    zz[, av := avoided_point(zz, eng[[k]]$C, eng[[k]]$mode)$avoided]
    byc[[length(byc) + 1L]] <- zz[, .(avoidable = -sum(av)), by = cause_id][, `:=`(engine = k, label = rg$label[i], cause = CAUSE_NAMES[as.character(cause_id)])]
  }
  cat(sprintf("%-22s rung %.1f done\n", rg$label[i], rg$rung[i]))
}
out <- rbindlist(res); setorder(out, engine, -rung)
fwrite(out, a[5]); fwrite(rbindlist(byc), sub("[.]csv$", "_by_cause.csv", a[5]))
cat(sprintf("\nIndia 2023: x = %.2f (2013: %.2f; slope %+.3f/yr) | six-cause deaths %.0f thousand/yr | ambient-PM-attributed %.0f thousand/yr\n",
            x23, x13, slope, sum(d23$deaths) / 1e3, sum(d23$attr) / 1e3))
w <- dcast(out, engine + scope ~ label, value.var = "avoidable"); num <- setdiff(names(w), c("engine", "scope"))
w[, (num) := lapply(.SD, function(v) round(v / 1e3, 1)), .SDcols = num]; print(w)
