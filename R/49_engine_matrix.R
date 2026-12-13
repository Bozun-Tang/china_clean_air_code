# 49_engine_matrix.R —— 补1+补2：draw-level 重建：5 格引擎×暴露源矩阵、阶梯 UI、2019 终点、
#   累计（全期与排除疫情期）、主情景逐年 TOTAL draws（供图带）
#   A: GBD暴露×锚定(全年龄6病因)[主]  B: 卫星暴露×锚定(同口径)  C: GBD暴露×纯曲线(25+5病因)
#   D: 卫星暴露×纯曲线(25+5)         E: GEMM曲线(25+5)
# 用法: Rscript R/49_engine_matrix.R <cells_gbd> <cells_sat> <gbd_curves> <gemm_curves> <out_dir> [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 5) stop("usage: Rscript R/49_engine_matrix.R <cells_gbd> <cells_sat> <curves_rep> <curves_gemm> <out_dir> [S]")
S <- if (length(a) >= 6) as.integer(a[6]) else 2000L
od <- a[5]; dir.create(od, recursive = TRUE, showWarnings = FALSE)
cg <- fread(a[1]); cs <- fread(a[2])
curves <- fread(a[3])                                    # cells_*_curves（年龄/性别复刻版，GBD 公开曲线）
gemm <- fread(a[4])
C_gbd <- build_curve(curves, step = 0.5, xmax = 300)
tmref <- unique(curves[, .(ref = mean(rr[x >= 2.4 & x <= 5.9])), by = cause_id])
cdiv <- tmref[curves, on = "cause_id"]
cdiv[, `:=`(rr = rr / ref, rr_lo = rr_lo / ref, rr_hi = rr_hi / ref)]
C_tm <- build_curve(cdiv[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
C_gm <- build_curve(gemm[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)

runs <- list(
  A = list(cells = cg[scenario == "hold_2013"], C = C_gbd, mode = "anchored", scope = "all_6"),
  B = list(cells = cs[scenario == "hold_2013"], C = C_gbd, mode = "anchored", scope = "all_6"),
  C = list(cells = cg[scenario == "hold_2013" & age_id >= 10L & cause_id != 587L], C = C_tm, mode = "curve", scope = "25+_5"),
  D = list(cells = cs[scenario == "hold_2013" & age_id >= 10L & cause_id != 587L], C = C_tm, mode = "curve", scope = "25+_5"),
  E = list(cells = cg[scenario == "hold_2013" & age_id >= 10L & cause_id != 587L], C = C_gm, mode = "curve", scope = "25+_5")
)
YRS <- c(2017L, 2019L, 2020L, 2023L)
out <- list(); annual <- list()
for (k in names(runs)) {
  z <- runs[[k]]$cells
  ap <- avoided_point(z, runs[[k]]$C, runs[[k]]$mode)
  z[, avoided := ap$avoided]
  key <- unique(z[, .(grp, year)])[order(grp)]
  draws <- sim_avoided(z, runs[[k]]$C, runs[[k]]$mode, S = S)
  tot <- z[, .(pt = sum(avoided)), by = year]
  for (yy in sort(unique(z$year))) {
    g <- key[year == yy]$grp
    s <- summarise_draws(tot[year == yy]$pt, matrix(colSums(draws[g, ]), 1))
    out[[length(out) + 1L]] <- data.table(engine = k, scope = runs[[k]]$scope, metric = "annual", year = yy,
                                          value = s$value, lower = s$lower, upper = s$upper)
  }
  for (per in list(list(y = 2014:2023, nm = "cum_2014_2023"), list(y = 2014:2019, nm = "cum_2014_2019"))) {
    g <- key[year %in% per$y]$grp
    pt <- tot[year %in% per$y, sum(pt)]
    s <- summarise_draws(pt, matrix(colSums(draws[g, ]), 1))
    out[[length(out) + 1L]] <- data.table(engine = k, scope = runs[[k]]$scope, metric = per$nm, year = NA_integer_,
                                          value = s$value, lower = s$lower, upper = s$upper)
  }
  annual[[k]] <- draws                                     # 行=grp；年份映射在 key
  cat("done engine", k, "\n")
}
res <- rbindlist(out)
fwrite(res, file.path(od, "engine_matrix.csv"))
saveRDS(lapply(names(annual), function(k) list(key = unique(runs[[k]]$cells[, .(grp, year)])[order(grp)], draws = annual[[k]])),
        file.path(od, "annual_draws.rds"))

# 主情景 A 逐年 TOTAL draws → 图带用 CSV
ka <- unique(runs$A$cells[, .(grp, year)])[order(grp)]
band <- rbindlist(lapply(sort(unique(ka$year)), function(yy) {
  g <- ka[year == yy]$grp
  data.table(year = yy, t(colSums(annual$A[g, ])))
}))
fwrite(band, file.path(od, "hold2013_annual_total_draws.csv"))

# 分病因 UI（主情景，关键年）
zb <- runs$A$cells
kb <- unique(zb[, .(grp, year, cause_id)])[order(grp)]
db <- sim_avoided(zb, C_gbd, "anchored", S = S)
CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")
bc <- rbindlist(lapply(which(kb$year %in% YRS), function(i) {
  pv <- sum(avoided_point(zb[grp == kb$grp[i]], C_gbd, "anchored")$avoided)
  s <- summarise_draws(pv, matrix(db[kb$grp[i], ], 1))
  data.table(year = kb$year[i], cause = CAUSE_NAMES[as.character(kb$cause_id[i])], value = s$value, lower = s$lower, upper = s$upper)
}))
fwrite(bc, file.path(od, "by_cause_ui_key_years.csv"))

# 前看阶梯 UI（GBD 锚定全年龄；GBD 曲线 25+5；GEMM 25+5）
x23 <- 32.0
z0 <- cg[scenario == "hold_2013" & year == 2023]
z0[, `:=`(x_obs = x23, x_cf = NA_real_, x_obs_lo = NA_real_, x_obs_hi = NA_real_)]
ladd <- list()
for (rg in c(25, 20, 15, 10, 5, 2.4)) {
  zA <- copy(z0); zA[, x_cf := rg]
  dA <- sim_avoided(zA, C_gbd, "anchored", S = S)
  ptA <- -sum(avoided_point(zA, C_gbd, "anchored")$avoided)
  sA <- summarise_draws(ptA, matrix(colSums(dA), 1))
  ladd[["A"]] <- c(ladd[["A"]], list(data.table(rung = rg, value = sA$value, lower = sA$lower, upper = sA$upper)))
  zM <- copy(z0)[age_id >= 10L & cause_id != 587L]; zM[, x_cf := rg]
  for (eng in list(list(nm = "C", CC = C_tm), list(nm = "E", CC = C_gm))) {
    dM <- sim_avoided(zM, eng$CC, "curve", S = S)
    ptM <- -sum(avoided_point(zM, eng$CC, "curve")$avoided)
    sM <- summarise_draws(ptM, matrix(colSums(dM), 1))
    ladd[[eng$nm]] <- c(ladd[[eng$nm]], list(data.table(rung = rg, value = sM$value, lower = sM$lower, upper = sM$upper)))
  }
  cat("rung", rg, "done\n")
}
fwrite(rbindlist(lapply(names(ladd), function(k) rbindlist(ladd[[k]])[, engine := k][])), file.path(od, "ladder_ui.csv"))

cat("\n== 五格矩阵（万/年；中括号 95% UI）==\n")
print(dcast(res[metric == "annual" & year %in% YRS], year ~ engine,
            value.var = c("value", "lower", "upper")))
cat("\n== 累计 ==\n"); print(res[metric != "annual"])
cat("\n== 阶梯（万/年）==\n"); print(dcast(rbindlist(lapply(names(ladd), function(k) rbindlist(ladd[[k]])[, engine := k][])), rung ~ engine, value.var = "value"))
