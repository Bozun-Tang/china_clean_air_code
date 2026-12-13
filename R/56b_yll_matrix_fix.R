# 56b_yll_matrix_fix.R —— 修正五格 YLL 矩阵：draws 行=max(grp) 全行索引，按 grp 值对齐缩放
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
dir.create("output/engine_matrix", recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）

cg <- fread("data_processed/gbd2023/cells_lag10.csv")
cs <- fread("data_processed/gbd2023/cells_satpw_lag10.csv")
curves <- fread("data_processed/gbd2023/cells_lag10_curves.csv")
gemm <- fread("data_processed/gbd2023/rr_curves_gemm.csv")
C_gbd <- build_curve(curves, step = 0.5, xmax = 300)
tmref <- unique(curves[, .(ref = mean(rr[x >= 2.4 & x <= 5.9])), by = cause_id])
cdiv <- tmref[curves, on = "cause_id"]; cdiv[, `:=`(rr = rr / ref, rr_lo = rr_lo / ref, rr_hi = rr_hi / ref)]
C_tm <- build_curve(cdiv[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
C_gm <- build_curve(gemm[, .(cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)], step = 0.5, xmax = 300)
runs <- list(
  A = list(cells = cg[scenario == "hold_2013"], C = C_gbd, mode = "anchored"),
  B = list(cells = cs[scenario == "hold_2013"], C = C_gbd, mode = "anchored"),
  C = list(cells = cg[scenario == "hold_2013" & age_id >= 10L & cause_id != 587L], C = C_tm, mode = "curve"),
  D = list(cells = cs[scenario == "hold_2013" & age_id >= 10L & cause_id != 587L], C = C_tm, mode = "curve"),
  E = list(cells = cg[scenario == "hold_2013" & age_id >= 10L & cause_id != 587L], C = C_gm, mode = "curve"))
q2 <- fread("data_processed/gbd2023/q2_yll_num.csv")
yll <- q2[metric == "Number" & sex %in% c("Male", "Female"), .(year, sex_id, age_id, cause_id, yll = value)]

yl <- list()
for (k in names(runs)) {
  z <- runs[[k]]$cells
  z[, avoided := avoided_point(z, runs[[k]]$C, runs[[k]]$mode)$avoided]
  z <- yll[z, on = .(year, sex_id, age_id, cause_id), nomatch = NULL]
  z[, ypd := ifelse(deaths > 0, yll / deaths, 0)]
  z[, yll_pt := avoided * ypd]
  gp  <- z[, .(yll = sum(yll_pt), dpt = sum(avoided)), by = grp]
  key <- unique(z[, .(grp, year)])
  gr  <- sum(gp$yll) / sum(gp$dpt)                       # 全局兜底比率
  dr  <- sim_avoided(z, runs[[k]]$C, runs[[k]]$mode, S = 2000L)
  stopifnot(nrow(dr) >= max(gp$grp))
  s <- rep(gr, nrow(dr))
  s[gp$grp] <- ifelse(abs(gp$dpt) >= 1, gp$yll / gp$dpt, gr)
  yd <- sweep(dr, 1, s, "*")
  ann <- gp[key, on = "grp"][, .(yll_point = sum(yll)), by = year]
  for (yy in ann$year) {
    rows <- key[year == yy]$grp
    sset <- summarise_draws(ann[year == yy]$yll_point, matrix(colSums(yd[rows, , drop = FALSE]), 1))
    yl[[length(yl) + 1L]] <- data.table(engine = k, metric = "annual", year = yy,
      value = sset$value, lower = sset$lower, upper = sset$upper)
  }
  for (per in list(list(y = 2014:2023, nm = "cum_2014_2023"), list(y = 2014:2019, nm = "cum_2014_2019"))) {
    rows <- key[year %in% per$y]$grp
    pt <- ann[year %in% per$y, sum(yll_point)]
    sset <- summarise_draws(pt, matrix(colSums(yd[rows, , drop = FALSE]), 1))
    yl[[length(yl) + 1L]] <- data.table(engine = k, metric = per$nm, year = NA,
      value = sset$value, lower = sset$lower, upper = sset$upper)
  }
  cat("YLL", k, "done | 2023 =", round(yl[[length(yl) - 8L]]$value / 1e6, 2), "M\n")
}
ylm <- rbindlist(yl); fwrite(ylm, "output/engine_matrix/yll_matrix.csv")
cat("== 五格 YLL（百万生命年，点 [95% UI]）==\n")
w <- dcast(ylm[metric == "annual" & year %in% c(2017, 2019, 2020, 2023)], year ~ engine, value.var = c("value"))
print(w[, lapply(.SD, function(v) round(v / 1e6, 2))])
cat("cum:\n"); print(dcast(ylm[metric != "annual"], metric ~ engine, value.var = "value")[, lapply(.SD, function(v) if (is.numeric(v)) round(v / 1e6, 2) else v)])
cat("UI 抽查（A 2023 / E 2023 / A cum）:\n")
print(ylm[engine == "A" & metric == "annual" & year == 2023][, .(metric, year, value = round(value / 1e6, 2), lower = round(lower / 1e6, 2), upper = round(upper / 1e6, 2))])
print(ylm[engine == "E" & metric == "annual" & year == 2023][, .(metric, year, value = round(value / 1e6, 2), lower = round(lower / 1e6, 2), upper = round(upper / 1e6, 2))])
print(ylm[engine == "A" & metric == "cum_2014_2023"][, .(metric, year, value = round(value / 1e6, 2), lower = round(lower / 1e6, 2), upper = round(upper / 1e6, 2))])
