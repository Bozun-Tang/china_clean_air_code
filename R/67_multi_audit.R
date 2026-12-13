# 67_multi_audit.R —— 5.1 多国审计复现（单国通用版；每个国家各跑一次，汇总行追加到 summary_csv）
#   Test A  聚合 PAF 不变性（R/60 移植）：原始 / y0 权重标准化 PAF、两项分解、RR_eff、
#           公开曲线下应有的 ΔlnRR（病因别 / 聚合 / 层内）、层内 ln RR_eff 变化
#   Test B  2023 公开曲线反演（R/41 移植，向量化；各组 k 跨年共享、死亡加权、闭式）：逐病因与 SHARED；lo/hi 曲线给带
#   Test C  2019 公开曲线反演（R/61 移植）：k-free（IHD+卒中，≥25 岁）与全局 κ（四病因）
# 输入合同：<cells_csv> 含 year, sex_id, age_id, age, cause_id, deaths, attr（或 paf_obs）；有 scenario 列则取 hold_2013
# 用法: Rscript R/67_multi_audit.R <cells_csv> <out_dir> <location_id> [years=2011:2023|逗号列表|all] [y0=2013] [y1=2023] [legacy=0]
#   legacy=1：沿用 R/41 的做法（从 40 起步，粗网格 1 轮 + 细网格 2 轮坐标更新）。2026-12-05 发现该做法在两年窗口下不收敛
#   （R/73：六国反演解的残差是最优解的 18–41 倍，最优解贴着官方暴露），默认改用多起点稳健反演 invert_robust()。
#   中国 13 年窗口两者相差约 1%（R/41 路径残差 9,149，稳健最优 9,057），R/41 的定性结论不变。
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("usage: Rscript R/67_multi_audit.R <cells_csv> <out_dir> <location_id> [years] [y0] [y1]")
dir.create(a[2], recursive = TRUE, showWarnings = FALSE)
loc <- as.integer(a[3]); y0 <- if (length(a) >= 5) as.integer(a[5]) else 2013L; y1 <- if (length(a) >= 6) as.integer(a[6]) else 2023L
legacy <- length(a) >= 7 && a[7] == "legacy=1"
C6 <- c(493L, 494L, 509L, 426L, 322L, 587L); C5 <- C6[1:5]
CN <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")

cells <- fread(a[1])
if ("scenario" %in% names(cells)) cells <- if (any(cells$scenario == "hold_2013")) cells[scenario == "hold_2013"] else cells[scenario == cells$scenario[1]]
cells <- cells[cause_id %in% C6 & is.finite(deaths) & deaths > 0 & is.finite(year)]
pv <- if ("paf_obs" %in% names(cells)) cells$paf_obs else cells$attr / cells$deaths
cells[, paf := pmin(pmax(pv, 0), 1 - 1e-9)]
cells <- cells[is.finite(paf)]
if (length(a) >= 4 && a[4] != "all") {
  yv <- if (grepl(":", a[4])) { z <- as.integer(strsplit(a[4], ":")[[1]]); z[1]:z[2] } else as.integer(strsplit(a[4], ",")[[1]])
  cells <- cells[year %in% yv]
}
yrs <- sort(unique(cells$year)); Ty <- length(yrs)
if (!all(c(y0, y1) %in% yrs)) stop("endpoint years missing")
cells[, `:=`(lrr = log(1 / (1 - paf)), key = paste(cause_id, age_id, sex_id))]

pm <- fread("data_raw/gbd2023/ghdx_pm_x/IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV")
pm <- pm[location_id == loc][order(year_id)]; lname <- pm$location_name[1]
pm <- pm[year_id %in% yrs, .(year = as.integer(year_id), official = mean, off_lo = lower, off_hi = upper)]
x0 <- pm[year == y0]$official; x1 <- pm[year == y1]$official
cur <- fread("data_processed/gbd2023/rr_curves_pm.csv")[order(cause_id, x)]
lc <- function(cid, col, x) approx(cur[cause_id == cid]$x, log(cur[cause_id == cid][[col]]), xout = x, rule = 2)$y

## ================= Test A =================
raw <- cells[, .(paf_raw = sum(paf * deaths) / sum(deaths)), by = year]
adj <- cells[year == y0, .(key, w = deaths)][cells, on = "key"][, .(paf_adj = sum(w * paf) / sum(w)), by = year]
raw <- raw[adj, on = "year"]
PAF <- function(dd, pp) sum(dd$deaths * pp$paf[match(dd$key, pp$key)]) / sum(dd$deaths)
p0 <- cells[year == y0]; p1 <- cells[year == y1 & key %in% p0$key]
tot <- PAF(p1, p1) - PAF(p0, p0); comp <- PAF(p1, p0) - PAF(p0, p0); within <- PAF(p1, p1) - PAF(p1, p0)
t2 <- cells[cause_id == 587L]
adjT <- t2[year == y0, .(key, w = deaths)][t2, on = "key"][, .(paf_adj = sum(w * paf) / sum(w)), by = year]
rawT <- t2[, .(paf_raw = sum(paf * deaths) / sum(deaths)), by = year][adjT, on = "year"]
e <- sapply(C6, function(cid) lc(cid, "rr", x1) - lc(cid, "rr", x0)); names(e) <- CN[as.character(C6)]
wts <- p0[, .(w = sum(deaths)), by = cause_id]
e_agg <- sum(wts$w * e[CN[as.character(wts$cause_id)]]) / sum(wts$w)
e_agg5 <- { w5 <- wts[cause_id %in% C5]; sum(w5$w * e[CN[as.character(w5$cause_id)]]) / sum(w5$w) }
dobs <- log(1 / (1 - p1[, sum(paf * deaths) / sum(deaths)])) - log(1 / (1 - p0[, sum(paf * deaths) / sum(deaths)]))
wi <- p0[, .(key, cause_id, lrr0 = lrr)][p1[, .(key, lrr1 = lrr)], on = "key"]
wi[, `:=`(d = lrr1 - lrr0, cause = CN[as.character(cause_id)])]
wi <- p0[, .(key, dth = deaths)][wi, on = "key"]
byc <- wi[, .(n = .N, med_d = median(d), mean_d = mean(d), mean_d_w = sum(d * dth) / sum(dth),
               q05 = quantile(d, .05), q95 = quantile(d, .95), share_right = mean(d * e[cause] > 0)), by = cause]
byc[, exp_d := unname(e[cause])]
byc[, wrong_sign := !((exp_d < -1e-3 & med_d < 0) | (exp_d > 1e-3 & med_d > 0))]   # 与稿件口径一致：含 T2DM

## ================= Test B =================
invert_cd <- function(dd, col, warm, passes) {                # 与 R/41 同一算术路径：逐候选直接算 RSS（各组 k 跨年闭式）
  W <- rowsum(dd$deaths, dd$g); yl <- sort(unique(dd$year)); nt <- length(yl)
  yi <- match(dd$year, yl); ci <- match(dd$cause_id, C5)
  xt <- if (length(warm) == 1L) rep(as.numeric(warm), nt) else as.numeric(warm)
  for (grid in passes) {
    Lc <- t(sapply(C5, function(cid) lc(cid, col, grid)))[ci, , drop = FALSE]     # 格子 × 网格
    r <- dd$lrr - sapply(C5, function(cid) lc(cid, col, xt))[cbind(yi, ci)]      # 热启动取精确值（R/41 同）
    xi <- vapply(xt, function(v) which.min(abs(grid - v)), 0L)
    for (t in seq_len(nt)) {
      ii <- which(yi == t)
      sse <- vapply(seq_along(grid), function(k) { r2 <- r; r2[ii] <- dd$lrr[ii] - Lc[ii, k]
        S1 <- rowsum(dd$deaths * r2, dd$g); S2 <- rowsum(dd$deaths * r2 * r2, dd$g); sum(S2 - S1^2 / W) }, 0)
      k <- which.min(sse); r[ii] <- dd$lrr[ii] - Lc[ii, k]; xi[t] <- k
    }
    xt <- grid[xi]
  }
  setNames(xt, as.character(yl))
}
coarse <- seq(3, 120, by = 2); fine <- seq(2, 120, by = 0.5); passes <- list(coarse, fine, fine)
# —— 稳健反演（矩阵化；目标与 invert_cd 相同：Σ_g [S2 − S1²/W]，各组截距闭式）——
CURV <- lapply(c("rr", "rr_lo", "rr_hi"), function(col) lapply(C5, function(cid) { z <- cur[cause_id == cid]; list(x = z$x, y = log(z[[col]])) }))
names(CURV) <- c("rr", "rr_lo", "rr_hi")
lfast <- function(col, cid, xv) {                # 线性插值 log RR（同 lc()；定义域外取端点）
  z <- CURV[[col]][[match(cid, C5)]]; xv <- pmin(pmax(xv, z$x[1]), z$x[length(z$x)])
  i <- pmin(length(z$x) - 1L, pmax(1L, findInterval(xv, z$x)))
  z$y[i] + (xv - z$x[i]) * (z$y[i + 1L] - z$y[i]) / (z$x[i + 1L] - z$x[i]) }
setup_obj <- function(dd, col) {                 # 数据整理：组级常量与各年的指示矩阵
  yl <- sort(unique(dd$year)); yi <- match(dd$year, yl); ci <- match(dd$cause_id, C5)
  g <- match(dd$g, sort(unique(dd$g))); G <- max(g)
  ind <- matrix(0, nrow(dd), G); ind[cbind(seq_len(nrow(dd)), g)] <- 1
  d <- dd$deaths; lr <- dd$lrr
  list(dd = dd, col = col, yl = yl, nt = length(yl), yi = yi, ci = ci, ind = ind, W = as.numeric(crossprod(ind, d)),
       C1 = as.numeric(crossprod(ind, d * lr)), C2 = as.numeric(crossprod(ind, d * lr^2)))
}
rss_fast <- function(S, x) {                     # 目标函数值（x：各年暴露）
  Lm <- matrix(vapply(C5, function(cid) lfast(S$col, cid, x), numeric(S$nt)), nrow = S$nt)   # nt × 5
  r <- S$dd$lrr - Lm[cbind(S$yi, S$ci)]; d <- S$dd$deaths
  S1 <- as.numeric(crossprod(S$ind, d * r)); S2 <- as.numeric(crossprod(S$ind, d * r * r)); sum(S2 - S1^2 / S$W)
}
grid_arr <- function(S, grid) {                  # 对给定候选网格，各年一次算好 G × K 的组级矩阵
  Lc <- t(sapply(C5, function(cid) lfast(S$col, cid, grid)))            # 5 × K
  lapply(seq_len(S$nt), function(t) { ii <- which(S$yi == t); L <- Lc[S$ci[ii], , drop = FALSE]
    d <- S$dd$deaths[ii]; lr <- S$dd$lrr[ii]; I <- S$ind[ii, , drop = FALSE]
    list(M1 = crossprod(I, d * L), M2 = crossprod(I, d * lr * L), M3 = crossprod(I, d * L * L),
         CL1 = as.numeric(crossprod(I, d * lr)), CL2 = as.numeric(crossprod(I, d * lr * lr))) })
}
cd_fast <- function(S, warm, grids, max_sweeps = 200L) {   # 坐标下降；每个网格内迭代到坐标不再变
  xt <- if (length(warm) == 1L) rep(as.numeric(warm), S$nt) else as.numeric(warm)
  for (grid in grids) {
    A <- grid_arr(S, grid); sw <- 0L
    repeat {
      sw <- sw + 1L; x_old <- xt
      Lm <- matrix(vapply(C5, function(cid) lfast(S$col, cid, xt), numeric(S$nt)), nrow = S$nt)
      r <- S$dd$lrr - Lm[cbind(S$yi, S$ci)]; d <- S$dd$deaths
      A1 <- as.numeric(crossprod(S$ind, d * r)); A2 <- as.numeric(crossprod(S$ind, d * r * r))     # 当前路径下全组的 Σd·r、Σd·r²
      for (t in seq_len(S$nt)) {
        ii <- which(S$yi == t); I <- S$ind[ii, , drop = FALSE]
        O1 <- A1 - as.numeric(crossprod(I, d[ii] * r[ii])); O2 <- A2 - as.numeric(crossprod(I, d[ii] * r[ii]^2))   # 其他年份的贡献
        S1 <- O1 + A[[t]]$CL1 - A[[t]]$M1                       # G × K
        S2 <- O2 + A[[t]]$CL2 - 2 * A[[t]]$M2 + A[[t]]$M3
        xt[t] <- grid[which.min(colSums(S2 - S1^2 / S$W))]     # 除以 W 按行（组）回收
      }
      if (identical(xt, x_old) || sw >= max_sweeps) break
    }
  }
  xt
}
surf2 <- function(S, grid) {                     # 两年设计：grid × grid 精确枚举（行 = 第 1 年，列 = 第 2 年）
  K <- length(grid); Tot <- matrix(0, K, K)
  for (j in seq_along(C5)) {
    i0 <- which(S$yi == 1L & S$ci == j); i1 <- which(S$yi == 2L & S$ci == j); if (!length(i0)) next
    m1 <- match(S$dd$g[i0], S$dd$g[i1]); stopifnot(!anyNA(m1))
    Lg <- lfast(S$col, C5[j], grid)
    r0 <- outer(S$dd$lrr[i0], Lg, "-"); r1 <- outer(S$dd$lrr[i1][m1], Lg, "-")     # n0 × K、n1 × K
    d0 <- S$dd$deaths[i0]; d1 <- S$dd$deaths[i1][m1]
    for (k in seq_along(i0)) { w <- d0[k] + d1[k]
      Tot <- Tot + outer(d0[k] * r0[k, ]^2, d1[k] * r1[k, ]^2, "+") - outer(d0[k] * r0[k, ], d1[k] * r1[k, ], "+")^2 / w }
  }
  Tot
}
# 稳健反演：两年设计精确枚举；多年设计 = 多起点坐标下降 + 对数空间 L-BFGS-B（沿斜谷下降）交替。
# 不用 R/41 的"从 40 起步扫 3 轮"：逐坐标下降在斜谷里停在坐标意义下的极小（2026-12-05，R/73；六国残差为最优的 18–41 倍）。
invert_robust <- function(dd, col, warm, xoff = NULL, starts = c("warm", "flat15", "flat90", "official"), fixed0 = NULL) {
  S <- setup_obj(dd, col); nt <- S$nt; K <- length(fine)
  if (nt == 2L) {
    Tm <- surf2(S, fine)
    if (!is.null(fixed0)) { j0 <- which.min(abs(fine - fixed0)); Tm <- matrix(Tm[j0, ], nrow = 1L) }
    k <- which.min(Tm)
    x <- if (!is.null(fixed0)) c(fine[j0], fine[k]) else c(fine[(k - 1L) %% K + 1L], fine[(k - 1L) %/% K + 1L])
    return(list(x = as.numeric(x), rss = Tm[k], S = S))
  }
  best <- NULL; best_r <- Inf
  for (nm in starts) {
    s <- switch(nm, warm = if (length(warm) == 1L) rep(as.numeric(warm), nt) else as.numeric(warm), flat15 = rep(15, nt),
                flat90 = rep(90, nt), official = if (!is.null(xoff)) as.numeric(xoff))
    if (is.null(s)) next
    x <- cd_fast(S, s, list(coarse, fine))
    for (it in 1:6) {
      o <- optim(log(x), function(p) rss_fast(S, exp(p)), method = "L-BFGS-B", lower = log(0.5), upper = log(800),
                 control = list(factr = 1e3, maxit = 2000))
      xn <- as.numeric(exp(o$par)); r <- rss_fast(S, xn)
      if (r < best_r * (1 - 1e-10)) { best <- xn; best_r <- r }
      if (it >= 2 && r > rss_fast(S, x) * (1 - 1e-9)) break
      x <- xn
    }
  }
  list(x = as.numeric(best), rss = best_r, S = S)
}
RSS_SHARED_MIN <- RSS_SHARED_OFF <- RSS_TSS <- NA_real_
inv <- cells[cause_id %in% C5]; inv[, g := .GRP, by = .(cause_id, age_id, sex_id)]
# 条件反演：固定某一年的暴露（取官方值），优化其余年份。一个未知数（两年设计）或其余年份（多年设计），水平有锚、可识别。
cond_fit <- function(S, t, v, x_init) {
  if (S$nt == 2L) { Tm <- surf2(S, fine); j <- which.min(abs(fine - v)); z <- if (t == 1L) Tm[j, ] else Tm[, j]; k <- which.min(z)
    xs <- if (t == 1L) c(fine[j], fine[k]) else c(fine[k], fine[j]); return(list(x = xs, rss = z[k])) }
  o <- optim(log(x_init[-t]), function(p) { z <- numeric(S$nt); z[t] <- log(v); z[-t] <- p; rss_fast(S, exp(z)) }, method = "L-BFGS-B",
             lower = log(0.5), upper = log(800), control = list(factr = 1e3, maxit = 2000))
  list(x = append(as.numeric(exp(o$par)), v, after = t - 1L), rss = o$value)   # 完整路径（第 t 年 = v）
}
COND <- list(c1 = NULL, r1 = NA_real_, c0 = NULL, r0 = NA_real_)
sh <- NULL
B <- rbindlist(lapply(c("SHARED", CN[as.character(C5)]), function(nm) {
  dd <- if (nm == "SHARED") inv else inv[cause_id == as.integer(names(CN)[CN == nm])]
  dd <- copy(dd)[, g := .GRP, by = .(cause_id, age_id, sex_id)]
  xoff <- pm$official
  if (legacy) {
    m <- invert_cd(dd, "rr", 40, passes)
    lo <- invert_cd(dd, "rr_lo", m, list(fine, fine)); hi <- invert_cd(dd, "rr_hi", m, list(fine, fine)); rs <- NA_real_
    if (nm == "SHARED") { RSS_SHARED_OFF <<- rss_fast(setup_obj(dd, "rr"), as.numeric(xoff)); RSS_TSS <<- rss_fast(setup_obj(dd, "rr"), rep(0, length(yrs))) }
  } else if (nm == "SHARED") {
    f <- invert_robust(dd, "rr", 40, xoff); m <- f$x; rs <- f$rss
    lo <- invert_robust(dd, "rr_lo", m, xoff, starts = "warm")$x; hi <- invert_robust(dd, "rr_hi", m, xoff, starts = "warm")$x
    sh <<- list(m = m, lo = lo, hi = hi)
    RSS_SHARED_MIN <<- rs; RSS_SHARED_OFF <<- rss_fast(f$S, as.numeric(xoff)); RSS_TSS <<- rss_fast(f$S, rep(0, length(yrs)))
    k0 <- match(y0, yrs); k1 <- match(y1, yrs)
    g1 <- cond_fit(f$S, k0, xoff[k0], m); g0 <- cond_fit(f$S, k1, xoff[k1], m)        # 固定 y0 反演 y1；固定 y1 反演 y0
    COND <<- list(c1 = g1$x, r1 = g1$rss, c0 = g0$x, r0 = g0$rss)
  } else if (length(yrs) == 2L) {                # 单病因 + 两年：一个方程两个未知数，水平不可识别 → 固定在该曲线 SHARED 解的第 1 年水平，只反演第 2 年
    m <- invert_robust(dd, "rr", 40, xoff, fixed0 = sh$m[1])$x
    lo <- invert_robust(dd, "rr_lo", 40, xoff, fixed0 = sh$lo[1])$x; hi <- invert_robust(dd, "rr_hi", 40, xoff, fixed0 = sh$hi[1])$x; rs <- NA_real_
  } else {
    f <- invert_robust(dd, "rr", 40, xoff); m <- f$x; rs <- f$rss
    lo <- invert_robust(dd, "rr_lo", m, xoff, starts = c("warm", "flat15", "flat90", "official"))$x
    hi <- invert_robust(dd, "rr_hi", m, xoff, starts = c("warm", "flat15", "flat90", "official"))$x
  }
  rbind(data.table(label = nm, year = yrs, curve = "mean", x = as.numeric(m)),
        data.table(label = nm, year = yrs, curve = "rr_lo", x = as.numeric(lo)),
        data.table(label = nm, year = yrs, curve = "rr_hi", x = as.numeric(hi)))
}))
band <- dcast(B, label + year ~ curve, value.var = "x")
band[, `:=`(b_lo = pmin(rr_lo, rr_hi), b_hi = pmax(rr_lo, rr_hi))]
band <- pm[band, on = "year"]
band[, `:=`(outside = official < b_lo | official > b_hi, dist_out = fifelse(official < b_lo, official - b_lo, fifelse(official > b_hi, official - b_hi, 0)))]
at <- function(lab, v, y) band[label == lab & year == y][[v]]
outs <- function(lab, since) { z <- band[label == lab & year >= since]; c(n = nrow(z), out = sum(z$outside), mad = mean(abs(z$dist_out))) }

## ================= Test C =================
fl19 <- list.files("data_raw/gbd2019_pm_risk", pattern = "^IHME_GBD_2019_PM_RISK_SUMM_.*[.]CSV$", full.names = TRUE)
read19 <- function(f, col) {
  z <- fread(f); base <- tolower(sub("^.*SUMM_", "", basename(f))); base <- sub("_y2021.*$", "", base); parts <- strsplit(base, "_")[[1]]
  age <- suppressWarnings(as.integer(parts[length(parts)])); c19k <- if (is.na(age)) base else paste(parts[-length(parts)], collapse = "_")
  CMAP <- c(cvd_ihd = 493L, cvd_stroke = 494L, resp_copd = 509L, neo_lung = 426L)
  if (!(c19k %in% names(CMAP))) return(NULL)
  data.table(cause_id = CMAP[[c19k]], agebin = if (is.na(age)) -1L else age, x = z$exposure_spline, lrr = log(z[[col]]))
}
r19 <- rbindlist(lapply(fl19, read19, col = "mean")); r19l <- rbindlist(lapply(fl19, read19, col = "lower")); r19h <- rbindlist(lapply(fl19, read19, col = "upper"))
c19 <- copy(cells)[cause_id %in% c(493L, 494L, 509L, 426L)]
c19[, a0 := as.integer(sub("^([0-9]+).*$", "\\1", age))]; c19 <- c19[!is.na(a0) & a0 >= 25]
c19[, agebin := fifelse(cause_id %in% c(493L, 494L), pmin(95L, pmax(25L, a0 - (a0 %% 5L))), -1L)]
c19[, grp := .GRP, by = .(cause_id, agebin)]
GRc <- seq(3, 120, by = 0.5); Kc <- unique(c19[, .(grp, cause_id, agebin)])
bL <- function(tab) { m <- matrix(NA_real_, max(Kc$grp), length(GRc))
  for (i in seq_len(nrow(Kc))) { z <- tab[cause_id == Kc$cause_id[i] & agebin == Kc$agebin[i]]; m[Kc$grp[i], ] <- approx(z$x, z$lrr, xout = GRc, rule = 2)$y }; m }
Lm <- bL(r19); Ll <- bL(r19l); Lh <- bL(r19h)
kf <- function(L, t) { ii <- which(c19$year == t & c19$cause_id %in% c(493L, 494L)); GRc[which.min(colSums((L[c19$grp[ii], , drop = FALSE] - c19$lrr[ii])^2))] }
kap <- 0
for (it in 1:40) {
  xk <- vapply(yrs, function(t) { ii <- which(c19$year == t); GRc[which.min(colSums((Lm[c19$grp[ii], , drop = FALSE] - c19$lrr[ii] - kap)^2))] }, 0)
  kn <- mean(c19$lrr - Lm[cbind(c19$grp, match(xk[match(c19$year, yrs)], GRc))])
  if (abs(kn - kap) < 1e-6) break; kap <- kn
}
C <- data.table(year = yrs, kf_mean = vapply(yrs, function(t) kf(Lm, t), 0), kf_lo = vapply(yrs, function(t) kf(Ll, t), 0),
                kf_hi = vapply(yrs, function(t) kf(Lh, t), 0), kappa = unname(xk))
C <- pm[C, on = "year"]; C[, kf_out := official < pmin(kf_lo, kf_hi) | official > pmax(kf_lo, kf_hi)]

## ================= 输出 =================
S <- band[label == "SHARED", .(year, official, inv23 = mean, b_lo, b_hi, outside)]
S <- C[S, on = "year"][order(year)]
fwrite(S, file.path(a[2], sprintf("audit_series_%d.csv", loc)))
fwrite(band, file.path(a[2], sprintf("audit_band_by_cause_%d.csv", loc)))
fwrite(raw, file.path(a[2], sprintf("paf_series_%d.csv", loc)))
fwrite(rawT, file.path(a[2], sprintf("paf_t2dm_series_%d.csv", loc)))
byc[, `:=`(location_id = loc, location = lname)]; fwrite(byc, file.path(a[2], sprintf("within_stratum_%d.csv", loc)))
o13 <- outs("SHARED", y0); o11 <- outs("SHARED", 2011); ok <- C[year >= 2011, .(n = .N, out = sum(kf_out))]
sm <- data.table(location_id = loc, location = lname, n_years = Ty, years = paste(yrs, collapse = ","),
  x0 = x0, x1 = x1, dx_official = x1 - x0, slope_official = (x1 - x0) / (y1 - y0),
  paf0_raw = raw[year == y0]$paf_raw, paf1_raw = raw[year == y1]$paf_raw, paf1_adj = raw[year == y1]$paf_adj,
  dpaf = tot, dpaf_comp = comp, dpaf_within = within, rreff0 = 1 / (1 - raw[year == y0]$paf_raw), rreff1 = 1 / (1 - raw[year == y1]$paf_raw),
  dlnrr_obs = dobs, dlnrr_exp6 = e_agg, dlnrr_exp5 = e_agg5, response_ratio = dobs / e_agg,
  within_median = median(wi$d), n_wrong_sign = sum(byc$wrong_sign, na.rm = TRUE),
  paf0_t2dm = rawT[year == y0]$paf_raw, paf1_t2dm = rawT[year == y1]$paf_raw, paf1_t2dm_adj = rawT[year == y1]$paf_adj,
  inv0_shared = at("SHARED", "mean", y0), inv1_shared = at("SHARED", "mean", y1),
  slope_inv = (at("SHARED", "mean", y1) - at("SHARED", "mean", y0)) / (y1 - y0),
  slope_lo = (at("SHARED", "b_lo", y1) - at("SHARED", "b_lo", y0)) / (y1 - y0),
  slope_hi = (at("SHARED", "b_hi", y1) - at("SHARED", "b_hi", y0)) / (y1 - y0),
  out_n_y0 = o13["n"], out_y0 = o13["out"], mad_out_y0 = o13["mad"], out_n_2011 = o11["n"], out_2011 = o11["out"],
  kf0 = C[year == y0]$kf_mean, kf1 = C[year == y1]$kf_mean, slope_kfree = (C[year == y1]$kf_mean - C[year == y0]$kf_mean) / (y1 - y0),
  kappa_mult = exp(kap), kf_out_2011 = ok$out, kf_n_2011 = ok$n,
  exp_dlrr_ihd = e["IHD"], exp_dlrr_stroke = e["Stroke"], exp_dlrr_copd = e["COPD"], exp_dlrr_lc = e["Lung cancer"], exp_dlrr_lri = e["LRI"])
sm[, mean_abs_exp5 := mean(abs(c(exp_dlrr_ihd, exp_dlrr_stroke, exp_dlrr_copd, exp_dlrr_lc, exp_dlrr_lri)))]
sm[, `:=`(rss_shared_min = RSS_SHARED_MIN, rss_shared_official = RSS_SHARED_OFF, tss_shared = RSS_TSS,
          fvu_min = RSS_SHARED_MIN / RSS_TSS, fvu_official = RSS_SHARED_OFF / RSS_TSS,          # 未解释方差比例：最优路径 / 官方路径
          rss_official_over_min = RSS_SHARED_OFF / RSS_SHARED_MIN)]
# 条件反演端点：固定 y0（官方）时的隐含 y1；固定 y1（官方）时的隐含 y0
kk0 <- match(y0, yrs); kk1 <- match(y1, yrs)
sm[, `:=`(inv_y1_given_off_y0 = COND$c1[kk1], fvu_y1_given_off_y0 = COND$r1 / RSS_TSS,
          inv_y0_given_off_y1 = COND$c0[kk0], fvu_y0_given_off_y1 = COND$r0 / RSS_TSS)]
sm[, lrr_shrink_inv := { z <- band[label == "SHARED"]; log(lc(493L, "rr", z[year == y1]$mean) / lc(493L, "rr", z[year == y0]$mean)) }]
fwrite(sm, file.path(a[2], sprintf("audit_summary_%d.csv", loc)))
cat("==", lname, sprintf("(location %d) | years %s ==", loc, paste(yrs, collapse = ",")), "\n")
print(round(t(as.matrix(sm[, .(x0, x1, slope_official, paf0_raw, paf1_raw, paf1_adj, dpaf, dpaf_comp, dpaf_within, rreff0, rreff1, dlnrr_obs, dlnrr_exp6, response_ratio, within_median, n_wrong_sign,
  inv0_shared, inv1_shared, slope_inv, slope_lo, slope_hi, out_y0, out_n_y0, out_2011, out_n_2011, kf0, kf1, slope_kfree, kappa_mult, kf_out_2011, mean_abs_exp5)])), 4))
print(byc[, .(cause, n, med_d = round(med_d, 4), exp_d = round(exp_d, 4), wrong_sign)])
