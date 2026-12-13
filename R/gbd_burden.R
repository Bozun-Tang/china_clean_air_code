# gbd_burden.R —— 负担差法计算引擎（纯函数；输入是整理好的“格子”表与 RR 曲线表，不依赖 GBD 导出格式）
# 记号：一个“格子” = 地点 × 年份 × 年龄组 × 性别 × 病因。C_obs 为实际年均暴露，C0 为情景暴露（µg/m³）。
#   PAF(x) = 1 − 1/RR(x)
#   情景 PAF，锚定到 GBD 自己的归因负担（即方案 7.4 的 B0 = Bobs × RR(C0) / RR(Cobs) 写成 PAF 形式）：
#       PAF0 = 1 − (1 − PAF_obs) × RR(C_obs) / RR(C0)
#   避免死亡 = 死亡数 × (PAF0 − PAF_obs)；不锚定的“纯曲线”版本用 PAF_obs = 1 − 1/RR(C_obs)。
# 不确定度：只有点估计和 95% UI 时，用对数正态分布近似（均值 = 点估计，区间宽度定 σ）；
#   RR 曲线的抽样让同一条曲线在所有地点、年份共用一个随机数；同一次抽样内完成全部加总（方案 7.7）。

suppressPackageStartupMessages({ library(data.table); library(Matrix) })
Q97 <- qnorm(0.975)

paf <- function(rr) 1 - 1 / rr
paf_anchor <- function(paf_obs, rr_obs, rr_cf) 1 - (1 - paf_obs) * rr_obs / rr_cf

# ---- 1. 曲线表 → 等间隔暴露网格上的矩阵（行 = 暴露，列 = 病因 × 年龄 × 性别；第 1 列恒为 1，留给没有曲线的格子） ----
# curve: (cause_id, age_id, sex_id, x, rr, rr_lo, rr_hi)；x 可不等距。超出原表范围的暴露按端点值平推（不外推上升）。
build_curve <- function(curve, step = 0.5, xmax = 300) {
  stopifnot(all(c("cause_id", "age_id", "sex_id", "x", "rr") %in% names(curve)))
  curve <- as.data.table(copy(curve))
  for (cc in c("rr_lo", "rr_hi")) if (!cc %in% names(curve)) curve[[cc]] <- curve$rr
  key <- unique(curve[, .(cause_id, age_id, sex_id)]); key[, col := .I + 1L]
  grid <- seq(0, xmax, by = step); n <- length(grid)
  fill <- function(v) {
    m <- matrix(1, n, nrow(key) + 1L)
    for (j in seq_len(nrow(key))) {
      ck <- curve[key[j], on = .(cause_id, age_id, sex_id)][order(x)]
      m[, j + 1L] <- if (nrow(ck) == 1L) ck[[v]][1] else approx(ck$x, ck[[v]], xout = grid, rule = 2)$y
    }
    m
  }
  list(grid = grid, step = step, key = key, xmax = xmax, max_x = curve[, .(max_x = max(x)), by = .(cause_id, age_id, sex_id)],
       mean = fill("rr"), lo = fill("rr_lo"), hi = fill("rr_hi"))
}

# 每个格子对应的曲线列（没有曲线 → 1）。注意：i 表必须显式构造，否则 data.table 会把 cause_id 等解析成 C$key 自己的列。
curve_col <- function(C, cid, aid, sid) {
  i <- data.table(cause_id = cid, age_id = aid, sex_id = sid)
  col <- C$key[i, on = .(cause_id, age_id, sex_id), col]; col[is.na(col)] <- 1L; as.integer(col)
}

# 暴露 → RR（在相邻两个网格点之间按对数线性插值）。x 可以是向量，也可以是“格子 × 抽样”的矩阵。
# logsd = TRUE 时返回曲线自身的对数标准差：(log(rr_hi) − log(rr_lo)) / (2 × 1.96)
rr_lookup <- function(C, col, x, which = "mean", logsd = FALSE) {
  M <- C[[which]]; mat <- is.matrix(x); nc <- length(col)
  if (mat && nrow(x) != nc) stop("nrow(x) must equal length(col)")
  pos <- pmin(pmax(as.numeric(x), C$grid[1]), max(C$grid)) / C$step + 1
  i0 <- pmin(floor(pos), length(C$grid) - 1L); w <- pos - i0
  cm <- if (mat) matrix(col, nc, ncol(x)) else col
  if (logsd) {
    g <- function(ii) log(C$hi[cbind(ii, as.vector(cm))]) - log(C$lo[cbind(ii, as.vector(cm))])
    v <- (g(as.vector(i0)) * (1 - w) + g(as.vector(i0) + 1L) * w) / (2 * Q97)
  } else {
    g <- function(ii) log(M[cbind(ii, as.vector(cm))])
    v <- exp(g(as.vector(i0)) * (1 - w) + g(as.vector(i0) + 1L) * w)
  }
  if (mat) matrix(v, nc, ncol(x)) else v
}

# 超出曲线表最大暴露的格子数（平推处理过的，需要报告）
n_beyond_curve <- function(C, cid, aid, sid, x) {
  i <- data.table(cause_id = cid, age_id = aid, sex_id = sid)
  mx <- C$max_x[i, on = .(cause_id, age_id, sex_id), max_x]
  sum(!is.na(mx) & x > mx)
}

# ---- 2. 点估计 ----
avoided_point <- function(cells, C, mode = c("anchored", "curve"), x_obs = "x_obs", x_cf = "x_cf") {
  mode <- match.arg(mode)
  col <- curve_col(C, cells$cause_id, cells$age_id, cells$sex_id)
  rr_obs <- rr_lookup(C, col, cells[[x_obs]]); rr_cf <- rr_lookup(C, col, cells[[x_cf]])
  paf_o <- if (mode == "anchored") cells$paf_obs else paf(rr_obs)
  paf_0 <- if (mode == "anchored") paf_anchor(paf_o, rr_obs, rr_cf) else paf(rr_cf)
  list(rr_obs = rr_obs, rr_cf = rr_cf, paf_obs = paf_o, paf_cf = paf_0, avoided = cells$deaths * (paf_0 - paf_o),
       beyond = n_beyond_curve(C, cells$cause_id, cells$age_id, cells$sex_id, cells[[x_cf]]))
}

# ---- 3. 归因死亡变化的对称分解：A = Σ 人数 × 死亡率 × PAF；三个因素依次替换，对全部 6 种次序取平均 ----
decomp3 <- function(p0, m0, f0, p1, m1, f1) {
  f <- function(P, M, F) sum(P * M * F)
  lo <- list(p0, m0, f0); hi <- list(p1, m1, f1); eff <- numeric(3)
  perms <- list(c(1, 2, 3), c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), c(3, 2, 1))
  for (pm in perms) { cur <- lo; for (j in pm) { nxt <- cur; nxt[[j]] <- hi[[j]]; eff[j] <- eff[j] + (f(nxt[[1]], nxt[[2]], nxt[[3]]) - f(cur[[1]], cur[[2]], cur[[3]])) / length(perms); cur <- nxt } }
  list(total = f(p1, m1, f1) - f(p0, m0, f0), population = eff[1], rate = eff[2], paf = eff[3])
}

# ---- 4. 由点估计与 95% UI 拟合对数正态分布（均值 = 点估计）；缺 UI 的格子 σ = NA，由调用者补 ----
fit_lognorm <- function(v, lo, hi) {
  v <- as.numeric(v); lo <- as.numeric(lo); hi <- as.numeric(hi)
  ok <- is.finite(v) & is.finite(lo) & is.finite(hi) & lo > 0 & hi > lo & v > 0 & lo <= v & v <= hi
  sigma <- rep(NA_real_, length(v)); sigma[ok] <- (log(hi[ok]) - log(lo[ok])) / (2 * Q97)
  sigma[!is.na(v) & v <= 0] <- 0                                     # 零值的格子：没有可加的不确定度
  list(mu = log(pmax(v, 0)) - sigma^2 / 2, sigma = sigma, ok = ok)
}
# 缺失或不可用的 σ：用同一病因内其他格子的中位 σ 补齐（同病因的相对不确定度通常相近）
fill_sigma <- function(sigma, cause_id) {
  d <- data.table(cause_id = cause_id, s = sigma)
  med <- d[is.finite(s), .(m = median(s)), by = cause_id]
  d <- merge(d, med, by = "cause_id", all.x = TRUE, sort = FALSE)
  s <- d$s; s[!is.finite(s)] <- d$m[!is.finite(d$s)]; s[!is.finite(s)] <- 0; as.numeric(s)
}
# 拟合分布的 2.5 / 97.5 分位相对给定区间的比值（诊断近似好不好；1 = 完全吻合）
fit_lognorm_check <- function(fit, lo, hi) data.table(lo_ratio = exp(fit$mu - Q97 * fit$sigma) / as.numeric(lo), hi_ratio = exp(fit$mu + Q97 * fit$sigma) / as.numeric(hi))

# ---- 5. 暴露的滞后均值：第 t 年的“累计暴露” = 第 t−L+1 … t 年的均值（序列内前 L−1 年为 NA） ----
lag_mean <- function(x, L) as.numeric(stats::filter(x, rep(1 / L, L), sides = 1))

# ---- 6. 联合模拟 ----
# cells 至少有：cause_id, age_id, sex_id, deaths[, deaths_lo, deaths_hi], x_obs, x_cf, grp（汇总组编号），锚定模式另需 paf_obs
#   可选：x_obs_lo, x_obs_hi（实际暴露的 UI）、x_cf_se（情景暴露的标准误）、cl（地点 × 病因 的组号，用于 rho 相关抽样）
# 不确定度来源：死亡数（逐格子）、RR 曲线（每条曲线一个随机数，所有地点年份共用）、暴露（逐格子）。
#   GBD 归因负担自身的不确定度不单独抽：它与死亡数的不确定度高度相关，单独抽会重复计算；
#   它经同一个锚定公式由 RR 与暴露的抽样传入：PAF_obs^s = 1 − (1 − PAF_obs) × RR(C_obs) / RR^s(C_obs^s)
# 返回：组 × 抽样 的避免死亡矩阵（每组在每次抽样内先把各格子加总）。
sim_avoided <- function(cells, C, mode = c("anchored", "curve"), S = 2000L, seed = 20261204L, chunk = 100L,
                        rho_deaths = 0, draw_exposure = TRUE, use_rr_ui = TRUE, draw_deaths = TRUE,
                        persistent_exposure = FALSE) {
  mode <- match.arg(mode); set.seed(seed)
  if (mode == "anchored" && !"paf_obs" %in% names(cells)) stop("anchored mode needs paf_obs", call. = FALSE)
  n <- nrow(cells); G <- max(cells$grp)
  col <- curve_col(C, cells$cause_id, cells$age_id, cells$sex_id)
  ucol <- sort(unique(col)); ucol_idx <- match(col, ucol); nU <- length(ucol)
  chunk <- as.integer(min(chunk, max(20, floor(2e6 / n))))
  rr_o0 <- rr_lookup(C, col, cells$x_obs)                                      # 点估计曲线上的 RR：锚定的基准
  zero_d <- !(cells$deaths > 0)
  fd <- fit_lognorm(cells$deaths, cells$deaths_lo, cells$deaths_hi); s_d <- if (draw_deaths) fill_sigma(fd$sigma, cells$cause_id) else rep(0, n)
  sx_o <- if (draw_exposure && all(c("x_obs_lo", "x_obs_hi") %in% names(cells))) (cells$x_obs_hi - cells$x_obs_lo) / (2 * Q97) else rep(0, n)
  sx_c <- if (draw_exposure && "x_cf_se" %in% names(cells)) cells$x_cf_se else rep(0, n)
  sx_o[!is.finite(sx_o)] <- 0; sx_c[!is.finite(sx_c)] <- 0
  cl <- if ("cl" %in% names(cells) && rho_deaths > 0) as.integer(factor(cells$cl)) else NULL
  # persistent_exposure=TRUE：暴露测量误差按格子（cause×age×sex）跨年份共用同一随机数（obs 与 cf 同源），
  #   代表"产品级持久暴露偏差"（如 GBD 暴露水平整体偏高）——与默认的逐年独立误差相对照
  cid <- if (persistent_exposure) as.integer(factor(paste(cells$cause_id, cells$age_id, cells$sex_id))) else NULL
  zmix <- function(nm, rho, cl) { z <- matrix(rnorm(n * nm), n, nm); if (rho > 0 && !is.null(cl)) { zc <- matrix(rnorm(max(cl) * nm), max(cl), nm); z <- sqrt(1 - rho) * z + sqrt(rho) * zc[cl, , drop = FALSE] }; z }
  paf0 <- if (mode == "anchored") pmin(pmax(cells$paf_obs, 0), 1 - 1e-9) else NULL
  Smat <- sparseMatrix(i = seq_len(n), j = cells$grp, x = 1, dims = c(n, G))
  out <- matrix(0, G, S)
  for (s0 in seq(1L, S, by = chunk)) {
    nm <- min(chunk, S - s0 + 1L)
    D <- exp(fd$mu + s_d * zmix(nm, rho_deaths, cl)); D[zero_d, ] <- 0
    if (persistent_exposure) {
      zpe <- matrix(rnorm(max(cid) * nm), max(cid), nm)[cid, , drop = FALSE]
      Xo <- cells$x_obs + sx_o * zpe; Xc <- cells$x_cf + sx_c * zpe
    } else {
      Xo <- cells$x_obs + sx_o * matrix(rnorm(n * nm), n, nm); Xc <- cells$x_cf + sx_c * matrix(rnorm(n * nm), n, nm)
    }
    zU <- matrix(rnorm(nU * nm), nU, nm)[ucol_idx, , drop = FALSE]          # 同一条曲线共用一个随机数
    lrr_o <- log(rr_lookup(C, col, Xo)); lrr_c <- log(rr_lookup(C, col, Xc))
    if (use_rr_ui) { lrr_o <- lrr_o + zU * rr_lookup(C, col, Xo, logsd = TRUE); lrr_c <- lrr_c + zU * rr_lookup(C, col, Xc, logsd = TRUE) }
    paf_o <- if (mode == "anchored") paf_anchor(paf0, rr_o0, exp(lrr_o)) else paf(exp(lrr_o))
    Av <- D * (paf_anchor(paf_o, exp(lrr_o), exp(lrr_c)) - paf_o)
    out[, s0:(s0 + nm - 1L)] <- as.matrix(t(Smat) %*% Av)
  }
  out
}

# 抽样结果汇总：点估计（确定性计算）+ 抽样均值、中位数和 95% 不确定区间
summarise_draws <- function(point, draws) {
  q <- t(apply(draws, 1, stats::quantile, probs = c(0.025, 0.5, 0.975), na.rm = TRUE, names = FALSE))
  data.table(value = as.numeric(point), sim_mean = rowMeans(draws), sim_median = q[, 2], lower = q[, 1], upper = q[, 3])
}

# ---- 7. 由 YLL 与死亡数推出 GBD 标准预期寿命（同一年龄组在各地点、年份、病因间应相同） ----
le_from_gbd <- function(yll, deaths) as.numeric(yll) / as.numeric(deaths)
