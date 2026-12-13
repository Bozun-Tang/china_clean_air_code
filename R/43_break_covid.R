# 43_break_covid.R —— E：(1) 暴露序列 2013 断点的正式检验（分段线性/断点扫描，GBD 与卫星两产品）
#                    (2) COVID 防御小节数据：死亡数 vs 死亡率 vs PAF 轨迹（2017-2023 稳健性）
# 用法: Rscript R/43_break_covid.R <expo_gbd_csv> <expo_sat_csv> <cells_csv> <out_dir>

suppressPackageStartupMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 4) stop("usage: Rscript R/43_break_covid.R <expo_gbd> <expo_sat> <cells> <out_dir>")
dir.create(a[4], recursive = TRUE, showWarnings = FALSE)
gbd <- fread(a[1]); sat <- fread(a[2]); cells <- fread(a[3])

# ---- (1) 断点检验：单断点/双断点分段线性，BIC 选模，断点年扫描 ----
# 模型 pm ~ year + Σ_k (year - tau_k)+ ；分段斜率 = β_year + Σ_{j<=k} β_hinge,j
seg_fit <- function(dt, taus) {
  y <- dt$pm; t <- dt$year
  H <- do.call(cbind, lapply(taus, function(tau) pmax(t - tau, 0)))
  d <- as.data.table(cbind(y = y, t = t, H)); names(d) <- c("y", "t", paste0("h", seq_along(taus)))
  fit <- lm(y ~ ., d); n <- nrow(d); rss <- sum(resid(fit)^2)
  list(fit = fit, rss = rss, bic = n * log(rss / n) + (2 + length(taus) + 1) * log(n), taus = taus)
}
seg_slopes <- function(f, taus) {
  cf <- coef(f); v <- vcov(f)
  segs <- c("s1_pre_tau1", if (length(taus) >= 2) c("s2_tau1_tau2", "s3_post_tau2") else "s2_post_tau1")
  rows <- vector("list", length(segs))
  for (k in seq_along(segs)) {
    L <- c(t = 1, rep(0, length(taus))); if (k > 1) L[1 + 1:(k - 1)] <- 1
    est <- sum(L * cf[match(c("t", paste0("h", seq_along(taus))), names(cf))], na.rm = TRUE)
    idx <- 1 + (1:(1 + length(taus)))                     # vcov 行：t, h1, ...（跳过截距）
    se <- sqrt(as.numeric(t(L) %*% v[idx, idx, drop = FALSE] %*% L))
    rows[[k]] <- data.table(segment = segs[k], slope = est, se = se)
  }
  rbindlist(rows)[, `:=`(lo = slope - 1.96 * se, hi = slope + 1.96 * se)]
}
scan_seg <- function(dt, cand1, cand2 = NULL) {
  one <- rbindlist(lapply(cand1, function(tau) { f <- seg_fit(dt, tau)
      data.table(model = "1-break", tau1 = tau, tau2 = NA_integer_, rss = f$rss, bic = f$bic) }))
  if (!is.null(cand2)) {
    g <- as.data.table(expand.grid(t1 = cand1, t2 = cand2)); g <- g[t2 > t1 + 3]
    two <- rbindlist(lapply(seq_len(nrow(g)), function(i) { f <- seg_fit(dt, c(g$t1[i], g$t2[i]))
      data.table(model = "2-break", tau1 = g$t1[i], tau2 = g$t2[i], rss = f$rss, bic = f$bic) }))
    one <- rbind(one, two)
  }
  one[order(bic)]
}
res <- list()
for (nm in c("GBD", "Satellite")) {
  dt <- if (nm == "GBD") gbd[, .(year, pm)] else sat[year >= 1998, .(year, pm)]
  c1 <- if (nm == "GBD") 1995:2020 else 2002:2020
  c2 <- if (nm == "GBD") seq(1995, 2020, 2) else seq(2002, 2020, 2)
  sc <- scan_seg(dt, c1, c2)
  b1 <- sc[model == "1-break"][1]; b2 <- sc[model == "2-break"][1]
  cat(sprintf("\n== %s 序列（%d-%d）==\n", nm, min(dt$year), max(dt$year)))
  cat(sprintf("最优单断点: %d (BIC %.1f) | 最优双断点: %d+%d (BIC %.1f) → %s\n",
              b1$tau1, b1$bic, b2$tau1, b2$tau2, b2$bic, ifelse(b2$bic < b1$bic - 2, "双断点胜出", "单断点足够")))
  cat("单断点分段斜率（µg/m³/年，95% CI）：\n")
  print(seg_slopes(seg_fit(dt, b1$tau1)$fit, b1$tau1)[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)])
  res[[nm]] <- list(scan = sc, best1 = b1, best2 = b2)
  fwrite(sc, file.path(a[4], sprintf("breakpoint_scan_%s.csv", tolower(nm))))
}

# ---- (2) COVID 防御：死亡数 vs 死亡率 vs PAF（hold_2013 的观测列与情景无关）----
z <- cells[scenario == "hold_2013" & year >= 2015]
def <- z[, .(deaths = sum(deaths), attr = sum(attr), pop = sum(pop)), by = year][
  , `:=`(rate = deaths / pop * 1e5, paf = attr / deaths)][order(year)]
# 从主结果表带 avoided（按年匹配）
pt <- fread("output/burden_national_gbdexpo/table_point_by_cause.csv")[scenario == "hold_2013" & cause == "TOTAL"]
def[pt, on = .(year), avoided := i.avoided][, avoided_per_100k := avoided / pop * 1e5]
fwrite(def, file.path(a[4], "table_covid_defense.csv"))
cat("\n== COVID 防御表（2015-2023）：死亡数波动 vs 率与 PAF 的平滑性 ==\n")
print(def[, .(year, deaths_wan = round(deaths / 1e4, 1), rate = round(rate, 1), paf = round(paf, 3),
              avoided_wan = round(avoided / 1e4, 1), av_per100k = round(avoided_per_100k, 1))])
