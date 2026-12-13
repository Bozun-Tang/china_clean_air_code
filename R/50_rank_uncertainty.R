# 50_rank_uncertainty.R —— 补4：204 国排名的不确定性
# (1) Monte Carlo：P(中国绝对降幅第一)，各国年 UI→正态抽样（独立近似=保守，高估方差）
# (2) 相对降幅（log 比）下中国排名； (3) 中国 pre-2013 最优十年的不确定性；(4) 卫星源全样本排名另见 R/51
# 用法: Rscript R/50_rank_uncertainty.R <pm_summary_csv> <level3_csv> <out_csv> [B=10000]

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
B <- if (length(a) >= 4) as.integer(a[4]) else 10000L
pm <- fread(a[1]); h <- fread(a[2])
d <- pm[location_id %in% h$location_id & year_id %in% c(2013, 2023)]
w <- dcast(d, location_id ~ year_id, value.var = c("mean", "lower", "upper"))
# dcast 列序为 value_var × 年：mean_2013, mean_2023, lower_2013, lower_2022... 显式按名映射
setnames(w, c("location_id", "m13", "m23", "l13", "l23", "u13", "u23"))
w <- h[w, on = "location_id"]
set.seed(20261204)
w[, `:=`(s13 = (u13 - l13) / 3.92, s23 = (u23 - l23) / 3.92)]
w[, sd_d := sqrt(s13^2 + s23^2)]
cn <- w[location_id == 6]; oth <- w[location_id != 6]
# (1) 绝对降幅
set.seed(20261204)
dcn <- rnorm(B, cn$m23 - cn$m13, cn$sd_d)                       # 中国 B 次
D_ot <- t(sapply(seq_len(nrow(oth)), function(i) rnorm(B, oth$m23[i] - oth$m13[i], oth$sd_d[i])))
p_abs <- mean(colSums(D_ot > rep(dcn, each = nrow(D_ot))) == nrow(D_ot))
# (2) 相对降幅（delta 法，忽略同年内相关→保守）
w[, `:=`(r = log(m23) - log(m13), sdr = sqrt((s13 / m13)^2 + (s23 / m23)^2))]
cnr <- w[location_id == 6]; othr <- w[location_id != 6][order(-r)]
rcn <- rnorm(B, cnr$r, cnr$sdr)
R_ot <- t(sapply(seq_len(nrow(othr)), function(i) rnorm(B, othr$r[i], othr$sdr[i])))
p_rel <- mean(colSums(R_ot > rep(rcn, each = nrow(R_ot))) == nrow(R_ot))
rel_pt_rank <- which(order(w$r) == which(w$location_id == 6L))
# (3) 中国 pre-2013 最优十年（1990-2012 起点，窗终 ≤2013）
cw <- pm[location_id == 6L]
mx <- dcast(cw, location_id ~ year_id, value.var = "mean")[, -(1)][, sapply(.SD, function(v) v[1])]
mn <- dcast(cw, location_id ~ year_id, value.var = "lower")[, -(1)][, sapply(.SD, function(v) v[1])]
up <- dcast(cw, location_id ~ year_id, value.var = "upper")[, -(1)][, sapply(.SD, function(v) v[1])]
yrs <- sort(unique(cw$year_id))
best <- data.table(start = yrs[yrs <= 2003])
best[, pt := sapply(start, function(y) (mx[as.character(y + 10)] - mx[as.character(y)]) / 10)]
setorder(best, pt)
out <- data.table(
  metric = c("P(China rank 1, absolute decline)", "P(China rank 1, relative decline)",
             "China relative point rank", "best pre-2013 decade start", "best decade slope (point)"),
  value = c(p_abs, p_rel, rel_pt_rank, best$start[1], sprintf("%.2f", best$pt[1]))
)
fwrite(out, a[3]); print(out)
cat(sprintf("\n对照：中国绝对降幅 %.2f [sd %.2f]；第二名新加坡 %.2f [sd %.2f]\n",
            cn$m23 - cn$m13, cn$sd_d, oth[location_id == 69]$m23 - oth[location_id == 69]$m13, oth[location_id == 69]$sd_d))
