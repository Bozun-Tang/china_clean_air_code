# 58_jjj_synth.R —— 省级政策因果识别（第一阶段：政策→暴露）
#   设计：京津冀（-25% 最严档）为处理单元（ACAG 人口加总），donor = 20 个仅 PM10 考核省
#   （8 个 PM2.5 考核省全部剔除=轻度处理）；SC 权重 = 单纯形约束最小二乘（CVXR），
#   预测变量 = 2013 前结果滞后 + 前趋势斜率；推断 = in-space placebos；
#   稳健性 = 剔除河南/辽宁（京津冀邻省，溢出污染 donor，偏保守）后重估
# 用法: Rscript R/58_jjj_synth.R

suppressPackageStartupMessages({ library(data.table); library(CVXR); library(ggplot2) })
od <- "output/synth_control"; dir.create(od, recursive = TRUE, showWarnings = FALSE)

pan <- fread("data_processed/province_year_v1.csv", encoding = "UTF-8")
pop <- fread("data_raw/acag_v6gl03_c0p10/ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv")
setnames(pop, c("Region", "Year", "Population-Weighted PM2.5 [ug/m3]", "Total Population [million people]"),
             c("name", "year", "pm", "pop_m"))
pop <- pop[, .(name, year, pop_m)]
pan <- pop[pan, on = .(name, year)]
stopifnot(!anyNA(pan$pop_m), pan[year == 2013, uniqueN(name)] == 31)

YRS <- 1998:2023
W <- dcast(pan[year %in% YRS], name ~ year, value.var = "pm_pw_official")
P <- dcast(pan[year %in% YRS], name ~ year, value.var = "pop_m")
jjj <- c("Beijing", "Tianjin", "Hebei")
donors0 <- setdiff(unique(pan[is.na(pm25_target), name]), jjj)   # 仅 PM10 考核省
cat("treated: JJJ 3 省 | donors:", length(donors0), ":", paste(donors0, collapse = ","), "\n")

agg1 <- function(nms) {                                     # 人口加权聚合成一条序列
  M <- as.matrix(W[match(nms, W$name), -1]); Pm <- as.matrix(P[match(nms, P$name), -1])
  y <- colSums(M * Pm) / colSums(Pm)
  setNames(as.numeric(y), as.character(YRS))
}
jjjY <- agg1(jjj)
lagy <- c(1998, 2001, 2004, 2007, 2010, 2012)
pred_of <- function(nms) {
  if (length(nms) == 1) y <- setNames(as.numeric(W[match(nms, W$name), -1]), as.character(YRS))
  else y <- agg1(nms)
  c(y[as.character(lagy)], coef(lm(y ~ seq_along(YRS)))[2])   # 6 滞后 + 前趋势斜率
}

sc_fit <- function(treated_pred, donor_names) {             # 单纯形约束最小二乘
  D <- sapply(donor_names, function(n) pred_of(n))
  w <- Variable(ncol(D))
  p <- solve(Problem(Minimize(sum_squares(treated_pred - D %*% w)), list(w >= 0, sum(w) == 1)))
  if (p$status != "optimal") stop(p$status)
  setNames(as.numeric(value(w)), donor_names)
}
sc_series <- function(w) {
  M <- sapply(names(w), function(n) as.numeric(W[match(n, W$name), -1]))   # 26 × J
  setNames(as.numeric(M %*% w), as.character(YRS))
}

# ---- 主估计 ----
w0 <- sc_fit(pred_of(jjj), donors0)
syn0 <- setNames(sc_series(w0), as.character(YRS))
gap0 <- jjjY - syn0
pre_rmspe <- sqrt(mean(gap0[as.character(1998:2012)]^2))
post_mean <- mean(gap0[as.character(2013:2023)])
cat(sprintf("\n== 主估计（donor=20）==\npre-RMSPE %.2f | 2013-2023 平均缺口 %.2f µg/m³ | 累计 %.1f\n",
            pre_rmspe, post_mean, sum(gap0[as.character(2013:2023)])))
print(round(rbind(actual = jjjY, synthetic = syn0), 1))
cat("权重>0.01:\n"); print(round(sort(w0[w0 > 0.01], decreasing = TRUE), 3))

# ---- in-space placebos ----
pl <- rbindlist(lapply(donors0, function(d) {
  dn <- setdiff(donors0, d)
  w <- sc_fit(pred_of(d), dn)
  g <- setNames(as.numeric(W[match(d, W$name), -1]) - sc_series(w), as.character(YRS))
  data.table(donor = d, pre = sqrt(mean(g[as.character(1998:2012)]^2)),
             post_mean = mean(g[as.character(2013:2023)]))
}))
cat("\n== 安慰剂（20 个 donor 伪处理）==\n")
print(pl[order(post_mean)][1:6])
p_raw <- (1 + sum(pl$post_mean <= post_mean)) / (1 + nrow(pl))
p_ratio <- (1 + sum((pl$post_mean / pl$pre) <= (post_mean / pre_rmspe))) / (1 + nrow(pl))  # RMSPE 比值口径
cat(sprintf("p(单侧, 原始) = %.3f | p(RMSPE 比值) = %.3f\n", p_raw, p_ratio))

# ---- 稳健性：剔除邻省（河南、辽宁） ----
dn2 <- setdiff(donors0, c("Henan", "Liaoning"))
w2 <- sc_fit(pred_of(jjj), dn2); syn2 <- setNames(sc_series(w2), as.character(YRS))
gap2 <- jjjY - syn2
cat(sprintf("\n== 剔除邻省（donor=%d）==\npre-RMSPE %.2f | post 平均 %.2f | 累计 %.1f\n",
            length(dn2), sqrt(mean(gap2[as.character(1998:2012)]^2)),
            mean(gap2[as.character(2013:2023)]), sum(gap2[as.character(2013:2023)])))

# ---- JJJ 对全国降幅的描述性贡献 ----
d13_23 <- pan[year %in% c(2013, 2023)]
d13_23 <- dcast(d13_23, name ~ year, value.var = c("pm_pw_official", "pop_m"))
d13_23[, contrib := pop_m_2013 * (pm_pw_official_2013 - pm_pw_official_2023)]
sh <- d13_23[, .(jjj = sum(contrib[name %in% jjj]), all = sum(contrib))]
cat(sprintf("\nJJJ 人口占比 %.1f%% | 对全国 PW 降幅的贡献占比 %.1f%%（JJJ 降幅 %.1f→%.1f）\n",
            100 * sum(d13_23[name %in% jjj, pop_m_2013]) / sum(d13_23$pop_m_2013),
            100 * sh$jjj / sh$all, jjjY[["2013"]], jjjY[["2023"]]))

fwrite(data.table(year = YRS, actual = as.numeric(jjjY), synthetic = as.numeric(syn0),
                  synthetic_nbexcl = as.numeric(syn2)), file.path(od, "sc_series.csv"))
fwrite(pl, file.path(od, "placebo.csv"))
fwrite(data.table(metric = c("pre_rmspe", "post_mean_gap", "cum_gap", "p_raw", "p_rmspe_ratio",
                             "post_mean_gap_nbexcl", "cum_gap_nbexcl", "jjj_share_national_decline_pct"),
                  value = c(pre_rmspe, post_mean, sum(gap0[as.character(2013:2023)]), p_raw, p_ratio,
                            mean(gap2[as.character(2013:2023)]), sum(gap2[as.character(2013:2023)]),
                            100 * sh$jjj / sh$all)), file.path(od, "sc_results.csv"))

# ---- 图 9 ----
# 【2026-12-05】出图段移到 R/82_synth_figure.R（去掉图内标题与副标题；面板字母加粗置左上角）。本脚本只估计并写表，再调用它出图。
source("R/82_synth_figure.R", encoding = "UTF-8")
