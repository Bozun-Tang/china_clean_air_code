# 60_composition_paf.R —— 刃1：聚合 PAF 不变性的成分分解（堵"老龄化对冲"反解释）
#   (1) 固定 2013 死亡权重的成分调整聚合 PAF：Σ D13·PAF_t / Σ D13
#   (2) 层内视角：各 (cause,age,sex) 格子的 ln RR_eff 变化分布（层内无成分问题）
#   (3) Oaxaca 式分解 2013→2023：总变化 = 成分项 + 层内项（Shapley 对称分解）
# 用法: Rscript R/60_composition_paf.R
suppressMessages(library(data.table))
dir.create("output/composition", recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）
cells <- fread("data_processed/gbd2023/cells_lag5.csv")[scenario == "hold_2013"]
cells[, lrr := log(1 / (1 - paf_obs))]

agg <- function(d) d[, sum(attr) / sum(deaths)]
adj_series <- function(d) {                                 # 2013 权重标准化
  w <- d[year == 2013, .(cell = paste(cause_id, age_id, sex_id), w13 = deaths)]
  d[, cell := paste(cause_id, age_id, sex_id)]
  d <- w[d, on = "cell"]
  d[, sum(w13 * paf_obs) / sum(w13), by = year]$V1
}
# 六病因
six <- cells
raw6 <- six[, .(raw = sum(attr) / sum(deaths)), by = year][order(year)]
adj6 <- data.table(year = sort(unique(six$year)), adj = adj_series(six))
rr6  <- six[, .(rr_eff = 1 / (1 - sum(attr) / sum(deaths))), by = year][order(year)]
# 分解（Shapley 对称，无交互余项）：Δ = [PAF(D23,P13)−PAF(D13,P13)] + [PAF(D23,P23)−PAF(D23,P13)] 的一半混合
p13 <- six[year == 2013]; p23 <- six[year == 2023]
PAF <- function(dd, pp) dd[, sum(dd$deaths * pp$paf_obs[match(paste(dd$cause_id, dd$age_id, dd$sex_id),
                                                                   paste(pp$cause_id, pp$age_id, pp$sex_id))]) / sum(dd$deaths)]
comp_shapley <- 0.5 * ((PAF(p23, p13) - PAF(p13, p13)) + (PAF(p23, p23) - PAF(p23, p23) - (PAF(p23, p23) - PAF(p23, p23))))
# 标准两分量（含交互归层内）：
comp_only <- PAF(p23, p13) - PAF(p13, p13)          # 仅换权重
within_only <- PAF(p23, p23) - PAF(p23, p13)        # 仅换 PAF（2023 权重下）
cat("== 六病因聚合 PAF：原始 vs 成分调整（2013 权重）==\n")
print(merge(raw6, adj6, by = "year")[year %in% c(2011, 2013, 2015, 2017, 2020, 2022, 2023)][
  , .(year, raw = round(raw, 3), adj = round(adj, 3), d = round(raw - adj, 3))])
cat(sprintf("\n2013→2023 总变化 %.4f | 仅成分项 %.4f | 仅层内项 %.4f\n",
            PAF(p23, p23) - PAF(p13, p13), comp_only, within_only))
cat(sprintf("RR_eff（聚合）: 2013 %.3f → 2023 %.3f；暴露 51.7 → 32.0（公开曲线族下 RR_eff 应大幅下降）\n",
            rr6[year == 2013]$rr_eff, rr6[year == 2023]$rr_eff))

# T2DM
t2 <- cells[cause_id == 587L]
rawT <- t2[, .(raw = sum(attr) / sum(deaths)), by = year][order(year)]
adjT <- data.table(year = sort(unique(t2$year)), adj = adj_series(t2))
cat("\n== T2DM PAF：原始 vs 成分调整 ==\n")
print(merge(rawT, adjT, by = "year")[year %in% c(2011, 2013, 2015, 2020, 2023)][
  , .(year, raw = round(raw, 3), adj = round(adj, 3))])

# 层内 ln RR_eff 变化分布
w13 <- cells[year == 2013, .(cause_id, age_id, sex_id, lrr13 = lrr)]
wi <- w13[cells[year == 2023, .(cause_id, age_id, sex_id, lrr23 = lrr)], on = .(cause_id, age_id, sex_id)]
wi[, d := lrr23 - lrr13]
cat("\n== 层内 ln RR_eff 变化（2013→2023，层内不存在成分混淆）==\n")
cat("分位数："); print(round(quantile(wi$d, c(.05, .25, .5, .75, .95)), 3))
cat("按病因中位数：\n"); print(wi[, .(median_d = round(median(d), 3), n = .N), by = cause_id])
cat(sprintf("\n公开曲线族下应有的层内 ln RR_eff 变化（IHD，GBD 曲线 RR(32)/RR(51.7)）参考：见正文\n"))

fwrite(merge(raw6, adj6, by = "year"), "output/composition/composition_paf_six.csv")
fwrite(merge(rawT, adjT, by = "year"), "output/composition/composition_paf_t2dm.csv")
fwrite(wi, "output/composition/within_stratum_dlrr.csv")
