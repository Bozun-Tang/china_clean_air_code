# 84_sg_excl_v017.R —— 参照国检验：剔除 Singapore 后的合并比值，以及 Singapore 偏低的几项诊断
#   （2026-12-05 审稿意见第 5 点的回应；只写 output/supp_analyses/sg_excl_v017.csv 与 sg_diag_v017.csv）
# 比值定义与 R/67 的 Test A 完全一致：
#   dobs = 六病因、死亡数加权的聚合 PAF 的 ln RR 变化（2023 − 2013），ln RR = −ln(1 − PAF)；
#   req  = 2013 年病因别死亡数加权的"公开曲线在官方暴露 x0→x1 下应有的 ln RR 变化"；ratio = dobs / req。
#   先逐国与 output/multi_audit/multi_country_summary.csv 对拍（容差 1e-6），对不上就停；
#   再算六国与五国（剔除新加坡）的合并值：聚合 PAF 跨国按死亡数合并，req 按 2013 年死亡数合并。
# 反号计数用稿件口径：只数 |req| ≥ 0·01 的病因；"层内变化中位数"与 req 异号记为反号。
# 诊断（新加坡为何只有 0·46）：①官方暴露序列 2008–2023 的位置；②各病因的层内比值（死亡加权均值 / req）是否一致偏低；
#   ③把三年平均暴露（2012–14、2021–23）代入 req 而 dobs 不动，看"归因按平滑暴露计算"能否单独解释新加坡。
# 用法（项目根目录）: Rscript R/84_sg_excl_v017.R
suppressMessages(library(data.table))
od <- "output/supp_analyses"; dir.create(od, showWarnings = FALSE)
C6 <- c(493L, 494L, 509L, 426L, 322L, 587L); C5 <- C6[1:5]
CN <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")
RE6 <- c(be = 76L, cz = 47L, fr = 80L, lu = 87L, sg = 69L, sk = 54L)
pm <- fread("data_raw/gbd2023/ghdx_pm_x/IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV")
cur <- fread("data_processed/gbd2023/rr_curves_pm.csv")[order(cause_id, x)]
lc <- function(cid, x) approx(cur[cause_id == cid]$x, log(cur[cause_id == cid]$rr), xout = x, rule = 2)$y   # 同 R/67 的 lc()
sm <- fread("output/multi_audit/multi_country_summary.csv")
KEYS <- c("be", "cz", "fr", "lu", "sg", "sk")

req_of <- function(w, x0, x1) {              # 2013 年病因别死亡数 w（按 C6 顺序）加权的应有变化
  e <- vapply(C6, function(cid) unname(lc(cid, x1) - lc(cid, x0)), 0)
  sum(w * e) / sum(w)
}

one <- function(tag) {
  z <- fread(sprintf("output/multi_audit/cells_audit_%s.csv", tag))
  stopifnot(setequal(unique(z$year), c(2013L, 2023L)), all(C6 %in% unique(z$cause_id)), all(z$deaths > 0))
  z[, paf := pmin(pmax(attr / deaths, 0), 1 - 1e-9)]
  x <- pm[location_id == RE6[[tag]]][order(year_id)]
  x0 <- x[year_id == 2013L]$mean; x1 <- x[year_id == 2023L]$mean
  p0 <- z[year == 2013L]; p1 <- z[year == 2023L]
  A <- function(d) sum(d$paf * d$deaths); D <- function(d) sum(d$deaths)
  w <- p0[, .(w = sum(deaths)), by = cause_id][match(C6, cause_id)]$w
  # 层内：同一格子（病因 × 年龄 × 性别）ln RR 的变化，与 R/67 的 byc 同构
  wi <- p0[, .(key = paste(cause_id, age_id, sex_id), cause_id, lrr0 = -log(1 - paf), dth = deaths)][
    p1[, .(key, lrr1 = -log(1 - paf))], on = "key"]
  wi[, d := lrr1 - lrr0]
  byc <- wi[, .(n = .N, med_d = median(d), wmean_d = sum(d * dth) / sum(dth)), by = cause_id][match(C6, cause_id)]
  byc[, req_c := vapply(cause_id, function(cid) unname(lc(cid, x1) - lc(cid, x0)), 0)]
  data.table(tag = tag, x0 = x0, x1 = x1, D0 = D(p0), D1 = D(p1), A0 = A(p0), A1 = A(p1),
             dobs = -log(1 - A(p1) / D(p1)) + log(1 - A(p0) / D(p0)), req = req_of(w, x0, x1),
             x0s = x[year_id %in% 2012:2014, mean(mean)], x1s = x[year_id %in% 2021:2023, mean(mean)],
             x12 = x[year_id == 2012L]$mean, x14 = x[year_id == 2014L]$mean,
             x_lo = x[year_id >= 2008, min(mean)], x_hi = x[year_id >= 2008, max(mean)], x_sd = x[year_id >= 2008, sd(mean)],
             n_higher_2013 = x[year_id >= 2008, sum(mean > mean[year_id == 2013L])], n_since = x[year_id >= 2008, .N], x2013 = x0, x2015 = x[year_id == 2015L]$mean,
             byc = list(byc), wl = list(w))
}
R <- rbindlist(lapply(KEYS, one))
R[, ratio := dobs / req]
R[, ratio_smooth := dobs / mapply(req_of, wl, x0s, x1s)]
WR <- function(b) { b5 <- b[cause_id %in% C5]; b5$wmean_d / b5$req_c }        # 五个信息病因的层内比值（死亡加权均值 / req）
R[, `:=`(wr_min = sapply(byc, function(b) min(WR(b))), wr_max = sapply(byc, function(b) max(WR(b))))]
R[, wr_t2dm := sapply(byc, function(b) { z <- b[cause_id == 587L]; z$wmean_d / z$req_c })]
R[, n_informative := sapply(byc, function(b) sum(abs(b$req_c) >= 0.01))]
R[, n_wrong := sapply(byc, function(b) sum(abs(b$req_c) >= 0.01 & sign(b$med_d) != sign(b$req_c)))]

# ---- 0. 与 R/67 的逐国结果对拍 ----
chk <- merge(R[, .(tag, ratio)], sm[tag %in% KEYS, .(tag, published = response_ratio)], by = "tag")
stopifnot(nrow(chk) == 6L, max(abs(chk$ratio - chk$published)) < 1e-6)
cat("== 0. 六国逐国比值与 multi_country_summary.csv 一致 ==\n")
print(R[, .(tag, x0 = round(x0, 2), x1 = round(x1, 2), dobs = round(dobs, 4), req = round(req, 4), ratio = round(ratio, 3), n_informative, n_wrong)])

# ---- 1. 合并：六国；五国（剔除新加坡）----
pool <- function(tags, set) {
  r <- R[tag %in% tags]
  W <- unlist(r$wl)                                                             # 与 e 同序：国 × 病因（C6）；2013 年死亡数
  stopifnot(length(W) == 6L * nrow(r), abs(sum(W) - sum(r$D0)) < 1e-6)          # 权重必须是 2013 年死亡数（data.table 的 $ 会部分匹配，曾把 w 匹配成 wmean_d）
  e <- unlist(lapply(seq_len(nrow(r)), function(i) vapply(C6, function(cid) unname(lc(cid, r$x1[i]) - lc(cid, r$x0[i])), 0)))   # 各国用各自的官方暴露
  req <- sum(W * e) / sum(W)
  data.table(set = set, n_countries = nrow(r), n_strata = sum(r$n_informative), n_wrong = sum(r$n_wrong),
             paf0 = sum(r$A0) / sum(r$D0), paf1 = sum(r$A1) / sum(r$D1),
             dobs = -log(1 - sum(r$A1) / sum(r$D1)) + log(1 - sum(r$A0) / sum(r$D0)), req = req)[, ratio := dobs / req]
}
P <- rbind(pool(KEYS, "six"), pool(setdiff(KEYS, "sg"), "five_excl_sg"))
gap <- sm[tag %in% KEYS, .(tag, gap = abs(inv_y1_given_off_y0 - x1))]
P[, `:=`(gap_min = min(gap[tag %in% KEYS]$gap), gap_max = max(gap[tag %in% KEYS]$gap))]
P[set == "five_excl_sg", `:=`(gap_min = min(gap[tag != "sg"]$gap), gap_max = max(gap[tag != "sg"]$gap))]
fwrite(P, file.path(od, "sg_excl_v017.csv"))
D <- R[, .(tag, x0, x1, x0s, x1s, x12, x14, x_lo, x_hi, x_sd, x2013, x2015, n_higher_2013, n_since, dobs, req, ratio, ratio_smooth, wr_min, wr_max, wr_t2dm, n_informative, n_wrong)]
fwrite(D, file.path(od, "sg_diag_v017.csv"))
print(D[order(-x_sd), .(tag, x_lo = round(x_lo, 1), x_hi = round(x_hi, 1), range = round(x_hi - x_lo, 1), sd = round(x_sd, 2))])
print(P)
cat("\n-- 诊断 --\n"); print(D[, .(tag, x0 = round(x0, 1), x1 = round(x1, 1), x0s = round(x0s, 1), x1s = round(x1s, 1), ratio = round(ratio, 3),
                                   ratio_smooth = round(ratio_smooth, 3), wr_min = round(wr_min, 2), wr_max = round(wr_max, 2))])
cat(sprintf("\n新加坡 2013 年五病因层内比值（死亡加权 / 中位数）：%s\n",
            paste(sprintf("%s %.2f/%.2f", CN[as.character(R[tag == "sg"]$byc[[1]]$cause_id)], R[tag == "sg"]$byc[[1]]$wmean_d / R[tag == "sg"]$byc[[1]]$req_c,
                          R[tag == "sg"]$byc[[1]]$med_d / R[tag == "sg"]$byc[[1]]$req_c), collapse = "; ")))
xs <- pm[location_id == RE6[["sg"]] & year_id >= 2008][order(year_id)]
cat("新加坡官方暴露 2008–2023：", paste(sprintf("%.1f", xs$mean), collapse = ", "), "\n", sep = "")
cat(sprintf("2013 年在 2008–2023 中的名次（高→低）：%d；2015 年：%d\n", rank(-xs$mean)[xs$year_id == 2013], rank(-xs$mean)[xs$year_id == 2015]))
cat("written output/supp_analyses/sg_excl_v017.csv, sg_diag_v017.csv\n")
