# [release] 与作者工作副本的差别：删去了"水平旁证核对"一节（依赖另一篇稿件的水平比值表 R/77），不影响其余任何输出。
# 78_hap_share_test.R —— 判决性检验：环境归因与家庭空气污染归因的比例拆分（中国、印度，2011–2023）
#   2026-12-10 订正：endpoints 表 pair = first-last 两行的 d_req/ratio_oap/ratio_pm 此前误用 2013→2023 的分母，
#   现按各端点对自己的窗口、基年死亡数加权（与 2013→2023 同法）；2013-2023 行逐字节不变——稿件表 S15 与图 S2E 只用后者。
#   机制：PAF_OAP,t + PAF_HAP,t = PAF_PM,t（总 PM2·5 的 PAF）；环境份额 s_t = PAF_OAP,t / PAF_PM,t = E_OAP,t / (E_OAP,t + P_t·E_HAP)。
#   成人五病因（IHD、卒中、COPD、肺癌、T2DM）：全年龄 = 25 岁及以上，环境归因死亡数由审计格子（分年龄、分性别）加总，
#   与 HAP 的全年龄口径一致。LRI 的 HAP 为全年龄（含 2 岁以下），环境归因格子只有 2 岁及以上，只列出、不进结论。
#   三项直接含义：
#     (1) 同一国家同一年，环境份额 s 不随病因变（拆分只依赖暴露，不依赖曲线形状）；
#     (2) 把家庭部分加回后，中国的 PAF_PM 应随总暴露下降——若成立，"归因不随暴露变化"只是份额效应；
#     (3) (1−s_t)/s_t·E_OAP,t = P_t·E_HAP，与固体燃料使用率对照可得隐含的 E_HAP。
# 用法: Rscript R/78_hap_share_test.R <hap_dir> <china_cells> <india_cells> <out_prefix>
suppressMessages(library(data.table)); source("R/gbd_io.R")
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 4) stop("usage: Rscript R/78_hap_share_test.R <hap_dir> <china_cells> <india_cells> <out_prefix>")
outp <- a[4]
AD <- c(493L, 494L, 509L, 426L, 587L)
CNn <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `587` = "T2DM", `322` = "LRI")
LOC <- c(`6` = "China", `163` = "India")

H <- gbd_read_all(a[1])$data
H <- H[measure == "Deaths" & metric == "Number" & cause_id %in% c(AD, 322L) & !is.na(value)]
stopifnot(nrow(H) == 156L, unique(H$rei_id) == 87L, unique(H$age_id) == 22L, unique(H$sex_id) == 3L)
hap <- H[, .(hap = sum(value), hap_lo = sum(lower), hap_hi = sum(upper)), by = .(location_id, year, cause_id)]
stopifnot(nrow(hap) == 156L)

agg <- function(path, loc) {
  cl <- fread(path); if ("scenario" %in% names(cl)) cl <- cl[scenario == "hold_2013"]
  cl <- cl[cause_id %in% c(AD, 322L) & is.finite(deaths) & is.finite(attr)]
  if (!"attr_lo" %in% names(cl)) cl[, `:=`(attr_lo = NA_real_, attr_hi = NA_real_)]
  r <- cl[, .(deaths = sum(deaths), oap = sum(attr), oap_lo = sum(attr_lo), oap_hi = sum(attr_hi), n_cells = .N), by = .(year, cause_id)]
  stopifnot(all(r$n_cells == ifelse(r$cause_id == 322L, 34L, 24L)))          # 男女 × 年龄组，无缺漏
  r[, location_id := loc][]
}
amb <- rbind(agg(a[2], 6L), agg(a[3], 163L))
M <- merge(amb, hap, by = c("location_id", "year", "cause_id"), all = FALSE)
stopifnot(nrow(M) == nrow(amb))
M[, `:=`(location = LOC[as.character(location_id)], cause = CNn[as.character(cause_id)], comparable = cause_id %in% AD)]
M[, `:=`(paf_oap = oap / deaths, paf_hap = hap / deaths)]
M[comparable == TRUE, `:=`(paf_pm = paf_oap + paf_hap, share_oap = paf_oap / (paf_oap + paf_hap))]
fwrite(M, paste0(outp, "_by_cause.csv"))

## ---- 成人五病因合计（死亡数加权）----
A <- M[comparable == TRUE, .(deaths = sum(deaths), oap = sum(oap), hap = sum(hap), oap_lo = sum(oap_lo), oap_hi = sum(oap_hi), hap_lo = sum(hap_lo), hap_hi = sum(hap_hi)),
       by = .(location, location_id, year)][order(location, year)]
A[, `:=`(paf_oap = oap / deaths, paf_hap = hap / deaths, paf_pm = (oap + hap) / deaths)]
A[, share_oap := paf_oap / paf_pm]
A[, `:=`(lrr_oap = log(1 / (1 - paf_oap)), lrr_pm = log(1 / (1 - paf_pm)))]
A[, `:=`(pe_hap_over_e = (1 - share_oap) / share_oap)]                    # 机制隐含的 P·E_HAP / E_OAP

## ---- 官方环境暴露；公开 2023 曲线下"仅环境暴露"所要求的 ΔlnRR（2013→2023，2013 年死亡数加权）----
pm <- fread("data_raw/gbd2023/ghdx_pm_x/IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV")
A <- pm[location_id %in% c(6L, 163L), .(location_id, year = as.integer(year_id), x = mean)][A, on = .(location_id, year)]
cur <- fread("data_processed/gbd2023/rr_curves_pm.csv")
lcir <- function(cid, xv) { z <- cur[cause_id == cid]; approx(z$x, log(z$rr), xout = xv, rule = 2)$y }
req <- rbindlist(lapply(c(6L, 163L), function(l) rbindlist(lapply(AD, function(cid) {
  x0 <- A[location_id == l & year == 2013L]$x; x1 <- A[location_id == l & year == 2023L]$x
  data.table(location_id = l, cause_id = cid, cause = CNn[as.character(cid)], d_req = lcir(cid, x1) - lcir(cid, x0)) }))))
w0 <- M[comparable == TRUE & year == 2013L, .(w0 = deaths), by = .(location_id, cause_id)]
req <- merge(req, w0, by = c("location_id", "cause_id"))
req_agg <- req[, .(d_req = sum(w0 * d_req) / sum(w0)), by = location_id]
A <- req_agg[A, on = "location_id"]

## ---- 世行清洁烹饪率 → 固体燃料使用率代理 P_t；隐含 E_HAP ----
wb <- fread("data_processed/wb_clean_cooking_access.csv")[iso3 %in% c("CHN", "IND")]
wb[, `:=`(location_id = c(CHN = 6L, IND = 163L)[iso3], p_solid = 1 - access_pct / 100)]
A <- wb[, .(location_id, year, access_pct, p_solid)][A, on = .(location_id, year)]
A[, `:=`(pe_hap = x * pe_hap_over_e, e_hap_implied = x * pe_hap_over_e / p_solid)]

## ---- 端点变化与分解：首末年，以及 2013→2023 ----
pairs <- rbind(A[, .(y0 = min(year), y1 = max(year), pair = "first-last"), by = .(location, location_id)],
               unique(A[, .(location, location_id, y0 = 2013L, y1 = 2023L, pair = "2013-2023")]))
# 每对端点自己的 d_req：2013-2023 直接取 A 列（保证与旧版逐字节同），first-last 按自己的窗口、基年死亡数加权重算
DR <- rbindlist(lapply(seq_len(nrow(pairs)), function(k) {
  l <- pairs$location_id[k]; y0 <- pairs$y0[k]; y1 <- pairs$y1[k]
  if (pairs$pair[k] == "2013-2023") return(data.table(location_id = l, pair = pairs$pair[k], d_req = A[location_id == l & year == y0]$d_req))
  wp <- M[comparable == TRUE & location_id == l & year == y0, .(cause_id, w = deaths)]
  x0 <- A[location_id == l & year == y0]$x; x1 <- A[location_id == l & year == y1]$x
  rq <- data.table(cause_id = AD, d = vapply(AD, function(cid) lcir(cid, x1) - lcir(cid, x0), numeric(1)))
  rq <- merge(rq, wp, by = "cause_id")
  data.table(location_id = l, pair = pairs$pair[k], d_req = sum(rq$w * rq$d) / sum(rq$w)) }))
stopifnot(nrow(DR) == 4L, !anyNA(DR$d_req))
E <- rbindlist(lapply(seq_len(nrow(pairs)), function(k) { z <- A[location == pairs$location[k]]; i0 <- which(z$year == pairs$y0[k]); i1 <- which(z$year == pairs$y1[k])
  DRk <- DR[location_id == pairs$location_id[k] & pair == pairs$pair[k]]$d_req; stopifnot(length(DRk) == 1L)
  d_o <- z$lrr_oap[i1] - z$lrr_oap[i0]; d_p <- z$lrr_pm[i1] - z$lrr_pm[i0]; d_s <- log(z$share_oap[i1]) - log(z$share_oap[i0])
  data.table(location = z$location[i0], pair = pairs$pair[k], year0 = z$year[i0], year1 = z$year[i1], x0 = z$x[i0], x1 = z$x[i1],
    paf_oap0 = z$paf_oap[i0], paf_oap1 = z$paf_oap[i1], paf_pm0 = z$paf_pm[i0], paf_pm1 = z$paf_pm[i1], share0 = z$share_oap[i0], share1 = z$share_oap[i1],
    oap0 = z$oap[i0], oap1 = z$oap[i1], hap0 = z$hap[i0], hap1 = z$hap[i1], pm0 = z$oap[i0] + z$hap[i0], pm1 = z$oap[i1] + z$hap[i1],
    deaths0 = z$deaths[i0], deaths1 = z$deaths[i1], oap1_if_share0 = z$share_oap[i0] * z$paf_pm[i1] * z$deaths[i1],
    # 加法恒等式只对 PAF 成立：ln PAF_OAP = ln s + ln PAF_PM（check 应为 0）；与公开曲线比较用 lnRR = −ln(1−PAF)
    d_ln_paf_oap = log(z$paf_oap[i1]) - log(z$paf_oap[i0]), d_ln_paf_pm = log(z$paf_pm[i1]) - log(z$paf_pm[i0]),
    d_lrr_oap = d_o, d_lrr_pm = d_p, d_ln_share = d_s, check = log(z$paf_oap[i1]) - log(z$paf_oap[i0]) - (d_p0 <- log(z$paf_pm[i1]) - log(z$paf_pm[i0])) - d_s,
    d_req = DRk, ratio_oap = d_o / DRk, ratio_pm = d_p / DRk,
    paf_pm_lo0 = (z$oap_lo[i0] + z$hap_lo[i0]) / z$deaths[i0], paf_pm_hi0 = (z$oap_hi[i0] + z$hap_hi[i0]) / z$deaths[i0],
    paf_pm_lo1 = (z$oap_lo[i1] + z$hap_lo[i1]) / z$deaths[i1], paf_pm_hi1 = (z$oap_hi[i1] + z$hap_hi[i1]) / z$deaths[i1]) }))
fwrite(A, paste0(outp, "_aggregate.csv")); fwrite(E, paste0(outp, "_endpoints.csv")); fwrite(req, paste0(outp, "_required.csv"))

## ---- (1) 份额的跨病因一致性 ----
SH <- M[comparable == TRUE, .(s_min = min(share_oap), s_max = max(share_oap), s_ratio = max(share_oap) / min(share_oap), n_causes = uniqueN(cause_id)), by = .(location, year)][order(location, year)]
fwrite(SH, paste0(outp, "_share_constancy.csv"))

cat("\n== 逐病因（2013 与 2023；可比口径）==\n")
print(dcast(M[comparable == TRUE & year %in% c(2013L, 2023L)], location + cause ~ year, value.var = c("paf_oap", "paf_hap", "share_oap"))[
  , lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])
cat("\nLRI（口径不一致，仅列出）：环境归因 PAF（2 岁及以上）与 HAP PAF（全年龄）\n")
print(M[cause_id == 322L & year %in% c(2013L, 2023L), .(location, year, paf_oap_2plus = round(paf_oap, 3), paf_hap_allages = round(paf_hap, 3))])
cat("\n== (1) 份额的跨病因一致性 ==\n"); print(SH[, .(location, year, s_min = round(s_min, 3), s_max = round(s_max, 3), max_over_min = round(s_ratio, 3))])
cat("\n== 成人五病因合计，逐年 ==\n")
print(A[, .(location, year, x = round(x, 1), deaths = round(deaths), oap = round(oap), hap = round(hap), paf_oap = round(paf_oap, 4), paf_hap = round(paf_hap, 4),
            paf_pm = round(paf_pm, 4), share_oap = round(share_oap, 3), p_solid_wb = round(p_solid, 3), PE_over_E = round(pe_hap_over_e, 3), E_hap_implied = round(e_hap_implied, 1))])
cat("\n== (2) 端点：加回家庭部分后，归因是否随暴露变化 ==\n")
print(E[, .(location, pair, x0 = round(x0, 1), x1 = round(x1, 1), paf_oap0 = round(paf_oap0, 4), paf_oap1 = round(paf_oap1, 4), paf_pm0 = round(paf_pm0, 4), paf_pm1 = round(paf_pm1, 4),
            share0 = round(share0, 3), share1 = round(share1, 3), d_ln_paf_oap = round(d_ln_paf_oap, 4), d_ln_paf_pm = round(d_ln_paf_pm, 4), d_ln_share = round(d_ln_share, 4), check = signif(check, 3),
            d_lrr_oap = round(d_lrr_oap, 4), d_lrr_pm = round(d_lrr_pm, 4),
            d_req = round(d_req, 4), ratio_oap = round(ratio_oap, 3), ratio_pm = round(ratio_pm, 3))])
print(E[, .(location, pair, oap0 = round(oap0), oap1 = round(oap1), hap0 = round(hap0), hap1 = round(hap1), pm0 = round(pm0), pm1 = round(pm1),
            deaths0 = round(deaths0), deaths1 = round(deaths1), oap1_if_share0 = round(oap1_if_share0), paf_pm_lo0 = round(paf_pm_lo0, 3), paf_pm_hi0 = round(paf_pm_hi0, 3), paf_pm_lo1 = round(paf_pm_lo1, 3), paf_pm_hi1 = round(paf_pm_hi1, 3))])
cat("\n== 逐病因要求的 ΔlnRR（仅环境暴露，公开 2023 曲线，2013→2023）==\n"); print(req[, .(location = LOC[as.character(location_id)], cause, d_req = round(d_req, 4))])