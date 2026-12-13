# 71_multi_country_table.R —— 5.1 多国审计合表（两年端点口径 2013→2023；各国均由 R/67 稳健反演的同口径运行汇总）
#   输入：output/multi_audit/<tag>_ep2/audit_summary_<id>.csv 与 within_stratum_<id>.csv
#   输出：<out_prefix>_summary.csv（全字段）、<out_prefix>_within.csv（逐病因层内变化）、<out_prefix>_table.md（稿件用表）
# 用法: Rscript R/71_multi_country_table.R [out_prefix=output/multi_audit/multi_country]
suppressMessages(library(data.table))
outp <- if (length(commandArgs(trailingOnly = TRUE)) >= 1) commandArgs(trailingOnly = TRUE)[1] else "output/multi_audit/multi_country"
MA <- "output/multi_audit"
spec <- data.table(
  tag = c("cn", "sg", "be", "lu", "fr", "cz", "sk", "in"),
  id = c(6L, 69L, 76L, 87L, 80L, 47L, 54L, 163L),
  name = c("China", "Singapore", "Belgium", "Luxembourg", "France", "Czechia", "Slovakia", "India"),
  group = c("Audit country", rep("Reference (negligible household solid-fuel use)", 6), "Control (high household share)"),
  dir = file.path(MA, c("cn_ep2", "sg_ep2", "be_ep2", "lu_ep2", "fr_ep2", "cz_ep2", "sk_ep2", "in_ep2")))
rd <- function(i, pat) fread(file.path(spec$dir[i], sprintf(pat, spec$id[i])))

sm <- rbindlist(lapply(seq_len(nrow(spec)), function(i) rd(i, "audit_summary_%d.csv")))
stopifnot(all(sm$location_id == spec$id), all(sm$years == "2013,2023"))
ser <- rbindlist(lapply(seq_len(nrow(spec)), function(i) { z <- rd(i, "audit_series_%d.csv"); z[, `:=`(tag = spec$tag[i])]; z }))
wi <- rbindlist(lapply(seq_len(nrow(spec)), function(i) rd(i, "within_stratum_%d.csv")))
if (!"location" %in% names(wi) || all(is.na(wi$location))) wi[, location := spec$name[match(location_id, spec$id)]]
wi[, tag := spec$tag[match(location_id, spec$id)]]

tab <- merge(spec[, .(tag, id, name, group)], sm[, !c("n_years", "years")], by.x = "id", by.y = "location_id")
gap <- ser[, .(above_band_2013 = official[year == 2013] > b_hi[year == 2013], below_band_2013 = official[year == 2013] < b_lo[year == 2013],
               above_band_2023 = official[year == 2023] > b_hi[year == 2023], below_band_2023 = official[year == 2023] < b_lo[year == 2023]), by = tag]
tab <- merge(tab, gap, by = "tag")
# 反号计数口径（2026-12-05 起，与稿件 §2.4 一致）：只数应有变化 |exp_d| ≥ 0·01 的病因；T2DM 等饱和曲线的应有变化≈0，符号无意义
wc <- wi[abs(exp_d) >= 0.01, .(wrong_k = sum(wrong_sign), wrong_m = .N), by = tag]
tab <- merge(tab, wc, by = "tag")
tab[, `:=`(off_rel = dx_official / x0, best_rel = (inv1_shared - inv0_shared) / inv0_shared, kf_rel = (kf1 - kf0) / kf0,
           share_within = dpaf_within / dpaf, cond1_gap = inv_y1_given_off_y0 - x1, cond0_gap = inv_y0_given_off_y1 - x0,
           cond1_rel = (inv_y1_given_off_y0 - x0) / x0)]
num <- names(tab)[vapply(tab, is.numeric, TRUE)]
setcolorder(tab, c("tag", "id", "name", "group", setdiff(names(tab), c("tag", "id", "name", "group"))))
fwrite(tab, paste0(outp, "_summary.csv"))
fwrite(wi[, .(tag, location, cause, n, med_d, mean_d, q05, q95, exp_d, wrong_sign, share_right)], paste0(outp, "_within.csv"))

fmt <- function(v, d = 1) formatC(v, format = "f", digits = d)
pct <- function(v, d = 0) paste0(ifelse(v > 0, "+", ""), formatC(100 * v, format = "f", digits = d), "%")
md <- tab[, .(Country = name,
  `Official exposure, 2013 → 2023 (change)` = sprintf("%s → %s (%s)", fmt(x0), fmt(x1), pct(off_rel)),
  `PAF, 2013 → 2023 (Δ; share within strata)` = sprintf("%.3f → %.3f (%s; %s%%)", paf0_raw, paf1_raw, formatC(dpaf, format = "f", digits = 3), fmt(100 * share_within, 0)),
  `Observed / required ΔlnRR` = fmt(response_ratio, 2),
  `Causes with wrong-signed change` = sprintf("%d of %d", wrong_k, wrong_m),
  `Implied 2023 exposure given official 2013 (FVU)` = sprintf("%s (%.4f)", fmt(inv_y1_given_off_y0), fvu_y1_given_off_y0),
  `Implied 2013 exposure given official 2023 (FVU)` = sprintf("%s (%.4f)", fmt(inv_y0_given_off_y1), fvu_y0_given_off_y1),
  `FVU, official path / best path` = sprintf("%.3g / %.4g", fvu_official, fvu_min),
  `2019-curve k-free exposure` = sprintf("%.1f → %.1f", kf0, kf1))]
lines <- c(paste0("| ", paste(names(md), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(md)), collapse = "|"), "|"),
             apply(md, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
writeLines(c("Table. Multi-country audit replication, 2013→2023 (GBD 2023 ambient-PM attribution; public 2023 risk curves).",
             "", "`FVU` = fraction of the death-weighted within-stratum variance of published ln RR left unexplained by the exposure path (1 = no better than a flat path).",
             "", "Wrong-signed counts include only causes whose required change is at least 0·01 in ln RR (T2DM is excluded in China and India; in India five of six causes are excluded).",
             "", lines), paste0(outp, "_table.md"), useBytes = TRUE)

cat("\n== summary table ==\n")
print(tab[, .(name, x0 = round(x0, 1), x1 = round(x1, 1), off_rel = pct(off_rel), paf0 = round(paf0_raw, 4), paf1 = round(paf1_raw, 4), dpaf = round(dpaf, 4),
  within = round(share_within, 2), dlnrr_obs = round(dlnrr_obs, 4), dlnrr_req = round(dlnrr_exp6, 4), ratio = round(response_ratio, 2), wrong = n_wrong_sign,
  best0 = round(inv0_shared, 1), best1 = round(inv1_shared, 1), best_rel = pct(best_rel), y1_g_o0 = round(inv_y1_given_off_y0, 1), fvu_c1 = signif(fvu_y1_given_off_y0, 3),
  y0_g_o1 = round(inv_y0_given_off_y1, 1), fvu_c0 = signif(fvu_y0_given_off_y1, 3), fvu_min = signif(fvu_min, 3), fvu_off = signif(fvu_official, 3),
  kf0 = kf0, kf1 = kf1, kf_rel = pct(kf_rel), above13 = above_band_2013, below23 = below_band_2023)])
cat("\n== within-stratum change by cause (median; expected on public curve at official exposures) ==\n")
print(dcast(wi[tag %in% c("sg", "be", "lu", "fr", "cz", "sk")], cause ~ tag, value.var = "med_d")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 4) else v)])
cat("\n== written ==\n"); cat(paste0(outp, "_summary.csv\n", outp, "_within.csv\n", outp, "_table.md\n"))
