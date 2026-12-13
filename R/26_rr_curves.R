# 26_rr_curves.R —— 把 GHDx 的 7 条 PM RR 曲线（MEAN 文件）整理成负担差引擎的曲线表
# 输入目录里两种 vintage：
#   2022 版（COPD/DIABETES/LUNG_CANCER）："cause","exposure","mean","lower","upper" —— mean 列已是 RR，x=0 处 RR=1
#   2025 版（IHD/STROKE/LRI/DEMENTIA）：risk,mean,lower,upper —— mean 列是超额风险 RR-1，x=0 处为 0
# 曲线无年龄/性别维度（每病因一条）；年龄性别特异性在 GBD 内部机器里，公开文件只有汇总曲线
# 锚定模式对曲线整体缩放不变（引擎自测 T2b），因此参照点不影响锚定格子；纯曲线格子用 TMREL 归一版
# 用法: Rscript R/26_rr_curves.R <rr_mean_dir> <out_csv>

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/26_rr_curves.R <rr_mean_dir> <out_csv>")
fl <- list.files(a[1], pattern = "_PM_RR_.*_MEAN_Y[0-9]", full.names = TRUE, ignore.case = TRUE)
fl <- fl[!grepl("BIRTH_WEIGHT|GESTATIONAL", basename(fl), ignore.case = TRUE)]   # 围产结局不入本分析
stopifnot(length(fl) == 7L)

# 病因名 -> GBD cause_id（与 Results Tool 导出一致）
CAUSE_MAP <- c(
  ISCHEMIC_HEART_DISEASE = 493L, STROKE = 494L, LOWER_RESPIRATORY_INFECTIONS = 322L,
  COPD = 509L, LUNG_CANCER = 426L, DIABETES = 587L, DEMENTIA = 558L)

read_one <- function(p) {
  bn <- basename(p)
  cause_key <- sub(".*_PM_RR_([A-Z_]+)_MEAN_.*", "\\1", bn)
  cid <- CAUSE_MAP[[cause_key]]
  if (is.na(cid)) stop("unknown cause key: ", cause_key)
  vintage <- sub(".*_MEAN_Y([0-9]{4})M([0-9]{2})D([0-9]{2})[.]CSV$", "\\1-\\2-\\3", bn)
  d <- fread(p, encoding = "UTF-8")
  nms <- gbd_norm(names(d))
  if (all(c("cause", "exposure") %in% nms)) {          # 2022 版：RR 直接给出
    setnames(d, which(nms == "exposure"), "x")
    d[, `:=`(rr = mean, rr_lo = lower, rr_hi = upper)]
  } else if ("risk" %in% nms) {                        # 2025 版：超额风险 RR-1
    setnames(d, which(nms == "risk"), "x")
    d[, `:=`(rr = 1 + mean, rr_lo = 1 + lower, rr_hi = 1 + upper)]
  } else stop("unrecognized columns in ", bn, ": ", paste(names(d), collapse = "|"))
  d[, `:=`(cause_id = cid, cause_key = cause_key, vintage = vintage)]
  d[, .(cause_id, cause_key, vintage, x, rr, rr_lo, rr_hi)]
}

gbd_norm <- function(v) tolower(trimws(gsub("[^a-z0-9]+", "", tolower(v))))
cur <- rbindlist(lapply(fl, read_one))

# ---- 校验 ----
chk <- cur[, .(
  n_grid = .N, x_min = min(x), x_max = max(x),
  rr_at0 = rr[x == 0][1], rr_mono_violations = sum(diff(rr) < -1e-6 * pmin(pmax(rr[-.N], 1), 2)),
  ui_violations = sum(rr < rr_lo | rr > rr_hi),
  rr_at_35 = rr[which.min(abs(x - 35))], rr_at_50 = rr[which.min(abs(x - 50))],
  rr_at_100 = rr[which.min(abs(x - 100))]
), by = .(cause_id, cause_key, vintage)]
print(chk)
stopifnot(chk$n_grid == 2591L, all(chk$rr_at0 == 1), chk$rr_mono_violations == 0L, chk$ui_violations == 0L)

# ---- TMREL 归一（2.4–5.9 µg/m³ 均匀分布；归一后 TMREL 区间上的平均 RR = 1）----
tmrel_ref <- cur[between(x, 2.4, 5.9), .(ref = mean(rr)), by = cause_id]
cur <- tmrel_ref[cur, on = "cause_id"]
cur[, rr_tmrel := rr / ref]
cat(sprintf("TMREL(2.4-5.9) normalization factors: %s\n",
    paste(sprintf("%d: %.4f", tmrel_ref$cause_id, tmrel_ref$ref), collapse = "  ")))

setorder(cur, cause_id, x)
fwrite(cur, a[2])
cat(sprintf("wrote %s | %d rows | 7 causes | grid %.1f-%.0f ug/m3\n", a[2], nrow(cur), min(cur$x), max(cur$x)))
