# 44_dementia_curve.R —— D：痴呆的"曲线模式"量化（无官方归因锚定，方向性敏感性）
# GBD 不公布 rei86×痴呆归因 → 只能用公开曲线直接算 PAF：PAF(x) = 1 - 1/RR_tmrel(x)
# 注意：RR 曲线包中痴呆曲线 cause_id=558（GHDx 曲线文件自用 id）；死亡数据 cause_id=543（Results Tool）
# 用法: Rscript R/44_dementia_curve.R <dementia_zip_dir> <rr_curves_csv> <expo_gbd_csv> <out_dir>
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_io.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 4) stop("usage: Rscript R/44_dementia_curve.R <dem_dir> <rr_csv> <expo_gbd> <out_dir>")
dir.create(a[4], recursive = TRUE, showWarnings = FALSE)

dem <- gbd_read_all(a[1])$data
d <- dem[metric == "Number" & sex %in% c("Male", "Female"),
         .(year, sex_id, age_id, deaths = value, deaths_lo = lower, deaths_hi = upper)]
cat(sprintf("痴呆死亡： %d 行 | %d-%d | 年龄 %s\n", nrow(d), min(d$year), max(d$year),
            paste(sort(unique(d$age_id)), collapse = ",")))

rr <- fread(a[2])[cause_key == "DEMENTIA"]          # 曲线文件中 id=558，用 cause_key 取
rr[, `:=`(rr_lo_t = rr_lo / ref, rr_hi_t = rr_hi / ref)]   # lo/hi 也按 TMREL 参照归一（与 R/26 同约定）
setorder(rr, x)
paf_curve <- function(x, col = "rr_tmrel") 1 - 1 / approx(rr$x, rr[[col]], xout = x, rule = 2)$y
ex <- fread(a[3]); x13 <- ex[year == 2013]$pm

d[ex, on = .(year), x_obs := i.pm]
d[, x_cf := x13]
d[, `:=`(paf_obs = paf_curve(x_obs), paf_cf = paf_curve(x_cf),
         paf_obs_lo = paf_curve(x_obs, "rr_lo_t"), paf_obs_hi = paf_curve(x_obs, "rr_hi_t"),
         paf_cf_lo = paf_curve(x_cf, "rr_lo_t"), paf_cf_hi = paf_curve(x_cf, "rr_hi_t"))]
d[, avoided := deaths * (paf_cf - paf_obs)]
# 包络只含曲线 UI（死亡数按点估计；死亡数 UI 是另一维度，写进文字说明）
d[, avoided_lo := deaths * (paf_cf_lo - paf_obs_hi)]
d[, avoided_hi := deaths * (paf_cf_hi - paf_obs_lo)]

tab <- d[, .(deaths = sum(deaths), avoided = sum(avoided),
             avoided_lo = sum(avoided_lo), avoided_hi = sum(avoided_hi)), by = year][order(year)]
fwrite(tab, file.path(a[4], "table_dementia_curve_mode.csv"))
cat("\n== 痴呆曲线模式（hold_2013；PAF 直接由公开曲线计算，未锚定 GBD 归因）==\n")
print(tab[, .(year, deaths = round(deaths), avoided = round(avoided),
              lo = round(avoided_lo), hi = round(avoided_hi))])
cat(sprintf("\n曲线特征：PAF(2013=%.0f)=%.3f → PAF(2023=%.0f)=%.3f；全国痴呆死亡 2023=%.0f\n",
            x13, paf_curve(x13), ex[year == 2023]$pm, paf_curve(ex[year == 2023]$pm), tab[year == 2023]$deaths))
cat("解读：痴呆曲线 30 µg/m³ 后近饱和（30→100 RR 仅 +0.03）→ 2023 年避免约 2 万例（占痴呆死亡 1.3%），\n")
cat("但公开曲线 UI 极宽（x=50 处 RR 1.10-2.31）→ 区间无信息量，故不并入主六病因合计，仅作方向性小节。\n")
