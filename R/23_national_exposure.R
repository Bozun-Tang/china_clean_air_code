# 23_national_exposure.R —— 从 GHDx 的环境 PM2·5 汇总表提取一个地点的官方人口加权年均序列（负担差引擎的暴露输入）
#   输入：GHDx 记录 594794 的汇总 CSV（IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV；
#         列 year_id, location_id, measure_id, mean, median, lower, upper, unit, measure_name, rei_name, rei_id）
#   输出：<out_csv>  列 year, pm, pm_lo, pm_hi（µg/m³；pm = mean，区间 = lower/upper）
#   说明：2026-12-05 之前这两张表（中国 location 6、印度 location 163）由临时命令生成；本脚本把它们固化为可复现的一步，
#         输出与既有文件逐位一致。
# 用法: Rscript R/23_national_exposure.R <gbd_pm_summary_csv> <location_id> <out_csv>

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("usage: Rscript R/23_national_exposure.R <gbd_pm_summary_csv> <location_id> <out_csv>")
pm <- fread(a[1])
need <- c("year_id", "location_id", "mean", "lower", "upper")
if (!all(need %in% names(pm))) stop("expected columns ", paste(need, collapse = ", "), "; got ", paste(names(pm), collapse = ", "))
loc <- as.integer(a[2])
x <- pm[location_id == loc][order(year_id), .(year = as.integer(year_id), pm = mean, pm_lo = lower, pm_hi = upper)]
if (!nrow(x)) stop("location ", loc, " not found in ", a[1])
stopifnot(!anyDuplicated(x$year), all(is.finite(x$pm)), all(x$pm_lo <= x$pm & x$pm <= x$pm_hi))
fwrite(x, a[3])
cat(sprintf("wrote %s | location %d (%s) | %d years %d-%d | 2013 %.1f  2023 %.1f\n", a[3], loc,
            pm[location_id == loc]$rei_name[1], nrow(x), min(x$year), max(x$year),
            x[year == 2013L]$pm, x[year == 2023L]$pm))
