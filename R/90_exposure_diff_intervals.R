# 90_exposure_diff_intervals.R —— 中印两国暴露之差的 95% 区间（主稿 v0.33 的 Results 3.4；补充材料 v0.17 的附录 8）
#
# 读 GHDx 的 PM 汇总表里中国（地点 6）与印度（地点 163）的人口加权环境 PM2·5 均值和公布的 95% 区间。
# 做法同 R/50、R/89：公布区间按 95% 计，换算成标准差 (upper − lower) / 3.92；相减的两项误差看作相互独立，
# 差值的标准误是两个方差的平方和，区间 = 点估计 ± 1.96 × 标准误。解析公式，不抽样，没有随机种子。
# 四行：两国各自的 2013→2023 年变化，以及 2013 年、2023 年同年的“印度减中国”。
# 用法: Rscript R/90_exposure_diff_intervals.R <GHDx_PM_csv> <out_csv>            （项目根目录）

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/90_exposure_diff_intervals.R <GHDx_PM_csv> <out_csv>")
pm <- fread(a[1])
d <- pm[location_id %in% c(6L, 163L) & year_id %in% c(2013, 2023)]
stopifnot(nrow(d) == 4L, !anyDuplicated(d[, .(location_id, year_id)]), all(is.finite(d$mean)),
          all(d$lower < d$mean & d$mean < d$upper))
d[, `:=`(location = c(`6` = "China", `163` = "India")[as.character(location_id)], sd = (upper - lower) / 3.92)]   # 95% 区间 → 标准差（同 R/50）
setorder(d, location_id, year_id)
k <- function(loc, yr) d[location == loc & year_id == yr]
pair <- function(comparison, A, B) data.table(
  comparison, location_a = A$location, year_a = A$year_id, mean_a = A$mean, lower_a = A$lower, upper_a = A$upper,
  location_b = B$location, year_b = B$year_id, mean_b = B$mean, lower_b = B$lower, upper_b = B$upper,
  difference = B$mean - A$mean, se = sqrt(A$sd^2 + B$sd^2))
out <- rbindlist(list(
  pair("change 2013-2023", k("China", 2013), k("China", 2023)),
  pair("change 2013-2023", k("India", 2013), k("India", 2023)),
  pair("difference in the same year (b minus a)", k("China", 2013), k("India", 2013)),
  pair("difference in the same year (b minus a)", k("China", 2023), k("India", 2023))))
out[, `:=`(lower = difference - 1.96 * se, upper = difference + 1.96 * se)]
# 对拍稿件里的数：中国十年下降 19.8；印度上升 1.8（95% 区间 1.1–2.5）；2013 年印中之差 0.5（−0.2 至 1.2）
stopifnot(identical(sprintf("%.1f", out$difference), c("-19.8", "1.8", "0.5", "22.1")),
          identical(sprintf("%.1f", out$lower), c("-20.1", "1.1", "-0.2", "21.7")),
          identical(sprintf("%.1f", out$upper), c("-19.4", "2.5", "1.2", "22.4")))
dir.create(dirname(a[2]), recursive = TRUE, showWarnings = FALSE)
fwrite(out, a[2])
print(out[, .(comparison, a = paste(location_a, year_a), b = paste(location_b, year_b), difference, se, lower, upper)])
