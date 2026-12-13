# 38_global_exposure.R —— A1 全球暴露层：各国政策期暴露轨迹比较（GHDx 925 地点汇总 CSV）
# 目的：(1) 中国 2013-2023 降幅在 20 国中的位置；(2) 与各国自身历史最优十年对比；
#       (3) 亚洲同侪 2013-2023 同窗口对照（为论文"全球语境"段落供数）
# 口径：GBD 官方人口加权全国暴露（mean/lower/upper），1990-2023 年度
# 用法: Rscript R/38_global_exposure.R <pm_csv> <crosswalk_csv> <out_dir> [expo_cn_csv] [expo_in_csv]

suppressPackageStartupMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("usage: Rscript R/38_global_exposure.R <pm_csv> <xwalk_csv> <out_dir> [expo_cn] [expo_in]")
dir.create(a[3], recursive = TRUE, showWarnings = FALSE)

# 参照系：中印 + 美国/西欧（历史清洁空气成功者）+ 亚洲同侪 + 其它大人口国；id 逐一从交叉表核验
SEL <- data.table(
  location_id = c(1L, 6L, 163L, 102L, 67L, 68L, 20L, 11L, 18L, 165L, 161L, 16L,
                  81L, 95L, 80L, 86L, 51L, 130L, 135L, 214L, 141L),
  country = c("Global", "China", "India", "United States", "Japan", "South Korea",
              "Viet Nam", "Indonesia", "Thailand", "Pakistan", "Bangladesh", "Philippines",
              "Germany", "United Kingdom", "France", "Italy", "Poland", "Mexico",
              "Brazil", "Nigeria", "Egypt"))

pm <- fread(a[1])
xw <- fread(a[2])
chk <- merge(SEL, xw, by = "location_id", all.x = TRUE)
stopifnot(!anyNA(chk$location_id), all(chk$location_id %in% pm$location_id))
cat("== location_id 核验（GBDx 官方名 -> 本文用名）==\n")
print(chk[, .(location_id, gbdx_name = location_name, country)][order(location_id)])

d <- pm[location_id %in% SEL$location_id,
        .(country = SEL$country[match(location_id, SEL$location_id)],
          location_id, year = year_id, mean, lower, upper)]
setorder(d, country, year)
fwrite(d, file.path(a[3], "table_country_trajectories.csv"))

w <- dcast(d, country ~ year, value.var = "mean")
ann <- function(colFrom, colTo, yrs) (w[[as.character(colTo)]] - w[[as.character(colFrom)]]) / yrs
relann <- function(colFrom, colTo, yrs) 100 * (log(w[[as.character(colTo)]]) - log(w[[as.character(colFrom)]])) / yrs
win <- w[, .(country,
             pm1990 = `1990`, pm2000 = `2000`, pm2010 = `2010`, pm2011 = `2011`, pm2012 = `2012`,
             pm2013 = `2013`, pm2017 = `2017`, pm2020 = `2020`, pm2023 = `2023`,
             d13_23_yr = ann(2013, 2023, 10), rel13_23_pct_yr = relann(2013, 2023, 10),
             d90_00_yr = ann(1990, 2000, 10), rel90_00_pct_yr = relann(1990, 2000, 10),
             d00_10_yr = ann(2000, 2010, 10), rel00_10_pct_yr = relann(2000, 2010, 10),
             d10_13_yr = ann(2010, 2013, 3))]

# 各国自身 2013 年前最优十年（1990-2003 起始，滑动）
best <- lapply(win$country, function(cc) {
  z <- d[country == cc][order(year)]
  yrs <- z$year; s <- z$mean
  ok <- which(yrs <= 2013 - 10)
  if (!length(ok)) return(data.table(country = cc, best_start = NA_integer_, best_d_yr = NA_real_))
  cand <- data.table(start = yrs[ok], d_yr = sapply(ok, function(i) (s[i + 10] - s[i]) / 10))
  k <- which.min(cand$d_yr)
  data.table(country = cc, best_start = cand$start[k], best_d_yr = cand$d_yr[k])
})
win <- merge(win, rbindlist(best), by = "country", all.x = TRUE)
setorder(win, d13_23_yr)
fwrite(win, file.path(a[3], "table_policy_windows.csv"))

cat("\n== 各国 2013→2023 年均降幅（µg/m³/年，升序）==\n")
tab1 <- win[, .(country, pm2013, pm2023, d13_23_yr = round(d13_23_yr, 2),
                rel13_23_pct_yr = round(rel13_23_pct_yr, 2), best_start, best_d_yr = round(best_d_yr, 2))]
print(tab1)
cat("\n== 历史窗口对照（US/德/英/日/韩 vs 中国 2013-2023）==\n")
tab2 <- win[country %in% c("United States", "Germany", "United Kingdom", "France", "Italy", "Poland",
                           "Japan", "South Korea", "China", "India")]
print(tab2[, .(country, d90_00_yr = round(d90_00_yr, 2), d00_10_yr = round(d00_10_yr, 2),
               d10_13_yr = round(d10_13_yr, 2), d13_23_yr = round(d13_23_yr, 2))][order(d13_23_yr)])

# 与既有全国序列的一致性探针（应为 0 差）
for (k in c(4, 5)) if (length(a) >= k && file.exists(a[k])) {
  e <- fread(a[k]); cc <- if (k == 4) "China" else "India"
  for (yy in c(2013, 2020, 2023)) {
    ref <- d[country == cc & year == yy]$mean
    got <- e[year == yy][[grep("^pm$|^mean$", names(e))[1]]]
    cat(sprintf("consistency %s %d: this=%s file=%s diff=%.4g\n", cc, yy,
                format(ref, digits = 8), format(got, digits = 8), ref - got))
  }
}
