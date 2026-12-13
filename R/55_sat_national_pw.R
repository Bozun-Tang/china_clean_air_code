# 55_sat_national_pw.R —— 补一6：卫星全国序列从"省级简单平均"改为 ACAG 产品自身人口权重的全国聚合
#   权重 = ACAG REGIONAL 年度文件自带的逐年省人口（Total Population [million]），与产品口径完全一致
#   产出 data_processed/gbd2023/expo_national_satpw.csv；打印关键年对照、斜率、Table 4 卫星列
# 用法: Rscript R/55_sat_national_pw.R
suppressPackageStartupMessages(library(data.table))

off <- fread("data_raw/acag_v6gl03_c0p10/ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv")
setnames(off, c("Region", "Year", "Population-Weighted PM2.5 [ug/m3]", "Total Population [million people]"),
             c("name", "year", "pm_pw", "pop_m"))
off <- off[!is.na(pm_pw) & !is.na(pop_m)]
stopifnot(off[, uniqueN(name)] == 31)

nat <- off[, .(pm = sum(pm_pw * pop_m) / sum(pop_m), pop_million = sum(pop_m)), by = year][order(year)]
eq  <- off[, .(pm_eq = mean(pm_pw)), by = year]
nat <- eq[nat, on = "year"]
fwrite(nat[, .(year, pm)], "data_processed/gbd2023/expo_national_satpw.csv")

cat("== 全国序列对照（ACAG 人口加权 vs 省级简单平均）==\n")
print(nat[year %in% c(1998, 2011, 2012, 2013, 2017, 2019, 2020, 2023)][
  , .(year, pw = round(pm, 1), eq = round(pm_eq, 1), d = round(pm - pm_eq, 1), pop = round(pop_million, 0))])
s <- nat[year %in% c(2013, 2023)]
cat(sprintf("\n卫星(人口加权) 2013→2023: %.1f → %.1f（降幅 %.1f，斜率 %.2f/yr）\n",
    s[year == 2013]$pm, s[year == 2023]$pm, s[year == 2013]$pm - s[year == 2023]$pm,
    (s[year == 2023]$pm - s[year == 2013]$pm) / 10))
cat("GBD 官方对照: 51.7 → 32.0（斜率 −1.98）\n")
cat("\n== Table 4 卫星列（新口径）==\n")
print(nat[year %in% c(2011, 2013, 2017, 2020, 2023)][, .(year, pm = round(pm, 1))])
cat("\n== 与 GBD 的差（PW 口径）==\n")
g <- fread("data_processed/gbd2023/expo_national_gbd.csv")[, .(year, gbd = pm)]
print(g[nat, on = "year"][year %in% c(2011, 2013, 2017, 2020, 2023)][, .(year, sat = round(pm, 1), gbd = round(gbd, 1), d = round(pm - gbd, 1))])
