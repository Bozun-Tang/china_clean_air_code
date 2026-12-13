# 89_rank_pop50m.R —— 204 国与地区的暴露降幅排名，限定在 2023 年人口 5000 万及以上的国家（正文 Results 3.2、图 3B、附录 2）
#
# 读三样现成的东西：R/48 的 204 国降幅表、GBD 204 地点与世行经济体的对应表（py/gbd204_iso3.py）、
# 世行人口 SP.POP.TOTL（py/fetch_worldbank.py --pop → data_processed/wb_population_2023.csv）；
# 再从 GHDx 的 PM 汇总表取 2013、2023 两年的 95% 区间，按 R/50 的做法（各国各年按公布区间独立正态抽样，B = 10,000）
# 算组内“中国排第一”的概率。阈值敏感性同时给出 2500 万、1 亿、2·5 亿三档，写进 rank_pop50m_summary.csv。
# 用法: Rscript R/89_rank_pop50m.R            （项目根目录）

suppressMessages(library(data.table))
od <- "output/global_exposure"
xw <- fread("data_meta/gbd204_iso3_worldbank.csv")
pop <- fread("data_processed/wb_population_2023.csv")
rk <- fread(file.path(od, "country204_decline_ranking.csv"))
stopifnot(nrow(xw) == 204L, nrow(rk) == 204L, !anyDuplicated(rk$location_id), all(rk$location_id %in% xw$location_id),
          !anyDuplicated(pop$iso3), all(!is.na(pop$population)), all(pop$population > 0))

pm <- fread("data_raw/gbd2023/ghdx_pm_x/IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV")
d <- pm[location_id %in% rk$location_id & year_id %in% c(2013, 2023),
        .(location_id, year = year_id, m = mean, s = (upper - lower) / 3.92)]          # 95% 区间 → 标准差（同 R/50）
w <- dcast(d, location_id ~ year, value.var = c("m", "s"))
w[, `:=`(ann = (m_2023 - m_2013) / 10, se = sqrt(s_2013^2 + s_2023^2) / 10)]            # ann：年均变化（下降为负）
stopifnot(nrow(w) == 204L, all(is.finite(w$se)))

g <- merge(rk[, .(location_id, location_name)], xw[, .(location_id, iso3)], by = "location_id")
g <- merge(g, pop[, .(iso3, population_2023 = population)], by = "iso3", all.x = TRUE)
g <- merge(g, w[, .(location_id, se)], by = "location_id")
g[, pm2013 := rk$y13[match(location_id, rk$location_id)]][, pm2023 := rk$y23[match(location_id, rk$location_id)]]
g[, ann := (pm2023 - pm2013) / 10]                  # 年均变化（下降为负），与 R/48 的 ann 逐行一致
stopifnot(abs(g[location_id == 6]$pm2013 - 51.75) < 0.01, abs(g[location_id == 6]$pm2023 - 31.99) < 0.01,
          max(abs(g$ann - rk$ann[match(g$location_id, rk$location_id)])) < 1e-9)
nowb <- g[is.na(iso3) | nzchar(iso3) == FALSE][order(location_id)]   # 不在世行经济体清单里的 GBD 地点：没有人口数，进不了分组（附录 2 如实列出）
stopifnot(nrow(nowb) == 4L, all(c("Taiwan (Province of China)", "Cook Islands", "Niue", "Tokelau") %in% nowb$location_name))

setorder(g, ann)
g[, rank_204 := .I]                                 # 全部 204 个国家与地区里按点估计的位次（1 = 降幅最大）
g[, in_pop50 := !is.na(population_2023) & population_2023 >= 50e6]
big <- g[in_pop50 == TRUE]
big[, rank_in_group := .I]
stopifnot(big[1]$location_id == 6L, big[1]$rank_204 == 1L, !is.na(big$population_2023))

p_first <- function(x) {                            # P(组内没有一个国家的降幅比中国大)，同 R/50 的独立正态抽样
  set.seed(20261204)
  cn <- x[location_id == 6L]; oth <- x[location_id != 6L]
  dcn <- rnorm(1e4, cn$ann, cn$se)
  D <- t(sapply(seq_len(nrow(oth)), function(i) rnorm(1e4, oth$ann[i], oth$se[i])))
  mean(colSums(D < rep(dcn, each = nrow(D))) == 0L)
}
p50 <- p_first(big)
p_first_se <- sqrt(p50 * (1 - p50) / 1e4)
thr <- rbindlist(lapply(c(25e6, 50e6, 100e6, 250e6), function(t) {
  x <- g[!is.na(population_2023) & population_2023 >= t]
  data.table(threshold_millions = t / 1e6, n_countries = nrow(x), P_china_first = p_first(x), runner_up = x[rank_204 == min(rank_204[location_id != 6L])]$location_name)
}))
stopifnot(thr[threshold_millions == 50]$n_countries == nrow(big), all(thr$P_china_first > 0.999))

out <- big[, .(location_id, location_name, iso3, population_2023, pm2013, pm2023, ann, se, rank_in_group, rank_204)]
fwrite(out, file.path(od, "rank_pop50m.csv"))
sm <- data.table(
  metric = c("n_countries_pop_50m_or_more", "P(China ranks first | countries of 50 million or more)", "MC standard error of P",
             "runner-up in the group", "runner-up annualised change (ug/m3/yr)", "next largest annualised change in the group",
             "China annualised change (ug/m3/yr)", "GBD locations without a World Bank population"),
  value = c(nrow(big), sprintf("%.4f", p50), sprintf("%.4f", p_first_se), big[2]$location_name, sprintf("%.3f", big[2]$ann),
            sprintf("%.3f", big[3]$ann), sprintf("%.3f", big[1]$ann), paste(nowb$location_name, collapse = "; ")))
fwrite(sm, file.path(od, "rank_pop50m_summary.csv"))
fwrite(thr, file.path(od, "rank_pop50m_thresholds.csv"))
print(sm, nrows = 20); print(thr)
print(big[order(rank_in_group), .(rank = rank_in_group, country = location_name, pop_millions = round(population_2023 / 1e6, 1),
                                  pm2013 = round(pm2013, 1), pm2023 = round(pm2023, 1), ann = round(ann, 2), se = round(se, 3))], nrows = 40)
