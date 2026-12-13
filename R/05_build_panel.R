# 05_build_panel.R —— 构建省年面板：暴露（面积加权、官方逐年人口加权）+ 政策目标 + 处理变量 + 杠杆表
# 输出: data_processed/province_year_v1.csv, data_processed/leverage_table.csv

suppressPackageStartupMessages(library(data.table))

ne <- fread("data_processed/pm_province_area_ne_v6gl03.csv")
dv <- fread("data_processed/pm_province_area_datav_v6gl03.csv")[, .(adcode, year, pm_area_datav = pm_area)]
off <- fread("data_raw/acag_v6gl03_c0p10/ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv")
setnames(off, c("Region", "Year", "Population-Weighted PM2.5 [ug/m3]", "Geographic-Mean PM2.5 [ug/m3]"),
             c("name", "year", "pm_pw_official", "pm_geo_official"))
pol <- fread("data_processed/policy_targets.csv", na.strings = c(""))
xw <- fread("data_meta/province_crosswalk.csv", encoding = "UTF-8")

pan <- merge(ne[, .(adcode, name, year, pm_area, area_km2)], dv, by = c("adcode", "year"), all.x = TRUE)
pan <- merge(pan, off[, .(name, year, pm_pw_official, pm_geo_official)], by = c("name", "year"), all.x = TRUE)
pan <- merge(pan, pol[, .(adcode, pm25_target, pm10_target)], by = "adcode", all.x = TRUE)
pan <- merge(pan, xw[, .(adcode, name_cn, region_group)], by = "adcode", all.x = TRUE)
stopifnot(nrow(pan) == 31 * 27, !anyNA(pan$pm_pw_official), !anyNA(pan$pm_area), !anyNA(pan$region_group))
stopifnot(all(is.na(pan$pm25_target) | pan$pm25_target > 0),          # PM2.5 目标要么缺失要么为正
          all(is.na(pan$pm25_target) == !is.na(pan$pm10_target)))     # 每省恰好考核 PM2.5 或 PM10 之一

pan[, k := year - 2013]
pan[, d_resp := fifelse(is.na(pm25_target), 0, pm25_target) / 100]      # PM2.5 目标（比例）；广东按责任书省级口径 15%
pan[, `:=`(d_resp10 = d_resp * 10,                                        # 每 10 个百分点的目标
           d_bin    = as.numeric(!is.na(pm25_target) & pm25_target > 0),  # 是否设有 PM2.5 目标
           tier = factor(fifelse(is.na(pm25_target), "none", paste0("t", pm25_target)),
                         levels = c("none", "t10", "t15", "t20", "t25")),
           pm10_t   = fifelse(is.na(pm10_target), NA_real_, pm10_target),  # 仅 PM10 考核省的目标
           d_pm10   = fifelse(is.na(pm10_target), 0, pm10_target) / 10)]
setorder(pan, adcode, year)
fwrite(pan, "data_processed/province_year_v1.csv")
cat("panel rows:", nrow(pan), "| provinces:", uniqueN(pan$adcode), "| years:", min(pan$year), "-", max(pan$year), "\n")
print(pan[year == 2013, .(n = .N), by = tier])

# ---- 杠杆表：连续处理 DID 中各省对估计量的杠杆 ----
lev <- function(D) {
  Db <- mean(D); S <- sum((D - Db)^2); L <- (D - Db) / S; Lp <- L[L > 0]
  list(L = L, S = S, neff = sum(Lp)^2 / sum(Lp^2))
}
u <- unique(pan[, .(adcode, name, region_group, d_resp, d_bin)])
l1 <- lev(u$d_resp); l2 <- lev(u$d_bin)
lt <- u[, .(adcode, name, region_group, d_resp, leverage_resp = l1$L, d_bin, leverage_bin = l2$L)]
lt[, `:=`(share_resp = fifelse(leverage_resp > 0, leverage_resp / sum(leverage_resp[leverage_resp > 0]), 0),
          share_bin  = fifelse(leverage_bin > 0, leverage_bin / sum(leverage_bin[leverage_bin > 0]), 0))]
fwrite(lt, "data_processed/leverage_table.csv")
cat(sprintf("\n责任书连续口径: 有效处理省份数 = %.2f | 京津冀占处理侧杠杆 = %.1f%% | 京沪 = %.1f%%\n",
            l1$neff, 100 * lt[region_group == "京津冀", sum(share_resp)], 100 * lt[name %in% c("Beijing", "Shanghai"), sum(share_resp)]))
cat(sprintf("二分类口径    : 有效处理省份数 = %.2f | 京津冀占处理侧杠杆 = %.1f%%\n",
            l2$neff, 100 * lt[region_group == "京津冀", sum(share_bin)]))
print(lt[d_resp > 0, .(name, d_resp, share_resp = round(100 * share_resp, 1), share_bin = round(100 * share_bin, 1))][order(-share_resp)])
