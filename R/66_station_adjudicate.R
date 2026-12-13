# 66_station_adjudicate.R —— 4.3 地面站裁决：PANGAEA 均一化国控站点（2015–2019）→ 省人口加权国均序列
#   三源对照（GBD PW / 卫星 PW / 站点）＋2013 基线裁决（74 城 2013=72、2015=55 作桥）
#   关键假设（打印声明）：74 城→全国站网的覆盖偏差在 2013↔2015 稳定；74 城偏高（大城市、东部），故 2013 裁决值偏保守（低估）
# 用法: Rscript R/66_station_adjudicate.R <pangaea_dir> <out_csv>

suppressMessages({ library(data.table); library(sf) })
a <- commandArgs(trailingOnly = TRUE)
gl <- fread(file.path(a[1], "Goelocation.txt"), skip = 4, sep = "\t", header = FALSE)
gl <- gl[, c(1, 3, 5)]
setnames(gl, c("Site_ID", "Latitude", "Longitude"))
gl[, `:=`(lat = as.numeric(trimws(Latitude)), lon = as.numeric(trimws(Longitude)))][
  , Site_ID := trimws(Site_ID)]
gl <- gl[is.finite(lat) & is.finite(lon)]
dm <- fread(file.path(a[1], "Homogenized_PM25_data.txt"), skip = 4, sep = "\t", header = TRUE)
setnames(dm, 1, "date")
dm[, date := as.Date(trimws(as.character(date)))]
idcols <- intersect(names(dm)[-1], gl$Site_ID)
cat(sprintf("站点：%d 坐标 / %d 数据列 / 交集 %d | 日期 %s–%s\n",
            nrow(gl), ncol(dm) - 1, length(idcols), min(dm$date), max(dm$date)))
dm <- dm[, c("date", idcols), with = FALSE]
ann <- dm[, lapply(.SD, function(v) if (sum(is.finite(v)) >= 0.75 * .N) mean(v, na.rm = TRUE) else NA_real_),
          by = .(year = as.integer(format(date, "%Y"))), .SDcols = idcols]
# ---- 省界归属 ----
shp <- st_read("data_raw/boundaries/ne_10m_admin_1/ne_10m_admin_1_states_provinces.shp", quiet = TRUE)
shp <- shp[grepl("China", shp$admin, ignore.case = TRUE), ]
pts <- st_as_sf(gl[, .(Site_ID, lat, lon)], coords = c("lon", "lat"), crs = 4326)
prov <- st_join(pts, shp[, c("name", "geonunit")], join = st_intersects)
gl2 <- merge(gl[, .(Site_ID)], st_drop_geometry(prov), by = "Site_ID", all.x = TRUE)
cat(sprintf("省界匹配：%d/%d 站有省名\n", sum(!is.na(gl2$name)), nrow(gl2)))
# ---- 省人口权重（ACAG REGIONAL 自带，逐年）----
off <- fread("data_raw/acag_v6gl03_c0p10/ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv")
setnames(off, c("Region", "Year", "Total Population [million people]"), c("prov", "year", "pop_m"))
off <- off[!is.na(pop_m), .(prov, year, pop_m)]
# NE 的 name 是英文省名 → 用 ACAG 省名直接匹配站名不行；用中文省名？NE admin1 name 中文在 name_zh 列（若有）
shp_cn <- st_read("data_raw/boundaries/ne_10m_admin_1/ne_10m_admin_1_states_provinces.shp", quiet = TRUE)
cn_col <- if ("name_zh" %in% names(shp_cn)) "name_zh" else "name"
st_prov <- as.data.table(st_drop_geometry(prov)[, c("Site_ID", "name")])
setnames(st_prov, "name", "prov")
# NE 英文省名 → ACAG 名归一（ACAG=Anhui/Beijing/...；NE 有民族后缀与旧拼法）
st_prov[, prov := gsub(" (Uygur|Uyghur|Hui|Zhuang)", "", prov)]
st_prov[prov == "Nei Mongol", prov := "Inner Mongolia"]
st_prov[prov == "Xizang", prov := "Tibet"]
pop_long <- off[year %in% 2015:2019]
pw_nat <- function(yy) {
  s_ids <- names(ann)[!is.na(ann[year == yy, -1])] |> (\(x) as.character(x))()
  m <- merge(st_prov[, .(Site_ID, prov)], data.table(Site_ID = s_ids, pm = as.numeric(ann[year == yy, ..s_ids])), by = "Site_ID")
  m <- merge(m, pop_long[year == yy, .(prov, pop_m)], by = "prov")
  if (yy == 2015) cat(sprintf("诊断：站网 %d 站，省人口匹配 %d 站，覆盖 %d/31 省\n",
                              length(s_ids), sum(is.finite(m$pop_m)), uniqueN(m[is.finite(pop_m)]$prov)))
  m[!is.na(pm) & is.finite(pm), sum(pm * pop_m) / sum(pop_m)]
}
sta <- data.table(year = 2015:2019, station_pw = sapply(2015:2019, pw_nat))
gbd <- fread("data_processed/gbd2023/expo_national_gbd.csv")[year %in% 2015:2019, .(year, gbd = pm)]
sat <- fread("data_processed/gbd2023/expo_national_satpw.csv")[year %in% 2015:2019, .(year, sat = pm)]
mee <- data.table(year = 2015:2019, mee_city = c(NA, 47, 43, 39, 36))   # 2015=74城55 另列
cmp <- Reduce(function(x, y) merge(x, y, by = "year"), list(sta, gbd, sat, mee))
cmp[, `:=`(station_minus_gbd = station_pw - gbd, station_minus_sat = station_pw - sat)]
cat("\n== 三源对照（µg/m³；station=省人口加权站网）==\n"); print(cmp[, lapply(.SD, function(v) round(v, 1))])
# ---- 2013 裁决 ----
r15 <- cmp[year == 2015]$station_pw / 55
adj13 <- 72 * r15
cat(sprintf("\n== 2013 基线裁决 ==\n2015 站网 %.1f vs 74城官方 55 → 覆盖比 %.3f\n2013: 74城 72 × %.3f = %.1f（GBD 51.7；卫星 49.4）\n",
            cmp[year == 2015]$station_pw, r15, r15, adj13))
cat("声明：74 城→全国覆盖偏差设为 2013↔2015 稳定；74 城偏污染（大城市/东部），若 2013 偏差更大，真实全国值更高——裁决值为保守下界。\n")
fwrite(cmp, a[2])
fwrite(data.table(year = 2013, station_adjudicated = adj13, gbd = 51.7, sat = 49.4), sub("[.]csv$", "_2013.csv", a[2]))
