# 34_gbd_tif_provinces.R —— GBD 2023 网格 PM 暴露（GeoTIFF）提取省级均值，与卫星面积加权序列对比
# 目的：(1) 修复卫星 2012 东部基线异常问题下的目标对比；(2) GBD vs 卫星省级差异图谱
# 口径：面积加权（与卫星 pm_area 同口径）；Natural Earth 10m 边界（与 03 号脚本一致）
# 用法: Rscript R/34_gbd_tif_provinces.R <tif_dir> <sat_area_csv> <out_dir>

suppressPackageStartupMessages({ library(terra); library(sf); library(exactextractr); library(data.table) })
terraOptions(progress = 0)
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("usage: Rscript R/34_gbd_tif_provinces.R <tif_dir> <sat_csv> <out_dir>")
dir.create(a[3], recursive = TRUE, showWarnings = FALSE)

xwalk <- fread("data_meta/province_crosswalk.csv", encoding = "UTF-8")
xwalk <- xwalk[region_group != "不纳入"]
prov <- st_read("data_raw/boundaries/ne_10m_admin_1/ne_10m_admin_1_states_provinces.shp", quiet = TRUE)
prov <- prov[prov$adm0_a3 == "CHN" & prov$name %in% xwalk$name_ne, c("name", "geometry")]
prov$adcode <- xwalk$adcode[match(prov$name, xwalk$name_ne)]
prov$name_en_acag <- xwalk$name_en_acag[match(prov$adcode, xwalk$adcode)]
prov <- st_make_valid(st_transform(prov, st_crs(4326)))
stopifnot(nrow(prov) == 31, all(st_is_valid(prov)))

files <- sort(list.files(a[1], pattern = "_PM_[0-9]{4}_Y[0-9]+M[0-9]+D[0-9]+[.]TIF$", full.names = TRUE, ignore.case = TRUE))
files <- files[!grepl("_PM_2023_", basename(files))]   # 该记录的 2023 年 GeoTIFF 损坏（地理配准转置，见补充材料附录 3），跳过
stopifnot(length(files) > 0)
res <- list()
for (f in files) {
  r <- rast(f)
  if (nlyr(r) > 1) { cat(sprintf("%s: %d layers (%s) — using layer 2\n", basename(f), nlyr(r), paste(names(r), collapse = ","))); r <- r[[2]] }
  names(r) <- "pm"
  yr <- as.integer(sub(".*_PM_([0-9]{4})_.*", "\\1", basename(f)))
  crsname <- crs(r, describe = TRUE)$name
  if (is.na(crsname) || !nzchar(crsname)) { crs(r) <- "EPSG:4326"; cat(basename(f), ": CRS undefined, set EPSG:4326\n") }
  else if (!grepl("WGS 84|CRS84|longlat|lon/lat", crsname, ignore.case = TRUE)) {
    cat(basename(f), ": CRS =", crsname, "— assuming lon/lat\n")
  }
  if (yr == 2013) cat(sprintf("GBD grid %dx%d | res %.4f deg\n", dim(r)[1], dim(r)[2], res(r)[1]))
  n_neg <- global(r < 0, "sum", na.rm = TRUE)[1, 1]
  r[r < 0 | r > 1000] <- NA
  area_w <- cellSize(r); names(area_w) <- "area"
  res[[length(res) + 1L]] <- data.table(
    adcode = prov$adcode, name = prov$name_en_acag, year = yr,
    pm_area_gbd = exact_extract(r, prov, "weighted_mean", weights = area_w, progress = FALSE))
  if (n_neg > 0) cat(sprintf("  %d: %d non-positive cells set NA\n", yr, round(n_neg)))
}
g <- rbindlist(res)

sat <- fread(a[2])[year %in% unique(g$year)]
m <- merge(g, sat[, .(adcode, year, pm_area_sat = pm_area, name_cn = name)], by = c("adcode", "year"), all.x = TRUE)
m[, diff := pm_area_gbd - pm_area_sat]
fwrite(m, file.path(a[3], "gbd_vs_sat_province_years.csv"))

cat("\n== 关键年 GBD 网格 vs 卫星（面积加权，31 省均值与差异分布）==\n")
print(m[, .(mean_gbd = round(mean(pm_area_gbd), 1), mean_sat = round(mean(pm_area_sat), 1),
            mean_diff = round(mean(diff), 1), max_abs_diff = round(max(abs(diff)), 1)), by = year][order(year)])
cat("\n== 2012 基线问题省（卫星异常的东部）== \n")
print(m[year == 2012 & adcode %in% c(110000, 120000, 310000, 320000, 330000, 130000),
        .(name_cn, gbd = round(pm_area_gbd, 1), sat = round(pm_area_sat, 1), diff = round(diff, 1))])
cat("\n== 2013 同省对比 ==\n")
print(m[year == 2013 & adcode %in% c(110000, 120000, 310000, 320000, 330000, 130000),
        .(name_cn, gbd = round(pm_area_gbd, 1), sat = round(pm_area_sat, 1), diff = round(diff, 1))])
