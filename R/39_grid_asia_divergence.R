# 39_grid_asia_divergence.R —— A2：GBD 网格 PM 暴露 vs ACAG 卫星 V6.GL.03，亚洲跨国对照
# 目的：2013 年锚定分歧（GBD 51.7 vs 卫星 44.6）是中国特有还是两产品系统性？
# 口径：NE 10m admin-1 溶解到国家，面积加权均值（两产品同口径），重合年份 2011/2012/2013/2017
# 用法: Rscript R/39_grid_asia_divergence.R <gbd_tif_dir> <acag_gl_dir> <ne_shp> <out_csv>

suppressPackageStartupMessages({ library(terra); library(sf); library(exactextractr); library(data.table) })
terraOptions(progress = 0)
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 4) stop("usage: Rscript R/39_grid_asia_divergence.R <gbd_tif_dir> <acag_gl_dir> <ne_shp> <out_csv>")
dir.create(dirname(a[4]), recursive = TRUE, showWarnings = FALSE)

ISO <- c(CHN = "China", IND = "India", JPN = "Japan", KOR = "South Korea", PRK = "North Korea",
         VNM = "Viet Nam", THA = "Thailand", IDN = "Indonesia", PHL = "Philippines",
         PAK = "Pakistan", BGD = "Bangladesh", MMR = "Myanmar", MYS = "Malaysia",
         NPL = "Nepal", KHM = "Cambodia", LAO = "Laos", MNG = "Mongolia")
prov <- st_read(a[3], quiet = TRUE)
prov <- prov[prov$adm0_a3 %in% names(ISO), c("adm0_a3", "geometry")]
stopifnot(all(names(ISO) %in% unique(prov$adm0_a3)))
cty <- lapply(names(ISO), function(k) {
  g <- st_union(st_geometry(prov[prov$adm0_a3 == k, ]))
  st_sf(adm0 = k, country = ISO[[k]], geometry = g)
})
cty <- st_make_valid(st_transform(do.call(rbind, cty), st_crs(4326)))
stopifnot(all(st_is_valid(cty)), nrow(cty) == length(ISO))

prep <- function(r, tag) {
  if (nlyr(r) > 1) r <- r[[2]]
  names(r) <- "pm"
  cn <- crs(r, describe = TRUE)$name
  if (is.na(cn) || !nzchar(cn)) crs(r) <- "EPSG:4326"
  r[r < 0 | r > 1000] <- NA
  area_w <- cellSize(r); names(area_w) <- "area"
  data.table(country = cty$country, product = tag,
             pm = exact_extract(r, cty, "weighted_mean", weights = area_w, progress = FALSE))
}

res <- list()
tifs <- sort(list.files(a[1], pattern = "_PM_[0-9]{4}_Y[0-9]+M[0-9]+D[0-9]+[.]TIF$", full.names = TRUE))
tifs <- tifs[!grepl("_PM_2023_", basename(tifs))]   # 该记录的 2023 年 GeoTIFF 损坏（地理配准转置，见补充材料附录 3），跳过
for (f in tifs) {
  yr <- as.integer(sub(".*_PM_([0-9]{4})_.*", "\\1", basename(f)))
  res[[length(res) + 1L]] <- prep(rast(f), "GBD")[, year := yr]
  nc <- file.path(a[2], sprintf("V6GL03.CNNPM25.0p10.GL.%d01-%d12.nc", yr, yr))
  if (file.exists(nc)) res[[length(res) + 1L]] <- prep(rast(nc), "ACAG")[, year := yr]
}
d <- rbindlist(res)
w <- dcast(d, country + year ~ product, value.var = "pm")
w[, diff := GBD - ACAG]
setorder(w, year, country)
fwrite(w, a[4])

cat("== 各年跨国对比（面积加权 µg/m³）==\n")
print(w[, .(n = .N, cor = round(cor(GBD, ACAG), 3), mean_gbd = round(mean(GBD), 1),
            mean_acag = round(mean(ACAG), 1), mean_diff = round(mean(diff), 1),
            med_diff = round(median(diff), 1)), by = year])
cat("\n== 2013 锚定年：各国 GBD−ACAG 差（中国排位）==\n")
r13 <- w[year == 2013][order(-abs(diff))]
print(r13[, .(country, GBD = round(GBD, 1), ACAG = round(ACAG, 1), diff = round(diff, 1))])
cat(sprintf("中国 |diff| 排位：%d / %d\n", which(r13$country == "China"), nrow(r13)))
cat("\n== 2012（GBD 东部异常年）==\n")
print(w[year == 2012][order(-abs(diff)), .(country, GBD = round(GBD, 1), ACAG = round(ACAG, 1), diff = round(diff, 1))])
