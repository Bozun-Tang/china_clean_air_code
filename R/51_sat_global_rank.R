# 51_sat_global_rank.R —— 补4：卫星暴露源下的排名是否成立（ACAG 全球网格 2013/2023，面积加权，全部 NE 国家单元）
# 报告：中国在全部 NE 国家/地区中的排名；GBD 前十降幅对手的卫星口径对照
# 用法: Rscript R/51_sat_global_rank.R <acag_gl_dir> <ne_shp> <out_csv>

suppressPackageStartupMessages({ library(terra); library(sf); library(exactextractr); library(data.table) })
terraOptions(progress = 0)
a <- commandArgs(trailingOnly = TRUE)
prov <- st_read(a[2], quiet = TRUE)
prov <- st_make_valid(prov[, c("adm0_a3", "geometry")])
isos <- sort(unique(prov$adm0_a3))
cat("NE 国家/地区单元:", length(isos), "\n")
cty <- do.call(rbind, lapply(isos, function(k) st_sf(adm0 = k, geometry = st_union(st_geometry(prov[prov$adm0_a3 == k, ])))))
cty <- st_make_valid(st_transform(cty, st_crs(4326)))
vals <- lapply(c(2013, 2023), function(y) {
  r <- rast(file.path(a[1], sprintf("V6GL03.CNNPM25.0p10.GL.%d01-%d12.nc", y, y)))
  r[r < 0 | r > 1000] <- NA
  aw <- cellSize(r); names(aw) <- "area"
  data.table(adm0 = cty$adm0, year = y, pm = exact_extract(r, cty, "weighted_mean", weights = aw, progress = FALSE))
})
v <- dcast(rbindlist(vals), adm0 ~ year, value.var = "pm")
setnames(v, c("adm0", "y13", "y23"))
v[, ann := (y23 - y13) / 10]
setorder(v, ann)
fwrite(v, a[3])
cat("== 卫星口径（面积加权）全部单元 Top 12 ==\n")
print(v[1:12, .(adm0, y13 = round(y13, 1), y23 = round(y23, 1), ann = round(ann, 2))])
cat(sprintf("\n中国卫星排名：%d / %d（ann = %.2f）\n", which(v$adm0 == "CHN"), nrow(v), v[adm0 == "CHN"]$ann))
rival <- c(SGP = "Singapore", BEL = "Belgium", LUX = "Luxembourg", MKD = "North Macedonia",
           SVK = "Slovakia", CZE = "Czechia", POL = "Poland", FRA = "France", LBY = "Libya")
cat("\n== GBD 前十对手的卫星口径 ==\n")
print(v[adm0 %in% names(rival), .(gbd_name = rival[adm0], iso = adm0, y13 = round(y13, 1), y23 = round(y23, 1), ann = round(ann, 2))])
