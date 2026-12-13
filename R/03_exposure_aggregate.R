# 03_exposure_aggregate.R —— 把年度 PM2.5 栅格聚合到省级
# 输出：面积加权均值（权重 = 像元面积）；给定人口栅格时同时输出固定人口加权均值
# 用法: Rscript R/03_exposure_aggregate.R <pm_dir> <file_regex> <out_csv> [pop_tif|-] [ne|datav]
# 聚合方式：exactextractr 内置操作（多边形与栅格精确求交），已与 terra::extract 在北京上独立验算一致。
# 质控规则：栅格负值（产品填充值 -999 等）一律按缺测处理；
#           边界默认用 Natural Earth 10m（几何有效；海南仅本岛），阿里云 DataV 作敏感性对照
#           （DataV 多边形有自相交，必须用平面几何模式 GEOS 修正，球面模式会得到错误形状）。

suppressPackageStartupMessages({ library(terra); library(sf); library(exactextractr); library(data.table) })
terraOptions(progress = 0)
a <- commandArgs(trailingOnly = TRUE)
pm_dir <- a[1]; file_regex <- a[2]; out_csv <- a[3]
pop_tif <- if (length(a) >= 4 && nzchar(a[4]) && a[4] != "-") a[4] else NA_character_
bsrc <- if (length(a) >= 5 && nzchar(a[5])) a[5] else "ne"

# ---- 省级边界：大陆 31 省 ----
xwalk <- fread("data_meta/province_crosswalk.csv", encoding = "UTF-8")
xwalk <- xwalk[region_group != "不纳入"]
if (bsrc == "ne") {
  prov <- st_read("data_raw/boundaries/ne_10m_admin_1/ne_10m_admin_1_states_provinces.shp", quiet = TRUE)
  prov <- prov[prov$adm0_a3 == "CHN" & prov$name %in% xwalk$name_ne, c("name", "geometry")]
  prov$adcode <- xwalk$adcode[match(prov$name, xwalk$name_ne)]
} else if (bsrc == "datav") {
  prov <- st_read("data_raw/boundaries/datav_100000_full.json", quiet = TRUE)
  prov <- prov[!is.na(prov$adcode) & prov$adcode %in% xwalk$adcode, c("adcode", "name", "geometry")]
  sf_use_s2(FALSE)                                   # 平面几何：见上方说明
} else stop("boundary source must be 'ne' or 'datav'")
prov$name_en_acag <- xwalk$name_en_acag[match(prov$adcode, xwalk$adcode)]
prov <- st_make_valid(st_transform(prov, st_crs(4326)))
stopifnot(nrow(prov) == 31, !anyNA(prov$name_en_acag), all(st_is_valid(prov)))
cat("boundaries:", bsrc, "| provinces:", nrow(prov), "| all geometries valid: TRUE\n")

# ---- 人口权重栅格（可选）：按求和方式聚合到 PM 网格，核对总量守恒 ----
pop_raw <- NULL
if (!is.na(pop_tif)) {
  pop_raw <- rast(pop_tif)
  cat("population raster:", paste(dim(pop_raw), collapse = " x "), "| CRS:", crs(pop_raw, describe = TRUE)$name, "\n")
  v <- values(pop_raw[[1]]); n_na <- sum(is.na(v)); v[is.na(v)] <- 0     # 无数据区按 0 人处理
  pop_raw <- setValues(rast(pop_raw), v)
  pop_total_raw <- sum(v)
  cat(sprintf("population total in raw raster: %.3f million (NA cells set to 0: %d)\n", pop_total_raw / 1e6, n_na))
}

files <- sort(list.files(pm_dir, pattern = paste0(file_regex, "[.]nc$"), full.names = TRUE))
stopifnot(length(files) > 0)
res <- list(); k <- 0
for (f in files) {
  r <- rast(f); names(r) <- "pm"
  yr <- as.integer(sub(".*[.](19|20)([0-9]{2})01-.*", "\\1\\2", basename(f)))
  stopifnot(grepl("WGS 84|CRS84|longlat|lon/lat", crs(r, describe = TRUE)$name, ignore.case = TRUE))
  n_neg <- global(r < 0, "sum", na.rm = TRUE)[1, 1]          # 填充值（如 -999）与不可能的负浓度
  r[r < 0] <- NA
  if (n_neg > 0) cat(sprintf("  %d: %d negative cells set to NA\n", yr, round(n_neg)))
  area_w <- cellSize(r); names(area_w) <- "area"          # km2
  ones <- init(r, 1); names(ones) <- "one"
  valid1 <- mask(ones, r)                                 # 1 where PM is available
  row <- data.table(adcode = prov$adcode, name = prov$name_en_acag, year = yr,
                    pm_area = exact_extract(r, prov, "weighted_mean", weights = area_w),
                    n_cells = exact_extract(r, prov, "count"),
                    area_km2 = exact_extract(ones, prov, "weighted_sum", weights = area_w),
                    area_valid = exact_extract(valid1, prov, "weighted_sum", weights = area_w))
  if (!is.null(pop_raw)) {
    pop <- project(pop_raw, r, method = "sum", align = TRUE); names(pop) <- "pop"
    if (k == 0) {
      cat(sprintf("population total on PM grid: %.3f million (ratio to raw %.4f)\n",
                  global(pop, "sum", na.rm = TRUE)[1, 1] / 1e6,
                  global(pop, "sum", na.rm = TRUE)[1, 1] / pop_total_raw))
    }
    row[, `:=`(pm_pop = exact_extract(r, prov, "weighted_mean", weights = pop),
               pop_total = exact_extract(ones, prov, "weighted_sum", weights = pop),
               pop_valid = exact_extract(valid1, prov, "weighted_sum", weights = pop))]
  }
  k <- k + 1; res[[k]] <- row
  cat(sprintf("%d done (%s)\n", yr, basename(f)))
}
out <- rbindlist(res)
out[, area_coverage := area_valid / area_km2]
if ("pop_total" %in% names(out)) out[, pop_coverage := fifelse(pop_total > 0, pop_valid / pop_total, NA_real_)]
fwrite(out, out_csv)
cat("wrote", out_csv, "rows:", nrow(out), "\n")
print(out[, .(min_area_cov = round(min(area_coverage), 4),
              min_pop_cov = if ("pop_coverage" %in% names(out)) round(min(pop_coverage, na.rm = TRUE), 4) else NA,
              total_pop_million = if ("pop_total" %in% names(out)) round(sum(unique(out[, .(adcode, pop_total)])$pop_total) / 1e6, 2) else NA)])
