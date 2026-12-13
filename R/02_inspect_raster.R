# 02_inspect_raster.R —— 检查栅格/NetCDF 文件的结构：范围、分辨率、坐标系、图层名、取值范围、缺测比例
# 用法: Rscript R/02_inspect_raster.R <文件1> [文件2 ...]

suppressPackageStartupMessages({ library(terra) })
args <- commandArgs(trailingOnly = TRUE)
for (f in args) {
  cat("========", basename(f), "========\n")
  r <- tryCatch(rast(f), error = function(e) { cat("rast() failed:", conditionMessage(e), "\n"); NULL })
  if (is.null(r)) next
  print(r)
  cat("extent:", paste(round(as.vector(ext(r)), 3), collapse = ", "), "\n")
  cat("CRS:", crs(r, describe = TRUE), "\n")
  for (i in seq_len(nlyr(r))) {
    v <- values(r[[i]])
    cat(sprintf("  layer %-28s min=%.3f max=%.3f mean=%.3f  NA=%.2f%%\n", names(r)[i],
                min(v, na.rm = TRUE), max(v, na.rm = TRUE), mean(v, na.rm = TRUE),
                100 * mean(is.na(v))))
  }
  cat("\n")
}
