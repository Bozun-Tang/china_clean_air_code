# 00_install_pkgs.R —— 安装本分析需要的 R 包 / install the R packages the analysis needs（装进指定库或默认库；不改动系统库以外的任何设置）
# 用法 / Usage: Rscript R/00_install_pkgs.R [lib_path]
# 先决条件 / system requirements: sf、terra、units 需要 GDAL、GEOS、PROJ、UDUNITS、NetCDF 的开发库。
#   Windows: install.packages(type = "binary") 自带这些库；Ubuntu: apt install libgdal-dev libgeos-dev libproj-dev libudunits2-dev libnetcdf-dev；
#   macOS: brew install gdal udunits netcdf（或改用 type = "binary"）。
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  dir.create(args[1], recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(args[1], .libPaths()))
}
cat("R:", R.version.string, "\nlib:", .libPaths()[1], "\n\n")
pkgs <- c("data.table", "jsonlite", "terra", "sf", "exactextractr", "ggplot2", "patchwork", "CVXR", "ECOSolveR")
need <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
cat("to install:", if (length(need)) paste(need, collapse = ", ") else "(none)", "\n")
if (length(need)) install.packages(need, repos = "https://cloud.r-project.org")
cat("\n---- status ----\n")
for (p in pkgs) cat(sprintf("%-14s %s\n", p, if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else "MISSING"))
