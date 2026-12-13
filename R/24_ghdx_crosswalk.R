# 24_ghdx_crosswalk.R —— 从 GHDx Codebook 提取 location 对照表（GHDx 文件的 location_id 体系）
# 用法: Rscript R/24_ghdx_crosswalk.R <codebook_csv> <out_csv>
# Codebook 结构：V1 = 行标签（Variable:/Label:/Coding:），之后是 measure_id, measure_name, location_id, location_name, ...
# 即 location_id = V4、location_name = V5；从第 3 行（Coding: 行）开始读
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/24_ghdx_crosswalk.R <codebook_csv> <out_csv>")
cb <- fread(a[1], header = FALSE, skip = 2L, colClasses = "character", encoding = "UTF-8", fill = TRUE)
x <- data.table(location_id = suppressWarnings(as.integer(cb[[4]])), location_name = cb[[5]])
x <- x[!is.na(location_id) & nzchar(location_name)]
x <- unique(x, by = "location_id")[order(location_id)]
x[, note := fifelse(location_id %in% c(44559:44562, 44563:44568, 44575:44578, 44584, 44586, 44587, 44634:44639, 44642, 239:244, 1:5, 64:73, 100:103, 103:166, 166, 192, 199, 44559), "aggregate", "")]
fwrite(x, a[2])
cat(sprintf("wrote %s | %d locations | China(id 6): %s | Taiwan(id 8): %s | 中国省级单位数: %d\n",
    a[2], nrow(x), x[location_id == 6L]$location_name, x[location_id == 8L]$location_name,
    sum(grepl("Shanghai|Beijing|Guangdong|Sichuan|Zhejiang", x$location_name))))
