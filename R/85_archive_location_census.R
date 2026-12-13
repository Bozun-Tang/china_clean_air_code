# 85_archive_location_census.R —— 清点 GBD 2023 暴露档案汇总表里的地点：各在位置层级中的哪一级、记录自带的 codebook 是否列出
#   用途：给补充材料附录 2、3 里关于"档案中非国家级标识符"的说法提供可复算的表（论文排名只用 204 个 level-3 单位，见 R/48）
# 输入：档案汇总表 CSV（只读 location_id 一列）、codebook 对照表（R/24 产出）、位置层级全表（py/location_level3.py 的第三个参数产出）
# 用法: Rscript R/85_archive_location_census.R <pm_summary_csv> <crosswalk_csv> <hierarchy_all_csv> <out_dir>
# 输出: <out_dir>/archive_location_census_by_level.csv   按层级类别的地点数与其中被 codebook 列出的个数
#       <out_dir>/archive_location_census_totals.csv     合计数
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 4) stop("usage: Rscript R/85_archive_location_census.R <pm_summary_csv> <crosswalk_csv> <hierarchy_all_csv> <out_dir>")
dir.create(a[4], recursive = TRUE, showWarnings = FALSE)
ids <- unique(fread(a[1], select = "location_id")[[1L]])
cb_ids <- unique(as.integer(fread(a[2], select = "location_id")[[1L]]))
h <- fread(a[3], select = c("location_id", "level"))
stopifnot(!anyDuplicated(h$location_id), !anyDuplicated(ids), !anyDuplicated(cb_ids))

lev <- h$level[match(ids, h$location_id)]
cat_of <- c(`0` = "Global", `1` = "Super-region", `2` = "Region", `3` = "Country or territory", `4` = "Subnational, level 4", `5` = "Subnational, level 5")
k <- fifelse(is.na(lev), "Not in the location hierarchy", unname(cat_of[as.character(lev)]))
stopifnot(!anyNA(k))
in_cb <- ids %in% cb_ids
cats <- c(unname(cat_of), "Not in the location hierarchy")
by_level <- data.table(category = cats)
by_level[, `:=`(locations = tabulate(factor(k, levels = cats), nbins = length(cats)),
                listed_in_codebook = tabulate(factor(k[in_cb], levels = cats), nbins = length(cats)))]
totals <- data.table(item = c("locations in the summary table", "codebook entries", "summary-table locations listed in the codebook",
                              "summary-table locations not listed in the codebook", "codebook entries absent from the summary table",
                              "summary-table locations outside the location hierarchy"),
                     n = c(length(ids), length(cb_ids), sum(in_cb), sum(!in_cb), length(setdiff(cb_ids, ids)), sum(is.na(lev))))
fwrite(by_level, file.path(a[4], "archive_location_census_by_level.csv"))
fwrite(totals, file.path(a[4], "archive_location_census_totals.csv"))
cat("== 暴露档案汇总表的地点清点 ==\n"); print(by_level); print(totals)
