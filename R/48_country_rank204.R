# 48_country_rank204.R —— 限定 GBD 204 国家与地区（层级 level 3）的暴露降幅排位

suppressMessages(library(data.table))
dir.create("output/global_exposure", recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）
# 层级表：用 Python 已无法直读 xlsx，这里用 openxlsx？未装。改用 py 导出的 csv——先由 py 生成。
# 直接读取 py 解析结果（调用外部脚本不属于本脚本职责，此处 fread py 预生成的 csv）
if (!file.exists("data_meta/gbd2021_location_hierarchy_level3.csv")) stop("先运行 R/_parse_lochier3.py 生成 level3 清单")
h <- fread("data_meta/gbd2021_location_hierarchy_level3.csv")
cat("level-3 units:", nrow(h), "\n")
pm <- fread("data_raw/gbd2023/ghdx_pm_x/IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV")
d <- pm[location_id %in% h$location_id & year_id %in% c(2013, 2023),
        .(location_id, year = year_id, pm = mean)]
w <- dcast(d, location_id ~ year, value.var = "pm"); setnames(w, c("location_id", "y13", "y23"))
w[, ann := (y23 - y13) / 10]
w <- h[w, on = "location_id"]
setorder(w, ann)
cat("== 204 国家与地区 2013-2023 年均降幅 Top 15 ==\n")
print(w[1:15, .(location_id, country = location_name, y2013 = round(y13, 1), y2023 = round(y23, 1), ann = round(ann, 2))])
cat(sprintf("\n中国排位：%d / %d\n", which(w$location_id == 6), nrow(w)))
fwrite(w, "output/global_exposure/country204_decline_ranking.csv")
