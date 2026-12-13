# 54_yll_endpoints.R —— 补3：YLL 年度轨迹＋2019 终点＋累计（全期与 2014-2019）
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R")); source(file.path(dirname(normalizePath(.f)), "gbd_io.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
cells <- fread(a[1]); C <- build_curve(fread(sub("[.]csv$", "_curves.csv", a[1])), step = 0.5, xmax = 300)
yll <- gbd_read_all(a[2])$data[metric == "Number" & sex %in% c("Male", "Female") & grepl("Years of Life Lost|YLL", measure, ignore.case = TRUE),
                    .(year, sex_id, age_id, cause_id, yll = value)]
z <- cells[scenario == "hold_2013"]
z[, avoided := avoided_point(z, C, "anchored")$avoided]
z <- yll[z, on = .(year, sex_id, age_id, cause_id)]
z[, ypd := ifelse(deaths > 0, yll / deaths, 0)][, ay := avoided * ypd]
ann <- z[, .(yll_avoided = sum(ay)), by = year][order(year)]
ann[, cum_all := cumsum(ifelse(year >= 2014, yll_avoided, 0))]
ann[, cum_2019 := ifelse(year <= 2019, cum_all, NA)]
fwrite(ann, a[3])
cat("年度避免 YLL（万）与累计：\n")
print(ann[, .(year, yll_wan = round(yll_avoided / 1e4, 1), cum_all_wan = round(cum_all / 1e4, 1))])
cat(sprintf("\n2019 终点：%.0f 万生命年；累计 2014-2019：%.0f 万；累计 2014-2023：%.0f 万\n",
            ann[year == 2019]$yll_avoided / 1e4, max(ann$cum_2019, na.rm = TRUE) / 1e4, max(ann$cum_all) / 1e4))
