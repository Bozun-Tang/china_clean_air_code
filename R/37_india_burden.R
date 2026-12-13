# 37_india_burden.R —— 印度锚定反事实负担分析＋中印对照
# 情景：hold_2011 / hold_2013（印度自身停住）；china_path（若印度经历中国式相对下降）
# 用法: Rscript R/37_india_burden.R <cells_in_csv> <cells_cn_csv> <out_dir> [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("usage: Rscript R/37_india_burden.R <cells_in> <cells_cn> <out_dir> [S]")
S <- if (length(a) >= 4) as.integer(a[4]) else 2000L
od <- a[3]; dir.create(od, recursive = TRUE, showWarnings = FALSE)
cells <- fread(a[1]); cn <- fread(a[2])
C <- build_curve(fread(sub("[.]csv$", "_curves.csv", a[1])), step = 0.5, xmax = 300)
CN_C <- build_curve(fread(sub("[.]csv$", "_curves.csv", a[2])), step = 0.5, xmax = 300)
CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")

ap_all <- avoided_point(cells, C, "anchored")
cells[, avoided := ap_all$avoided]
pt <- cells[year %in% c(2013, 2017, 2020, 2023),
            .(avoided = sum(avoided), attr_obs = sum(attr), deaths = sum(deaths),
              paf_obs = sum(attr) / sum(deaths)),
            by = .(scenario, year, cause_id)][, cause := CAUSE_NAMES[as.character(cause_id)]]
tot <- pt[, .(cause = "TOTAL", avoided = sum(avoided), attr_obs = sum(attr_obs), deaths = sum(deaths),
              paf_obs = sum(attr_obs) / sum(deaths)), by = .(scenario, year)]
pt_all <- rbind(pt, tot, fill = TRUE)
fwrite(pt_all, file.path(od, "table_point_india.csv"))

cat("== 印度：避免死亡（万例；负值 = 暴露上升带来的额外归因死亡）==\n")
print(dcast(pt_all[cause == "TOTAL" & year != 2013], year ~ scenario, value.var = "avoided"))

# UI（china_path 主情景，2017/2020/2023）
ui_rows <- list()
for (yy in c(2017, 2020, 2023)) {
  z <- cells[scenario == "china_path" & year == yy]
  key <- unique(z[, .(grp, cause_id)])[order(grp)]
  draws <- sim_avoided(z, C, "anchored", S = S)
  tab <- rbindlist(lapply(seq_len(nrow(key)), function(g) {
    pv <- sum(avoided_point(z[grp == key$grp[g]], C, "anchored")$avoided)
    s <- summarise_draws(pv, matrix(draws[key$grp[g], ], 1))
    data.table(year = yy, cause = CAUSE_NAMES[as.character(key$cause_id[g])], value = s$value, lower = s$lower, upper = s$upper)
  }))
  sT <- summarise_draws(sum(tab$value), matrix(colSums(draws), 1))
  ui_rows[[length(ui_rows) + 1L]] <- rbind(tab, data.table(year = yy, cause = "TOTAL", value = sT$value, lower = sT$lower, upper = sT$upper))
}
ui <- rbindlist(ui_rows)
fwrite(ui, file.path(od, "table_ui_india_china_path.csv"))
cat(sprintf("\n== india china_path 不确定区间（S = %d）==\n", S)); print(ui[cause == "TOTAL"])

# 中印对照表（同引擎同时点；中国 hold_2013 vs 印度 china_path——两者都是"中国式下降"的实现）
ap_cn <- avoided_point(cn, CN_C, "anchored"); cn[, avoided := ap_cn$avoided]
cmp <- rbind(
  cn[scenario == "hold_2013" & year %in% c(2017, 2020, 2023), .(avoided = sum(avoided)), by = year][, `:=`(country = "China (realized)", scenario = "hold_2013")],
  cells[scenario == "china_path" & year %in% c(2017, 2020, 2023), .(avoided = sum(avoided)), by = year][, `:=`(country = "India (China path, counterfactual)", scenario = "china_path")],
  cells[scenario == "hold_2013" & year %in% c(2017, 2020, 2023), .(avoided = sum(avoided)), by = year][, `:=`(country = "India (hold 2013)", scenario = "hold_2013")]
)
fwrite(cmp, file.path(od, "table_china_india_comparison.csv"))
cat("\n== 中印对照（避免死亡，万例）==\n")
print(dcast(cmp, country + scenario ~ year, value.var = "avoided"))
