# 28_burden_national_test.R —— 全链路预演（临时暴露 = 31 省卫星未加权均值；正式版换 GBD 全国暴露）
# 用法: Rscript R/28_burden_national_test.R <cells_csv> <out_dir> [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/28_burden_national_test.R <cells_csv> <out_dir> [S]")
S <- if (length(a) >= 3) as.integer(a[3]) else 2000L
od <- a[2]; dir.create(od, recursive = TRUE, showWarnings = FALSE)
cells <- fread(a[1]); curve <- fread(sub("[.]csv$", "_curves.csv", a[1]))
C <- build_curve(curve, step = 0.5, xmax = 300)

CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")
ap_all <- avoided_point(cells, C, "anchored")
cells[, avoided := ap_all$avoided]
pt <- cells[, .(avoided = sum(avoided), attr_obs = sum(attr), deaths = sum(deaths),
                paf_obs = sum(attr) / sum(deaths), beyond = sum(ap_all$beyond)),
            by = .(scenario, year, cause_id)][, cause := CAUSE_NAMES[as.character(cause_id)]]
tot <- pt[, .(avoided = sum(avoided), attr_obs = sum(attr_obs), deaths = sum(deaths),
              paf_obs = sum(attr_obs) / sum(deaths), cause = "TOTAL", cause_id = NA_integer_),
          by = .(scenario, year)]
pt_all <- rbind(pt, tot, fill = TRUE)
fwrite(pt_all, file.path(od, "table_point_by_cause.csv"))
cat("== 点估计：避免死亡数（临时暴露）==\n")
print(dcast(pt_all[year %in% c(2017, 2020, 2023) & scenario %in% c("hold_2013", "hold_mean_2011_2013")],
            cause ~ scenario + year, value.var = "avoided"))

# 主情景 UI（hold_2013；grp 在 27 里定义为 情景×年×病因）
ui_rows <- list()
for (yy in c(2017, 2020, 2023)) {
  z <- cells[scenario == "hold_2013" & year == yy]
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
fwrite(ui, file.path(od, "table_ui_hold_2013.csv"))
cat(sprintf("\n== hold_2013 不确定区间（S = %d）==\n", S)); print(ui)

# 分解：2013 → 2023 观测归因死亡变化 = 人口 × 死亡率 × PAF
dc <- cells[scenario == "hold_2013" & year %in% c(2013, 2023)]
w <- dcast(dc, sex_id + age_id + cause_id ~ year, value.var = c("pop", "deaths", "paf_obs"))
w <- w[!is.na(pop_2013) & !is.na(pop_2023) & !is.na(deaths_2013) & !is.na(deaths_2023)]
d3 <- decomp3(w$pop_2013, w$deaths_2013 / w$pop_2013, w$paf_obs_2013,
              w$pop_2023, w$deaths_2023 / w$pop_2023, w$paf_obs_2023)
cat(sprintf("\n== 归因死亡变化分解 2013→2023（合计 %s）：人口 %s | 率 %s | PAF %s ==\n",
    format(round(d3$total), big.mark = ","), format(round(d3$population), big.mark = ","),
    format(round(d3$rate), big.mark = ","), format(round(d3$paf), big.mark = ",")))
cat(sprintf("分解用格子数 %d；pop 缺失格 %d\n", nrow(w),
    cells[scenario == "hold_2013" & year %in% c(2013, 2023), sum(is.na(pop))]))
