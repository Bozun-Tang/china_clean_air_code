# 62_audit_extras.R —— P1/P2 补强四件：
#   (1) 第六格 F "audit-consistent engine"：主锚定引擎换用反演隐含暴露路径（R/41 SHARED），量化 headline 对
#       GBD 内部不一致的敏感性；暴露 UI 用反演带（lower/upper 曲线下）
#   (2) 2023 PAF 上跳的贡献分解：2022→2023 ΔPAF = 成分项 + 层内项；分病因 PAF 水平
#   (3) 卫星全国人口加权的口径敏感性：ACAG 逐年人口 / 固定 2013 / 固定 2023 / 等权 —— 统一权重后 2023 年
#       GBD−卫星 1.3 µg/m³ 差里权重人为占多少
#   (4) 暴露抽样跨年自相关：persistent_exposure=TRUE（产品级持久误差）vs 默认逐年独立 —— 累计 UI 方向与幅度
# 用法: Rscript R/62_audit_extras.R [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
S <- if (length((a <- commandArgs(trailingOnly = TRUE)))) as.integer(a[1]) else 2000L
od <- "output/engine_matrix"; dir.create(od, recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）

# [release] 原第 (1) 部分（第六格 F：反演隐含暴露路径上的锚定引擎）属另一篇稿件的分析，已删去；以下为 (2)–(4)。
cells <- fread("data_processed/gbd2023/cells_lag10.csv")[scenario == "hold_2013"]
curves <- fread("data_processed/gbd2023/cells_lag10_curves.csv")
C_gbd <- build_curve(curves, step = 0.5, xmax = 300)

# ---- (2) 2023 PAF 上跳分解 ----
c0 <- fread("data_processed/gbd2023/cells_lag5.csv")[scenario == "hold_2013"]
PAFw <- function(dd, pp) dd[, sum(deaths * pp$paf_obs[match(paste(dd$cause_id, dd$age_id, dd$sex_id),
                                                                 paste(pp$cause_id, pp$age_id, pp$sex_id))]) / sum(dd$deaths)]
p22 <- c0[year == 2022]; p23 <- c0[year == 2023]
cat(sprintf("\n== (2) PAF 2022→2023: %.4f → %.4f | 仅成分 %+.4f | 仅层内 %+.4f ==\n",
    PAFw(p22, p22), PAFw(p23, p23), PAFw(p23, p22) - PAFw(p22, p22), PAFw(p23, p23) - PAFw(p23, p22)))
bc <- c0[year %in% c(2013L, 2022L, 2023L), .(paf = sum(attr) / sum(deaths)), by = .(year, cause_id)]
cat("分病因 PAF（2013 / 2022 / 2023）：\n")
print(dcast(bc, cause_id ~ year, value.var = "paf"))
fwrite(bc, file.path(od, "paf_by_cause_2013_2022_2023.csv"))
fwrite(data.table(change = c("total", "composition", "within"),
                  paf_change = c(PAFw(p23, p23) - PAFw(p22, p22), PAFw(p23, p22) - PAFw(p22, p22), PAFw(p23, p23) - PAFw(p23, p22))),
       file.path(od, "paf_jump_decomposition_2022_2023.csv"))

# ---- (3) 卫星全国加权口径敏感性 ----
off <- fread("data_raw/acag_v6gl03_c0p10/ChinaPM25-V6GL03-Annual-REGIONAL-1998-2024-wThresFrac.csv")
setnames(off, c("Region", "Year", "Population-Weighted PM2.5 [ug/m3]", "Total Population [million people]"),
         c("name", "year", "pm_pw", "pop_m"))
off <- off[!is.na(pm_pw) & !is.na(pop_m)]
w13 <- off[year == 2013, .(name, w13 = pop_m)]; w23 <- off[year == 2023, .(name, w23 = pop_m)]
off <- w23[w13[off, on = "name"], on = "name"]
pw_scheme <- function(d, wcol) {
  if (is.null(wcol)) return(d[, .(pm = mean(pm_pw)), by = year])
  d[, .(pm = sum(pm_pw * get(wcol)) / sum(get(wcol))), by = year]
}
sat <- rbindlist(list(
  data.table(scheme = "ACAG_yearly", pw_scheme(off, "pop_m")),
  data.table(scheme = "fixed_2013", pw_scheme(off, "w13")),
  data.table(scheme = "fixed_2023", pw_scheme(off, "w23")),
  data.table(scheme = "province_equal", pw_scheme(off, NULL))), idcol = NULL)
slope <- sat[year %in% c(2013, 2023)][, .(y13 = pm[year == 2013], y23 = pm[year == 2023]), by = scheme][
  , slope := (y23 - y13) / 10][]
cat("\n== (3) 卫星全国加权口径（2013 / 2023 / 斜率；GBD 51.7→32.0, −1.98）==\n")
print(slope[, .(scheme, y13 = round(y13, 1), y23 = round(y23, 1), slope = round(slope, 2))])
fwrite(slope, "output/engine_matrix/sat_weighting_sensitivity.csv")

# ---- (4) 暴露抽样跨年自相关：A 格累计 UI ----
cA <- copy(cells)
cA[, avoided := avoided_point(cA, C_gbd, "anchored")$avoided]
dr_ind <- sim_avoided(cA, C_gbd, "anchored", S = S)
dr_per <- sim_avoided(cA, C_gbd, "anchored", S = S, persistent_exposure = TRUE)
kA <- unique(cA[, .(grp, year)])[order(grp)]
totA <- cA[, .(pt = sum(avoided)), by = year]
cmp <- rbindlist(lapply(list(ind = dr_ind, pers = dr_per), function(dd) {
  g <- kA[year %in% 2014:2023]$grp
  s <- summarise_draws(totA[year %in% 2014:2023, sum(pt)], matrix(colSums(dd[g, ]), 1))
  data.table(value = s$value, lower = s$lower, upper = s$upper)
}), idcol = "draws")
cmp[, width := upper - lower][]
cat("\n== (4) A 格累计 2014–23 UI：逐年独立 vs 持久暴露误差 ==\n")
print(cmp[, .(draws, value = round(value), lo = round(lower), hi = round(upper), width = round(width))])
fwrite(cmp, file.path(od, "exposure_draw_corr.csv"))
