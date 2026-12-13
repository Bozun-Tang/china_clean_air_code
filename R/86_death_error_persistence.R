# 86_death_error_persistence.R —— 补充材料附录 18：死亡数误差跨年份相关时，累计避免死亡的 95% 区间
#   主分析（R/49，引擎 R/gbd_burden.R 的 sim_avoided）把每个格子（年份×年龄×性别×病因）的死亡数当作独立的对数正态抽样。
#   GBD 的死亡数是模型估计，同一格子的误差更可能跨年份持续。本脚本保持曲线与暴露的抽样不变，只改变死亡数误差的相关结构：
#     independent       各格子独立（同主分析；先复现已发表数字，对不上就停）
#     persistent_cell   同一年龄×性别×病因格子的误差跨年份完全相同（rho = 1，格子级）
#     shared_cause      同一病因的所有格子共用一个误差（rho = 1，病因级；极端情形，给出区间的上界）
#   每种给出 2019、2023 单年与 2014–2023、2014–2019 累计的避免死亡（点估计、95% 区间、相对点估计的宽度），
#   以及累计生命年（做法同 R/56b：各“年份×病因”组的避免死亡抽样 × 该组的生命年/避免死亡之比）。
#   2026-12-08：另给累计路径（metric = cum_path：2014 年到各年年末的累计，10 行/种），主稿图 1B 的区间带用 persistent_cell 的那一组；
#   正文自 v0.27 起把“格子内跨年持续”作为累计总量的主区间（单年区间三种假设几乎一样）。
# 用法（项目根目录）: Rscript R/86_death_error_persistence.R [S=2000]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
S <- if (length(commandArgs(trailingOnly = TRUE)) >= 1) as.integer(commandArgs(trailingOnly = TRUE)[1]) else 2000L
od <- "output/engine_matrix"; dir.create(od, recursive = TRUE, showWarnings = FALSE)

cg <- fread("data_processed/gbd2023/cells_lag10.csv")
C <- build_curve(fread("data_processed/gbd2023/cells_lag10_curves.csv"), step = 0.5, xmax = 300)
z0 <- cg[scenario == "hold_2013"]                       # grp = 年份×病因（78 组）；cl 在本脚本里按需要改写
yrs <- sort(unique(z0$year)); key <- unique(z0[, .(grp, year)])[order(year, grp)]
stopifnot(nrow(z0) == 2002L, length(yrs) == 13L, yrs[1] == 2011L, yrs[13] == 2023L, uniqueN(z0[, .(grp, year)]) == uniqueN(z0$grp))
z0[, cl_cell := .GRP, by = .(cause_id, age_id, sex_id)]              # 154 个格子（年龄×性别×病因）

# 生命年：与 R/56b 相同的读法与比率（按“年份×病因”分组）
q2 <- fread("data_processed/gbd2023/q2_yll_num.csv")
yll <- q2[metric == "Number" & sex %in% c("Male", "Female"), .(year, sex_id, age_id, cause_id, yll = value)]
z0[, avoided := avoided_point(z0, C, "anchored")$avoided]
zy <- yll[z0, on = .(year, sex_id, age_id, cause_id), nomatch = 0]
stopifnot(nrow(zy) == nrow(z0))
zy[, ypd := ifelse(deaths > 0, yll / deaths, 0)]
gp <- zy[, .(yll_av = sum(avoided * ypd), d_av = sum(avoided)), by = grp]
gr <- sum(gp$yll_av) / sum(gp$d_av)                                    # 全局比率（避免死亡接近 0 的组用它）
ratio_gc <- rep(gr, max(z0$grp)); ratio_gc[gp$grp] <- ifelse(abs(gp$d_av) >= 1, gp$yll_av / gp$d_av, gr)
yll_point_year <- zy[, .(yll_av = sum(avoided * ypd)), by = year][order(year)]

KEY <- c(2019L, 2023L)
PERIODS <- list(list(y = 2014:2023, nm = "cum_2014_2023"), list(y = 2014:2019, nm = "cum_2014_2019"))
one <- function(analysis, rho, cluster) {
  zz <- copy(z0)
  if (!is.null(cluster)) set(zz, j = "cl", value = cluster)
  pt <- zz[, .(pt = sum(avoided)), by = year][order(year)]
  dr <- sim_avoided(zz, C, "anchored", S = S, rho_deaths = rho)          # 行 = grp = 年份×病因；种子与 R/49 相同
  dr_yll <- dr * ratio_gc                                              # 生命年的抽样（同 R/56b）
  rows <- list()
  for (yy in KEY) {
    g <- key[year == yy]$grp
    s <- summarise_draws(pt[year == yy]$pt, matrix(colSums(dr[g, , drop = FALSE]), 1))
    rows[[length(rows) + 1L]] <- data.table(metric = "annual", year = yy, value = s$value, lower = s$lower, upper = s$upper)
  }
  for (per in PERIODS) {
    g <- key[year %in% per$y]$grp
    s <- summarise_draws(pt[year %in% per$y, sum(pt)], matrix(colSums(dr[g, , drop = FALSE]), 1))
    rows[[length(rows) + 1L]] <- data.table(metric = per$nm, year = max(per$y), value = s$value, lower = s$lower, upper = s$upper)
  }
  # 累计路径：2014 年到各年年末的累计避免死亡（主稿图 1B 的区间带；2026-12-08 加）。2023 年那一行必须等于 cum_2014_2023
  py <- rbindlist(lapply(2014:2023, function(yy) {
    g <- key[year %in% 2014:yy]$grp
    s <- summarise_draws(pt[year %in% 2014:yy, sum(pt)], matrix(colSums(dr[g, , drop = FALSE]), 1))
    data.table(metric = "cum_path", year = yy, value = s$value, lower = s$lower, upper = s$upper)
  }))
  rows <- c(rows, list(py))
  r <- rbindlist(rows)
  # 生命年：各年点估计之和；区间由各组抽样之和给出
  ry <- rbindlist(lapply(PERIODS, function(per) {
    g <- key[year %in% per$y]$grp
    s <- summarise_draws(yll_point_year[year %in% per$y, sum(yll_av)], matrix(colSums(dr_yll[g, , drop = FALSE]), 1))
    data.table(metric = per$nm, yll_value = s$value, yll_lower = s$lower, yll_upper = s$upper)
  }))
  r <- merge(r, ry, by = "metric", all.x = TRUE, sort = FALSE)       # 单年行没有生命年列（NA）
  r[, `:=`(analysis = analysis, rho = rho,
           n_clusters = if (is.null(cluster)) NA_integer_ else uniqueN(cluster),
           rel_lower = lower / value - 1, rel_upper = upper / value - 1,
           yll_rel_lower = yll_lower / yll_value - 1, yll_rel_upper = yll_upper / yll_value - 1)]
  r
}
res <- rbindlist(list(
  one("independent", 0, NULL),
  one("persistent_cell", 1, z0$cl_cell),
  one("shared_cause", 1, z0$cause_id)))
setcolorder(res, c("analysis", "rho", "n_clusters", "metric", "year", "value", "lower", "upper", "rel_lower", "rel_upper",
                   "yll_value", "yll_lower", "yll_upper", "yll_rel_lower", "yll_rel_upper"))

# ---- 复现检查：independent 一行必须等于已发表的引擎 A（R/49 与 R/56b 的输出）----
em <- fread(file.path(od, "engine_matrix.csv"))[engine == "A"]
pub <- function(m, y = NA) { r <- em[metric == m & (is.na(y) | year == y)]; stopifnot(nrow(r) == 1L); r }
same <- function(a, b, tol = 1e-6) stopifnot(nrow(a) == 1L, max(abs(c(a$value - b$value, a$lower - b$lower, a$upper - b$upper))) < tol)
for (yy in KEY) same(res[analysis == "independent" & metric == "annual" & year == yy], pub("annual", yy))
for (per in PERIODS) same(res[analysis == "independent" & metric == per$nm], pub(per$nm))
for (a in unique(res$analysis)) {                      # 累计路径的末年 = 2014–2023 累计；三种假设的点估计相同
  same(res[analysis == a & metric == "cum_path" & year == 2023L], res[analysis == a & metric == "cum_2014_2023"])
  stopifnot(nrow(res[analysis == a & metric == "cum_path"]) == 10L)
}
ym <- fread(file.path(od, "yll_matrix.csv"))[engine == "A"]
for (per in PERIODS) {
  a <- res[analysis == "independent" & metric == per$nm]
  b <- ym[metric == per$nm]
  stopifnot(nrow(b) == 1L, abs(a$yll_value - b$value) < 1e-6, abs(a$yll_lower - b$lower) < 1e-6, abs(a$yll_upper - b$upper) < 1e-6)
}

fwrite(res, file.path(od, "death_error_persistence.csv"))
options(width = 220)
cat("== 死亡数误差的相关结构与 95% 区间（避免死亡，千；生命年，百万）==\n")
print(res[, .(analysis, metric, year, value = round(value / 1e3, 1), lower = round(lower / 1e3, 1), upper = round(upper / 1e3, 1),
              rel_lower_pct = round(100 * rel_lower, 1), rel_upper_pct = round(100 * rel_upper, 1),
              yll_value = round(yll_value / 1e6, 2), yll_lower = round(yll_lower / 1e6, 2), yll_upper = round(yll_upper / 1e6, 2),
              yll_rel_lower_pct = round(100 * yll_rel_lower, 1), yll_rel_upper_pct = round(100 * yll_rel_upper, 1))])
cat(sprintf("\ncells: %d | cell-level clusters: %d | cause-level clusters: %d\n", nrow(z0), uniqueN(z0$cl_cell), uniqueN(z0$cause_id)))
