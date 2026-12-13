# 87_province_aggregation.R —— 补充材料附录 14：把曲线分省代入再加总，与“全国平均暴露代入”比较（聚集近似）
#   主分析把全国人口加权平均暴露代入 RR 曲线；GBD 的 PAF 则是在 0.1° 网格上逐格计算、再按人口加权到国家（IHME 方法附录）。
#   曲线不是直线，E[RR(x)] ≠ RR(E[x])。GBD 的暴露档案没有中国的分省暴露序列（2026-12-11 核过档案汇总表：422 个次国家单位属于另外
#   14 个国家，没有中国的省份；省级均值只能从逐年网格文件里算，2023 年文件不可用、2012 年东部异常偏低，见补充材料附录 3、14），
#   这里用卫星产品（ACAG V6.GL.03）自带的
#   分省人口加权年均值与分省人口，在卫星锚定引擎（引擎 B）上做对照，四种算法的区别只在“暴露在哪一级代入曲线”：
#     national   全国人口加权平均暴露代入曲线（= 引擎 B 的点估计；先复现已发表数字，对不上就停）
#     level      各省 2013 年的起点分开、降幅统一为全国平均降幅
#     decline    起点统一为全国平均、各省的降幅分开
#     province   起点与降幅都分开（各省的暴露分别代入曲线）
#   各省的未归因死亡数按该省人口份额分摊（没有分省死亡数）。
#   反事实同主分析：各省暴露固定在 2013 年的值（肺癌的实际暴露用 10 年滑动均值，反事实序列是常数，所以其滑动均值仍等于 2013 年的值）。
#   只给点估计与比值，不抽样。
#   省内异质性没有算，所以结果只度量省与省之间的异质性带来的差别。
# 用法（项目根目录）: Rscript R/87_province_aggregation.R <acag_regional_csv>
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 1) stop("usage: Rscript R/87_province_aggregation.R <acag_regional_csv>")
od <- "output/engine_matrix"; dir.create(od, recursive = TRUE, showWarnings = FALSE)
CAUSE_NAMES <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")

# ---- 分省序列（ACAG REGIONAL 年度文件：人口加权年均值与人口）----
acag <- fread(a[1], encoding = "UTF-8")
setnames(acag, c("Region", "Year", "Population-Weighted PM2.5 [ug/m3]", "Total Population [million people]"), c("prov", "year", "x", "pop"))
off <- acag[!is.na(x) & !is.na(pop)]
stopifnot(uniqueN(off$prov) == 31L, off[, uniqueN(year) == .N, by = prov][, all(V1)])
setorder(off, prov, year)
off[, x_lag := frollmean(x, 10L, align = "right", fill = NA), by = prov]      # 肺癌：10 年滑动均值
nat_series <- off[, .(x_nat = sum(x * pop) / sum(pop)), by = year][order(year)]
nat_series[, x_nat_lag := frollmean(x_nat, 10L, align = "right", fill = NA)]   # 与格子表一致：全国序列的滑动均值
ns <- fread("data_processed/gbd2023/expo_national_satpw.csv")[order(year)]
stopifnot(nrow(ns) == nrow(nat_series), all(ns$year == nat_series$year), max(abs(ns$pm - nat_series$x_nat)) < 1e-9)

# ---- 卫星锚定引擎的格子（引擎 B）----
cs <- fread("data_processed/gbd2023/cells_satpw_lag10.csv")
C <- build_curve(fread("data_processed/gbd2023/cells_lag10_curves.csv"), step = 0.5, xmax = 300)
z <- cs[scenario == "hold_2013"]
z[, k := deaths * (1 - pmin(pmax(paf_obs, 0), 1 - 1e-9))]                    # 未归因于 PM2.5 的死亡数
z[, avoided := avoided_point(z, C, "anchored")$avoided]
lc <- z$cause_id == 426L                                                     # 肺癌用滑动均值，其他病因用当年值
yo <- z$year; y13 <- nat_series$year == 2013L
stopifnot(max(abs(z$x_obs - ifelse(lc, nat_series$x_nat_lag[match(yo, nat_series$year)], nat_series$x_nat[match(yo, nat_series$year)]))) < 1e-9,
          max(abs(z$x_cf - nat_series$x_nat[y13])) < 1e-9)

# 暴露代入曲线的四种做法。xo、xc 是长度为省数的列表（每个元素与 zt 等长的向量），w 为各省人口份额。
rvec <- function(zt, xo, xc) {                                               # 逐格子的避免死亡
  ct <- curve_col(C, zt$cause_id, zt$age_id, zt$sex_id)
  zt$k * (1 - rr_lookup(C, ct, xo) / rr_lookup(C, ct, xc))
}
wtd <- function(zt, xo, xc, w) sum(sapply(seq_along(w), function(p) sum(rvec(zt, xo[[p]], xc[[p]])) * w[p]))
prov_x <- function(zt, ot) lapply(seq_len(nrow(ot)), function(p) ifelse(zt$cause_id == 426L, ot$x_lag[p], ot$x[p]))   # 各省当年的暴露
prov_cf <- function(zt, c3) lapply(seq_len(nrow(c3)), function(p) rep(c3$x[p], nrow(zt)))                                # 各省 2013 年的暴露
nat_x <- function(zt, t) {                                                   # 全国当年的暴露（肺癌为滑动均值）
  i <- match(t, nat_series$year)
  ifelse(zt$cause_id == 426L, nat_series$x_nat_lag[i], nat_series$x_nat[i])
}
nat_cf <- function(zt) rep(nat_series$x_nat[y13], nrow(zt))                  # 全国 2013 年的暴露
wcor <- function(x, y, w) {                                                  # 加权相关系数
  m <- function(v) sum(w * v)
  sum(w * (x - m(x)) * (y - m(y))) / sqrt(sum(w * (x - m(x))^2) * sum(w * (y - m(y))^2))
}
YRS <- 2014:2023
res <- rbindlist(lapply(YRS, function(t) {
  zt <- z[year == t]
  ot <- off[year == t]; c3 <- off[year == 2013L]
  stopifnot(nrow(ot) == 31L, all(ot$prov == c3$prov), all(is.finite(ot$x_lag)))
  w <- ot$pop / sum(ot$pop); ch <- ot$x - c3$x
  xp <- prov_x(zt, ot); cp <- prov_cf(zt, c3); xn <- nat_x(zt, t); cn <- nat_cf(zt)
  stopifnot(max(abs(xn - zt$x_obs)) < 1e-9, max(abs(cn - zt$x_cf)) < 1e-9)
  d <- cn - xn                                                               # 全国平均降幅（肺癌为滑动均值之差）
  data.table(metric = "annual", year = t, x_nat = sum(w * ot$x), x_nat_cf = sum(w * c3$x), pop_million = sum(ot$pop),
             sd_prov_2013 = sqrt(sum(w * (c3$x - sum(w * c3$x))^2)),
             sd_prov = sqrt(sum(w * (ot$x - sum(w * ot$x))^2)), mean_change = sum(w * ch),
             sd_change = sqrt(sum(w * (ch - sum(w * ch))^2)), r_level_change = wcor(c3$x, ch, w),
             A_national = sum(rvec(zt, xn, cn)),
             A_level = wtd(zt, lapply(cp, function(v) v - d), cp, w),
             A_decline = wtd(zt, lapply(seq_along(w), function(p) cn - (cp[[p]] - xp[[p]])), rep(list(cn), length(w)), w),
             A_province = wtd(zt, xp, cp, w))
}))
res[, `:=`(ratio_level = A_level / A_national, ratio_decline = A_decline / A_national, ratio = A_province / A_national)]
cum <- data.table(metric = "cumulative 2014-2023", year = NA_integer_, x_nat = NA_real_, x_nat_cf = NA_real_, pop_million = NA_real_,
                  sd_prov_2013 = NA_real_, sd_prov = NA_real_, mean_change = NA_real_, sd_change = NA_real_, r_level_change = NA_real_,
                  A_national = sum(res$A_national), A_level = sum(res$A_level), A_decline = sum(res$A_decline), A_province = sum(res$A_province))
cum[, `:=`(ratio_level = A_level / A_national, ratio_decline = A_decline / A_national, ratio = A_province / A_national)]
out <- rbind(res, cum)

# ---- 复现检查：national 一列必须等于已发表的引擎 B（R/49）----
em <- fread(file.path(od, "engine_matrix.csv"))
stopifnot(all(res$year %in% em[engine == "B" & metric == "annual"]$year),
          max(abs(res$A_national - em[engine == "B" & metric == "annual"][match(res$year, year)]$value)) < 1e-6,
          abs(sum(res$A_national) - em[engine == "B" & metric == "cum_2014_2023"]$value) < 1e-6)

# ---- 2023 年按病因拆分（national 与 province）----
zt <- z[year == 2023L]; ot <- off[year == 2023L]; c3 <- off[year == 2013L]; w <- ot$pop / sum(ot$pop)
xp <- prov_x(zt, ot); cp <- prov_cf(zt, c3)
rp <- Reduce(`+`, lapply(seq_along(w), function(p) rvec(zt, xp[[p]], cp[[p]]) * w[p]))
cn <- CAUSE_NAMES[as.character(zt$cause_id)]
bc <- data.table(cause = names(tapply(zt$avoided, cn, sum)), A_national = as.numeric(tapply(zt$avoided, cn, sum)),
                 A_province = as.numeric(tapply(rp, cn, sum)))
bc[, ratio := A_province / A_national][order(-A_national)]
fwrite(bc, file.path(od, "province_aggregation_by_cause_2023.csv"))
fwrite(out, file.path(od, "province_aggregation.csv"))

options(width = 220)
cat("== 曲线代入的四种做法（卫星锚定引擎；避免死亡，千）==\n")
print(out[, .(metric, year, x_nat = round(x_nat, 1), sd_prov_2013 = round(sd_prov_2013, 1), sd_prov = round(sd_prov, 1),
              mean_change = round(mean_change, 1), sd_change = round(sd_change, 1), r_level_change = round(r_level_change, 3),
              national = round(A_national / 1e3, 1), level = round(A_level / 1e3, 1), decline = round(A_decline / 1e3, 1),
              province = round(A_province / 1e3, 1), ratio_level = round(ratio_level, 3), ratio_decline = round(ratio_decline, 3),
              ratio = round(ratio, 3))])
cat("\n== 2023 年按病因（千）==\n")
print(bc[, .(cause, national = round(A_national / 1e3, 1), province = round(A_province / 1e3, 1), ratio = round(ratio, 3))])
cat(sprintf("\nprovinces: %d | population 2013 %.1f million, 2023 %.1f million\n", uniqueN(off$prov),
            off[year == 2013L, sum(pop)], off[year == 2023L, sum(pop)]))
