# 88_supp_figures.R —— 补充材料图（主稿 v0.33 / 补充材料 v0.17）：补充材料里能用图表达的数值表同时给图；表保留（精确数值，GATHER 第 15 条）
#   fig11 → Figure S1：纯曲线方法与 GEMM 的比较（附录 4，表 S1）
#   fig12 → Figure S3：环境份额的逐年轨迹（带跨病因带）与分病因终点水平（附录 5；主稿表 1、表 S2；2026-12-08 撤掉与补充图 S2 同构的 PAF 轨迹面板）
#   fig13 → Figure S4：分病因避免死亡（带 95% UI）与各种方法的寿命年（附录 6，表 S3、S4）
#   fig14 → Figure S6：印度走中国路径时结果对方法的敏感性与印度前看阶梯（附录 8；表 S5、S6）
#   fig15 → Figure S8：2013 锚点水平、2023 份额、死亡计数三项扰动下的估计，相对主估计的偏离（附录 14，表 S10）
#   fig16 → Figure S9：死亡计数误差三种假设下的区间，相对点估计的偏离（附录 14，表 S13）
#   fig17 → Figure S10：曲线按全国均值代入与逐省代入（附录 14，表 S14）
#   Figure S5（RR 曲线）由 R/59 画，Figure S7（合成控制）由 R/82 画。只读已登记的输出表，无新分析；
#   图里的数字在脚本里与补充材料的表注和正文逐一对拍。版式同 R/59（docx 按宽 6·2 英寸嵌入，高度不超过 8·8 英寸）。
#   同一面板有两个图例时显式写 order（见 R/59 的说明：ggplot2 4.0.4 下两个图例的先后不由代码决定）。
# 用法: Rscript R/88_supp_figures.R

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
fig <- "output/figures"; dir.create(fig, recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）
thm <- theme_bw(base_size = 11) + theme(legend.position = "bottom",
           panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95", linewidth = 0))
pan <- function(p, tg) p + labs(tag = tg)
tagthm <- theme(plot.tag = element_text(face = "bold", size = 16), plot.tag.position = "topleft",
                plot.margin = margin(t = 22, r = 8, b = 4, l = 8))   # 同 R/59：上边距放面板字母
num <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ",")            # 图内数字用小数点（同坐标轴）
noleg <- theme(legend.position = "none")
ENG5 <- c(A = "GBD, anchored (primary)", B = "Satellite, anchored", C = "GBD, pure curve", D = "Satellite, pure curve", E = "GEMM")
ENG3 <- c(A = "GBD anchored", C = "GBD curve", E = "GEMM")                                            # 图例从简（年龄范围见 A 面行标与表 S7）
COL5 <- c(A = "steelblue", B = "skyblue3", C = "darkgreen", D = "yellowgreen", E = "darkorange3")
names(COL5) <- ENG5
COL3 <- COL5[c("GBD, anchored (primary)", "GBD, pure curve", "GEMM")]
names(COL3) <- ENG3

# ================= fig11：引擎比较（补充图 S1；表 S1） =================
E1 <- fread("output/gemm_robustness/table_engine_main_scenario.csv")
ENG1 <- c(GBD_curve_tmrel = "GBD curve (TMREL)", GEMM_curve = "GEMM")
COL1 <- c("GBD curve (TMREL)" = "steelblue", "GEMM" = "darkorange3")
tr1 <- E1[cause == "TOTAL" & engine %in% names(ENG1), .(engine, year = as.integer(year), v = avoided / 1e3)]
setorder(tr1, engine, year)
g1 <- function(e, y) tr1[engine == e & year == y]$v
stopifnot(nrow(tr1) == 20L, identical(as.integer(unique(tr1$year)), 2014:2023),                                   # 表 S1 的三个年份（千）
          abs(g1("GBD_curve_tmrel", 2017L) - 145.8) < .05, abs(g1("GBD_curve_tmrel", 2020L) - 314.1) < .05, abs(g1("GBD_curve_tmrel", 2023L) - 435.6) < .05,
          abs(g1("GEMM_curve", 2017L) - 183.8) < .05, abs(g1("GEMM_curve", 2020L) - 374.6) < .05, abs(g1("GEMM_curve", 2023L) - 513.9) < .05)
tr1[, eng := factor(ENG1[engine], levels = ENG1)]
pA <- ggplot(tr1, aes(year, v)) +
  geom_hline(yintercept = 0, colour = "grey55", linewidth = .3) +
  geom_line(aes(colour = eng), linewidth = .9) +
  geom_point(data = tr1[year %in% c(2017L, 2020L, 2023L)], aes(colour = eng), size = 2.2) +
  geom_text(data = tr1[year %in% c(2017L, 2020L, 2023L) & engine == "GBD_curve_tmrel"], aes(year, v, label = num(v)),
            vjust = 1.7, size = 2.9, colour = "grey20", inherit.aes = FALSE) +
  geom_text(data = tr1[year %in% c(2017L, 2020L, 2023L) & engine == "GEMM_curve"], aes(year, v, label = num(v)),
            vjust = -.6, size = 2.9, colour = "grey20", inherit.aes = FALSE) +
  scale_colour_manual(values = COL1, breaks = names(COL1), name = NULL) +
  guides(colour = guide_legend(nrow = 1)) +
  scale_x_continuous(breaks = c(2014, 2017, 2020, 2023)) +
  coord_cartesian(xlim = c(2013.6, 2023.9), ylim = c(-40, 580)) +
  labs(x = NULL, y = "Avoided deaths per year\n(thousands; ages 25+, five causes)") + thm
# B：2023 年分病因（附录 4 正文一句），哑铃图。两端相距远的：数值标在线段两端的外侧；相距近的（相距不足 40 千）：标在点的上、下方
CL1 <- c("COPD", "Stroke", "IHD", "Lung cancer", "LRI")
bc1 <- E1[year == "2023" & cause %in% CL1 & engine %in% names(ENG1), .(cause, eng = ENG1[engine], v = avoided / 1e3)]
bc1[, cause := factor(cause, levels = rev(CL1))]
g1c <- function(e, c) bc1[eng == ENG1[e] & cause == c]$v
stopifnot(abs(g1c("GBD_curve_tmrel", "COPD") - 139.9) < .05, abs(g1c("GEMM_curve", "COPD") - 93.9) < .05,
          abs(g1c("GBD_curve_tmrel", "Stroke") - 138.2) < .05, abs(g1c("GEMM_curve", "Stroke") - 185.6) < .05,
          abs(g1c("GBD_curve_tmrel", "IHD") - 116.8) < .05, abs(g1c("GEMM_curve", "IHD") - 169.7) < .05,
          abs(g1c("GBD_curve_tmrel", "Lung cancer") - 31.6) < .05, abs(g1c("GEMM_curve", "Lung cancer") - 48.5) < .05,
          abs(g1c("GBD_curve_tmrel", "LRI") - 9.2) < .05, abs(g1c("GEMM_curve", "LRI") - 16.2) < .05)
rng1 <- bc1[, .(xl = min(v), xr = max(v), near = diff(range(v)) < 40), by = cause]
bc1[rng1, on = "cause", `:=`(xl = i.xl, xr = i.xr, near = i.near)]
bc1[, `:=`(x = fifelse(near, v, fifelse(abs(v - xl) < 1e-9, xl - 6, xr + 8)), h = fifelse(near, .5, fifelse(abs(v - xl) < 1e-9, 1, 0)),
           vj = fifelse(near, fifelse(abs(v - xl) < 1e-9, -1.2, 2), .5))]
pB <- ggplot(bc1, aes(v, cause)) +
  geom_segment(data = rng1, aes(x = xl, xend = xr, y = cause, yend = cause), colour = "grey75", linewidth = .5, inherit.aes = FALSE) +
  geom_point(aes(colour = eng), size = 2.6) +
  geom_text(aes(x = x, label = num(v), hjust = h, vjust = vj), size = 2.9, colour = "grey20") +
  scale_colour_manual(values = COL1, breaks = names(COL1), name = NULL) +
  scale_x_continuous(breaks = seq(0, 200, 50), limits = c(-25, 240)) +
  labs(x = "Avoided deaths in 2023 (thousands)", y = NULL) + thm + noleg
ggsave(file.path(fig, "fig11_supp_engines.png"),
       (pan(pA, "A") | pan(pB, "B")) + plot_layout(widths = c(1.25, 1)) & tagthm,
       width = 7, height = 4.4, dpi = 300)

# ================= fig12：环境份额（补充图 S3；附录 5；主稿表 1 与表 S2） =================
# 2026-12-08 撤掉原 A/B（Deaths 加权 PAF 轨迹——与补充图 S2 的 A/B 同构，外审意见：两张图都在画中印 PAF 拆分）；
# 保留份额轨迹（新 A/B，带跨病因带）与分病因终点水平（新 C）。聚合 PAF 的数值在主稿表 1，逐病因轨迹在补充图 S2A/B
HA <- fread("output/multi_audit/hap_share_aggregate.csv")
HC <- fread("output/multi_audit/hap_share_share_constancy.csv")
HB <- fread("output/multi_audit/hap_share_by_cause.csv")[comparable == TRUE]
YRS_IN <- c(2011L, 2013L, 2017L, 2020L, 2023L)                                             # 表 S2：印度取提取的年份
sel <- function(d) d[(location == "China" & year %in% 2013:2023) | (location == "India" & year %in% YRS_IN)]
ha <- merge(sel(HA), sel(HC)[, .(location, year, s_min, s_max)], by = c("location", "year"))
setorder(ha, location, year)
h2 <- function(l, y, k) ha[location == l & year == y][[k]]
stopifnot(nrow(ha) == 16L, all(ha[location == "China"]$year == 2013:2023), all(ha[location == "India"]$year == YRS_IN),
          abs(h2("China", 2013L, "share_oap") - 0.660) < .0005, abs(h2("China", 2023L, "share_oap") - 0.895) < .0005,       # 主稿表 1：份额 0·660 → 0·895
          abs(h2("India", 2013L, "share_oap") - 0.332) < .0005, abs(h2("India", 2023L, "share_oap") - 0.528) < .0005,
          abs(h2("China", 2023L, "s_min") - 0.877) < .0005, abs(h2("China", 2023L, "s_max") - 0.913) < .0005,
          abs(h2("China", 2013L, "paf_hap") - 0.136) < .0005, abs(h2("China", 2023L, "paf_pm") - 0.292) < .0005,
          abs(h2("India", 2023L, "paf_oap") - 0.204) < .0005)
xb <- function(loc) if (loc == "China") seq(2013, 2023, 2) else YRS_IN
ps <- function(loc) ggplot(ha[location == loc], aes(year, share_oap)) +
  geom_ribbon(aes(ymin = s_min, ymax = s_max), fill = "grey30", alpha = .15) +
  geom_line(colour = "grey10", linewidth = .9) + geom_point(size = 1.8, colour = "grey10") +
  scale_x_continuous(breaks = xb(loc)) + scale_y_continuous(breaks = seq(.3, .9, .2)) +
  coord_cartesian(ylim = c(.25, .95)) +
  labs(x = NULL, y = "Ambient share s") + thm
# C：分病因 2013→2023（表 S2）。两个 PAF 面板用同一纵轴范围，便于对照
CA5 <- c("IHD", "Stroke", "COPD", "Lung cancer", "T2DM")
hs <- HB[year %in% c(2013L, 2023L) & cause %in% CA5]
setorder(hs, location, cause, year)
h3 <- function(l, c, y, k) hs[location == l & cause == c & year == y][[k]]
stopifnot(nrow(hs) == 20L, abs(h3("China", "COPD", 2013L, "share_oap") - 0.637) < .0005, abs(h3("China", "IHD", 2023L, "paf_oap") - 0.275) < .0005,
          abs(h3("China", "Lung cancer", 2023L, "paf_hap") - 0.021) < .0005, abs(h3("India", "COPD", 2023L, "share_oap") - 0.480) < .0005,
          abs(h3("India", "IHD", 2023L, "share_oap") - 0.576) < .0005, abs(h3("India", "T2DM", 2013L, "paf_hap") - 0.124) < .0005)
MSR <- c(paf_oap = "PAF_OAP", paf_hap = "PAF_HAP", share_oap = "Ambient share s")
sl <- rbind(hs[, .(location, cause, msr = "paf_oap", year, y = paf_oap)], hs[, .(location, cause, msr = "paf_hap", year, y = paf_hap)],
            hs[, .(location, cause, msr = "share_oap", year, y = share_oap)])
sl[, `:=`(msr = factor(MSR[msr], levels = MSR),
           cause = factor(cause, levels = CA5, labels = c("IHD", "Stroke", "COPD", "Lung cancer", "Diabetes mellitus")))]   # 2026-12-13：显示名；表里的键仍是 T2DM（GBD 2023 的病因 587 是各型合计）
sl <- sl[order(location, msr, cause, year)]
RNG <- data.table(expand.grid(location = c("China", "India"), msr = MSR, y = c(0, .5, .25, .95), year = 2013L))
RNG <- RNG[(msr != "Ambient share s" & y %in% c(0, .5)) | (msr == "Ambient share s" & y %in% c(.25, .95))][, msr := factor(msr, levels = MSR)]
pE <- ggplot(sl, aes(year, y, colour = cause)) +
  geom_blank(data = RNG, aes(x = year, y = y), inherit.aes = FALSE) +   # 空白数据定下各列的纵轴范围：两个 PAF 面板同为 0–0·5，份额面板 0·25–0·95
  geom_line(linewidth = .75) + geom_point(size = 1.7) +
  facet_grid(location ~ msr, scales = "free_y") +
  scale_colour_brewer(palette = "Dark2", name = NULL) +
  scale_x_continuous(breaks = c(2013, 2023)) +
  coord_cartesian(xlim = c(2012.6, 2023.4)) +
  guides(colour = guide_legend(nrow = 2)) +   # 一行五个分病因放不下（T2DM 会被裁掉），两行
  labs(x = NULL, y = NULL) + thm
ggsave(file.path(fig, "fig12_supp_paf_share.png"),
       ((pan(ps("China"), "A") | pan(ps("India"), "B")) / pan(pE, "C")) +
         plot_layout(heights = c(1, 1.45), guides = "collect") & tagthm &
         theme(legend.position = "bottom", legend.direction = "horizontal"),   # 图例收成整幅一个（放面板里会被裁宽——5 项分病因放不下）
       width = 7, height = 7.4, dpi = 300)

# ================= fig13：分病因避免死亡与各引擎寿命年（补充图 S3；表 S4、S5） =================
bcF <- fread("output/engine_matrix/by_cause_full_years.csv")
bcK <- fread("output/engine_matrix/by_cause_ui_key_years.csv")
emA <- fread("output/engine_matrix/engine_matrix.csv")[engine == "A" & metric == "annual" & year %in% 2014:2023]
CAUSES <- c("IHD", "Stroke", "COPD", "Lung cancer", "LRI")
ca <- rbind(bcF[year %in% 2014:2023 & cause %in% CAUSES, .(cause, year, v = value, lo = lower, hi = upper)],
            bcK[cause %in% CAUSES, .(cause, year, v = value, lo = lower, hi = upper)])
ca <- unique(ca, by = c("cause", "year"), fromLast = TRUE)                                # 关键年取 R/49 的区间，其余年取 R/56（同表 S4）
ca <- ca[order(cause, year)]
stopifnot(nrow(ca) == 50L, abs(ca[cause == "COPD" & year == 2023L]$v / 1e3 - 137.7) < .05, abs(ca[cause == "COPD" & year == 2023L]$lo / 1e3 - 112.8) < .05,
          abs(ca[cause == "LRI" & year == 2019L]$hi / 1e3 - 6.9) < .05, abs(ca[cause == "Lung cancer" & year == 2023L]$hi / 1e3 - 36.8) < .05,
          nrow(emA) == 10L, abs(emA[year == 2023L]$value / 1e3 - 422.5) < .05, abs(emA[year == 2023L]$lower / 1e3 - 387.3) < .05, abs(emA[year == 2023L]$upper / 1e3 - 455.7) < .05,
          abs(emA[year == 2022L]$lower / 1e3 - 398.6) < .05, abs(emA[year == 2021L]$upper / 1e3 - 421.4) < .05,                 # 表 S4 合计列（引擎 A 的联合抽样区间）
          all(abs(bcF[cause == "Total" & year %in% 2014:2023][order(year)]$lower - emA$lower) < 1e-6))                        # by_cause_full_years 的合计行取同一区间
ca[, cause := factor(cause, levels = CAUSES)]
pA <- ggplot(ca, aes(year, v / 1e3)) +
  geom_ribbon(aes(ymin = lo / 1e3, ymax = hi / 1e3), fill = "steelblue", alpha = .18) +
  geom_line(colour = "steelblue", linewidth = .8) +
  geom_hline(yintercept = 0, colour = "grey55", linewidth = .3) +
  facet_wrap(~cause, nrow = 1, scales = "free_y") +
  scale_x_continuous(breaks = c(2014, 2018, 2023)) +
  coord_cartesian(xlim = c(2013.6, 2023.4)) +
  labs(x = NULL, y = "Avoided deaths\nper year (thousands)") + thm
# B、C：寿命年（表 S5）
yl <- fread("output/engine_matrix/yll_matrix.csv")
ya <- yl[metric == "annual" & year %in% 2014:2023][order(engine, year)]
yc <- yl[metric %in% c("cum_2014_2023", "cum_2014_2019"), .(engine, per = factor(metric, levels = c("cum_2014_2019", "cum_2014_2023"),
     labels = c("Cumulative\nto 2019", "Cumulative\n2014\u20132023")), v = value / 1e6, lo = lower / 1e6, hi = upper / 1e6)]
y3 <- function(e, m, y, k = "value") yl[engine == e & metric == m & (year == y | (m != "annual" & is.na(year)))][[k]] / 1e6
stopifnot(nrow(ya) == 50L, nrow(yc) == 10L,
          abs(y3("A", "annual", 2023L) - 7.28) < .005, abs(y3("A", "annual", 2023L, "lower") - 6.69) < .005, abs(y3("A", "annual", 2023L, "upper") - 7.80) < .005,
          abs(y3("E", "annual", 2023L) - 9.67) < .005, abs(y3("E", "annual", 2023L, "lower") - 8.79) < .005, abs(y3("E", "annual", 2023L, "upper") - 10.29) < .005,
          abs(y3("A", "cum_2014_2023", NA) - 40.72) < .005, abs(y3("A", "cum_2014_2023", NA, "lower") - 38.91) < .005, abs(y3("A", "cum_2014_2023", NA, "upper") - 41.92) < .005,
          abs(y3("E", "cum_2014_2023", NA) - 53.63) < .005, abs(y3("B", "cum_2014_2023", NA) - 32.15) < .005, abs(y3("E", "cum_2014_2019", NA) - 18.18) < .005,
          abs(y3("E", "cum_2014_2019", NA, "lower") - 16.80) < .005, abs(y3("E", "cum_2014_2019", NA, "upper") - 18.98) < .005,       # 表 S5 的 E 行（累计到 2019 的区间补齐）
          abs(y3("A", "cum_2014_2019", NA) - 13.66) < .005)
ya[, eng := factor(ENG5[engine], levels = ENG5)]
yc[, `:=`(eng = factor(ENG5[engine], levels = ENG5), xp = as.numeric(per) + (match(engine, names(ENG5)) - 3) * .13)]
pB <- ggplot(ya, aes(year, value / 1e6)) +
  geom_ribbon(data = ya[engine == "A"], aes(ymin = lower / 1e6, ymax = upper / 1e6), fill = "steelblue", alpha = .15) +
  geom_line(aes(colour = eng), linewidth = .8) +
  geom_point(data = ya[year %in% c(2017L, 2019L, 2020L)], aes(colour = eng), size = 1.6) +
  geom_segment(data = ya[year == 2023L], aes(x = year, xend = year, y = lower / 1e6, yend = upper / 1e6, colour = eng), linewidth = .55) +
  geom_point(data = ya[year == 2023L], aes(colour = eng), size = 2.1) +
  scale_colour_manual(values = COL5, breaks = names(COL5), name = NULL) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  scale_x_continuous(breaks = c(2014, 2017, 2019, 2021, 2023)) +
  coord_cartesian(xlim = c(2013.6, 2023.5), ylim = c(-.4, 11.3)) +
  labs(x = NULL, y = "Avoided life-years\nper year (millions)") + thm
pC <- ggplot(yc, aes(xp, v)) +
  geom_segment(aes(xend = xp, y = lo, yend = hi, colour = eng), linewidth = .55) +
  geom_point(aes(colour = eng), size = 2.1) +
  geom_text(data = yc[engine == "A"], aes(xp, v, label = num(v, 2)), vjust = -2.6, size = 2.7, colour = "grey20") +
  scale_colour_manual(values = COL5, breaks = names(COL5), name = NULL) +
  scale_x_continuous(breaks = 1:2, labels = levels(yc$per), limits = c(.45, 2.55)) +
  coord_cartesian(ylim = c(0, 60)) +
  labs(x = NULL, y = "Cumulative avoided\nlife-years (millions)") + thm + noleg
ggsave(file.path(fig, "fig13_supp_cause_yll.png"),
       (pan(pA, "A") / (pan(pB, "B") | pan(pC, "C")) + plot_layout(widths = c(1.3, 1))) + plot_layout(heights = c(1, 1.3)) & tagthm,
       width = 7, height = 6.6, dpi = 300)

# ================= fig14：印度（补充图 S6；附录 10） =================
IES <- fread("output/burden_india/india_engine_sensitivity.csv")
stopifnot(nrow(IES) == 3L, abs(IES[engine == "GBD_anchored_all6"]$value / 1e3 + 414.3) < .05, abs(IES[engine == "GBD_curve_25_5"]$value / 1e3 + 341.5) < .05,
          abs(IES[engine == "GEMM_25_5"]$value / 1e3 + 401.3) < .05,
          abs(IES[engine == "GBD_curve_25_5"]$upper / 1e3 + 316.8) < .05, abs(IES[engine == "GBD_curve_25_5"]$lower / 1e3 + 365.0) < .05,   # 附录 10 正文：342,000 (317,000–365,000)
          abs(IES[engine == "GEMM_25_5"]$upper / 1e3 + 369.9) < .05, abs(IES[engine == "GEMM_25_5"]$lower / 1e3 + 423.1) < .05)             # 401,000 (370,000–423,000)
cn23 <- emA[year == 2023L]
ie <- function(e, k) IES[engine == e][[k]]
q5 <- data.table(row = 4:1, eng = c("A", "A", "C", "E"),
   lab = c("China, realised\n(2013 exposure held constant)\nGBD anchored, ages 2+", "India on China's relative path\nGBD anchored, ages 2+",   # 图内不用内部简称，写完整说法（同图注）
           "India on China's relative path\nGBD curve, 25+ five causes", "India on China's relative path\nGEMM, 25+ five causes"),
   v  = c(cn23$value, -ie("GBD_anchored_all6", "value"), -ie("GBD_curve_25_5", "value"), -ie("GEMM_25_5", "value")) / 1e3,     # 该表的值带负号（避免的死亡记为负）
   lo = c(cn23$lower, -ie("GBD_anchored_all6", "lower"), -ie("GBD_curve_25_5", "lower"), -ie("GEMM_25_5", "lower")) / 1e3,
   hi = c(cn23$upper, -ie("GBD_anchored_all6", "upper"), -ie("GBD_curve_25_5", "upper"), -ie("GEMM_25_5", "upper")) / 1e3)
q5[2:4, c("lo", "hi") := .(hi, lo)]                                                        # 负值翻转后，原 lower 是区间上端
stopifnot(all(q5$lo < q5$v & q5$v < q5$hi), abs(q5$v[1] - 422.5) < .05, abs(q5$v[2] - 414.3) < .05,
          abs(q5$lo[2] - 383.0) < .05, abs(q5$hi[2] - 442.8) < .05)
# B 的数据：印度前看阶梯（表 S7）；纵轴为相对 2023 年的年度变化，趋势延续为负（死亡增加）
IL <- fread("output/burden_india/india_forward_ladder.csv")
SH3 <- c(cut = "Percentage cut", who = "WHO 2021 target", trend = "Trend continued")
SHP <- setNames(c(16, 21, 17), SH3)                                                         # 实心圆、空心圆、三角形
IL[, `:=`(cls = factor(SH3[class], levels = SH3), eng = factor(ENG3[engine], levels = ENG3))]
setorder(IL, eng, rung)
lv <- function(e, lab, k = "avoidable") IL[engine == e & label == lab][[k]] / 1e3
stopifnot(nrow(IL) == 30L, uniqueN(IL$label) == 10L, IL[, uniqueN(rung), by = eng]$V1 == c(10L, 10L, 10L),
          abs(lv("GBD anchored", "-20% vs 2023") - 180.8) < .05, abs(lv("GBD curve", "-20% vs 2023") - 140.1) < .05, abs(lv("GEMM", "-20% vs 2023") - 181.3) < .05,
          abs(lv("GBD anchored", "WHO AQG (5)") - 1605.3) < .05, abs(lv("GBD curve", "WHO IT-2 (25)") - 482.7) < .05, abs(lv("GEMM", "WHO IT-2 (25)") - 587.2) < .05,
          abs(lv("GBD curve", "current trend, 2030") + 14.0) < .05, abs(lv("GEMM", "current trend, 2035") + 31.7) < .05,
          abs(lv("GBD anchored", "WHO IT-1 (35)", "lower") - 327.4) < .05, abs(lv("GEMM", "WHO IT-4 (10)", "upper") - 1151.4) < .05)
q5[, eng := factor(ENG3[eng], levels = ENG3)]
LG <- CJ(eng = ENG3, cls = SH3, unique = TRUE)[, `:=`(eng = factor(eng, levels = ENG3), cls = factor(cls, levels = SH3), v = 470, row = 2.5)]
pA <- ggplot(q5, aes(v, row)) +
  geom_segment(aes(x = lo, xend = hi, yend = row, colour = eng), linewidth = .6) +
  geom_point(aes(colour = eng), size = 2.2) +
  geom_text(aes(x = hi + 6, label = paste0(num(v), " (", num(lo), "\u2013", num(hi), ")")), hjust = 0, size = 2.8, colour = "grey20") +
  geom_point(data = LG, aes(v, row, colour = eng, shape = cls), alpha = 0, inherit.aes = FALSE) +   # 只为生成图例的键：透明点，override.aes 让图例里的点可见
  scale_colour_manual(values = COL3, breaks = names(COL3), name = NULL) +
  scale_shape_manual(values = SHP, name = NULL) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE, order = 1, override.aes = list(alpha = 1)),
         shape = guide_legend(nrow = 2, byrow = TRUE, order = 2, override.aes = list(alpha = 1))) +
  scale_y_continuous(breaks = 1:4, labels = q5[order(row)]$lab) +
  scale_x_continuous(breaks = seq(300, 500, 100), limits = c(300, 700)) +
  labs(x = "Avoided deaths in 2023\n(thousands)", y = NULL) + thm +
  theme(axis.text.y = element_text(size = 8.6, lineheight = .95), legend.box = "vertical", legend.box.just = "left")   # 两个图例放在 A 面下方并上下叠放（B 面下方放不下）
pB <- ggplot(IL, aes(rung, avoidable / 1e3)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = .3) +
  geom_vline(xintercept = 54.1, linetype = 3, colour = "grey40") +
  geom_line(aes(colour = eng), linewidth = .8) +
  geom_segment(aes(x = rung, xend = rung, y = lower / 1e3, yend = upper / 1e3, colour = eng), linewidth = .55) +
  geom_point(data = IL[cls != "WHO 2021 target"], aes(colour = eng, shape = cls), size = 2.2) +
  geom_point(data = IL[cls == "WHO 2021 target"], aes(colour = eng, shape = cls), size = 2.6, fill = "white", stroke = 1.1) +
  scale_shape_manual(values = SHP, guide = "none") +
  scale_colour_manual(values = COL3, guide = "none") +
  scale_x_reverse(breaks = seq(5, 55, 10), limits = c(58.5, 1.5)) +
  scale_y_continuous(breaks = seq(-400, 1600, 400)) +
  annotate("text", 47, 1540, size = 2.9, colour = "grey25", label = "2023 level\n(54\u00b71 \u00b5g/m\u00b3)") +
  labs(x = expression("Ambient PM"[2.5]*" in India ("*mu*"g/m"^3*")"), y = "Change in annual deaths\n(thousands)") + thm + noleg
ggsave(file.path(fig, "fig14_supp_india_ladder.png"),
       (pan(pA, "A") | pan(pB, "B")) + plot_layout(widths = c(1.2, 1.25)) & tagthm,
       width = 7, height = 5.3, dpi = 300)

# ================= fig15：端点敏感性，相对主估计的偏离（补充图 S7；表 S11） =================
SV <- fread("output/supp_analyses/sens_v017.csv")
ORD7 <- c("primary|as published", "anchor_up|C0=52.7", "anchor_up|C0=53.6", "anchor_up|C0=53.7", "anchor_up|C0=54.7", "anchor_up|C0=55.5", "anchor_up|C0=56.0",
          "share_jump_removed|s2023=0.824 (x0.920)", "share_jump_removed|s2023=0.839 (x0.937)", "deaths_2019_base|deaths of every year set to the 2019 cell values")
an15 <- SV[(metric == "annual" & year %in% c("2017", "2019", "2020", "2023")) | (metric == "cum_2014_2023" & year == "2023")]
an15[, `:=`(k = paste(analysis, detail, sep = "|"), per = paste(metric, year, sep = "|"))]
stopifnot(nrow(an15) == 50L, setequal(unique(an15$k), ORD7), uniqueN(an15$per) == 5L)
pr15 <- an15[k == ORD7[1], .(per, pv = value)]
an15 <- pr15[an15, on = "per"]
an15[, `:=`(x = match(per, c("annual|2017", "annual|2019", "annual|2020", "annual|2023", "cum_2014_2023|2023")), dev = (value / pv - 1) * 100)]
an15[, grp := fifelse(k == ORD7[1], "primary", fifelse(grepl("^anchor_up", k), "anchor", fifelse(grepl("^share", k), "share", "deaths")))]
d7 <- function(kk, pp) an15[k == kk & per == pp]$dev
stopifnot(abs(an15[k == ORD7[1]]$dev) < 1e-9,
          round(d7(ORD7[2], "annual|2023")) == 4, round(d7(ORD7[4], "annual|2023")) == 8, round(d7(ORD7[5], "annual|2023")) == 12, round(d7(ORD7[7], "annual|2023")) == 17,   # 附录 17 正文：+4%、+8%、+12%、+17%
          round(d7(ORD7[8], "annual|2023")) == 3, round(d7(ORD7[9], "annual|2023")) == 2,                                                            # 3% 和 2%
          all(abs(an15[k %in% ORD7[8:9] & per != "annual|2023" & per != "cum_2014_2023|2023"]$dev) < 1e-9),                                           # 份额只经 (1 − PAF) 进入 2023 年
          abs(an15[k == ORD7[10] & per == "annual|2019"]$dev) < 1e-9, abs(d7(ORD7[10], "annual|2017") + 6.2) < .05, abs(d7(ORD7[10], "annual|2023") + 13.1) < .05,
          round(d7(ORD7[7], "annual|2017")) == 46, round(d7(ORD7[2], "cum_2014_2023|2023")) == 7, round(d7(ORD7[7], "cum_2014_2023|2023")) == 29)   # 2017 年的相对偏离最大
an15[, x := factor(x, levels = 1:5, labels = c("2017", "2019", "2020", "2023", "Cumulative\n2014\u20132023"))]
ACOL <- setNames(c("#fcae91", "#fb6a4a", "#de2d26", "#cb181d", "#a50f15", "#67000d"), ORD7[2:7])       # 2013 锚点由低到高：红色由浅到深
SCOL <- setNames(c("#2171b5", "#6baed6"), ORD7[8:9])
p15 <- ggplot(an15[grp != "primary"], aes(x, dev, group = k)) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = .35) +
  geom_vline(xintercept = 4.5, linetype = 3, colour = "grey55") +
  geom_line(aes(colour = k), linewidth = .7) + geom_point(aes(colour = k), size = 1.6) +
  scale_colour_manual(values = c(ACOL, SCOL, setNames("darkgreen", ORD7[10])), guide = "none") +
  scale_x_discrete(expand = expansion(add = c(.25, 2.15))) +
  scale_y_continuous(breaks = seq(-10, 50, 10)) +
  coord_cartesian(ylim = c(-16.5, 53)) +
  annotate("text", 5.52, 51, hjust = 0, size = 2.9, colour = "grey20", label = "2013 exposure") +   # 右侧直接标注：六条红线自下而上为 52·7 … 56·0 µg/m³
  annotate("text", 5.52, 48.5, hjust = 0, size = 2.9, colour = "grey20", label = "held at (\u00b5g/m\u00b3)") +
  annotate("text", 5.52, d7(ORD7[2], "cum_2014_2023|2023"), hjust = 0, size = 2.9, colour = "grey20", label = "52\u00b77") +
  annotate("text", 5.52, (d7(ORD7[3], "cum_2014_2023|2023") + d7(ORD7[4], "cum_2014_2023|2023")) / 2, hjust = 0, size = 2.9, colour = "grey20", label = "53\u00b76, 53\u00b77") +
  annotate("text", 5.52, d7(ORD7[5], "cum_2014_2023|2023"), hjust = 0, size = 2.9, colour = "grey20", label = "54\u00b77") +
  annotate("text", 5.52, d7(ORD7[6], "cum_2014_2023|2023"), hjust = 0, size = 2.9, colour = "grey20", label = "55\u00b75") +
  annotate("text", 5.52, d7(ORD7[7], "cum_2014_2023|2023"), hjust = 0, size = 2.9, colour = "grey20", label = "56\u00b70") +
  annotate("text", 5.52, 3.4, hjust = 0, size = 2.9, colour = "grey20", label = "2023 share 0\u00b7824, 0\u00b7839") +
  annotate("text", 5.52, d7(ORD7[10], "cum_2014_2023|2023"), hjust = 0, size = 2.9, colour = "grey20", label = "Deaths at 2019 values") +
  labs(x = NULL, y = "Difference from the primary estimate (%)") + thm
ggsave(file.path(fig, "fig15_supp_endpoint_sens.png"), pan(p15, "A") & tagthm, width = 7, height = 4.6, dpi = 300)

# ================= fig16：死亡计数误差与区间（补充图 S8；表 S14） =================
DP <- fread("output/engine_matrix/death_error_persistence.csv")
A8 <- c("independent", "persistent_cell", "shared_cause")
LA8 <- c(independent = "Independent errors\n(year to year)", persistent_cell = "Persistent within\nage \u00d7 sex \u00d7 cause cell",   # 2026-12-08：正文自 v0.27 起以“格子内持续”为累计总量的主区间，独立抽样一行不再写 main analysis
         shared_cause = "One error per cause\n(all cells and years)")
M8 <- data.table(m = c("annual", "annual", "cum_2014_2019", "cum_2014_2023", "cum_2014_2023"), y = c("2019", "2023", "2019", "2023", "2023"), row = 5:1)
d8 <- function(a, m, y, k) as.numeric(DP[analysis == a & metric == m & year == y][[k]])
g8 <- rbindlist(lapply(A8, function(a) rbindlist(lapply(seq_len(nrow(M8)), function(i) {
  m <- M8[i]; yl8 <- i == 5L                                                                    # 第五行（最上，row = 1）是累计寿命年，用 yll_ 前缀的列
  data.table(a = a, row = m$row, lo = d8(a, m$m, m$y, if (yl8) "yll_rel_lower" else "rel_lower") * 100,
             hi = d8(a, m$m, m$y, if (yl8) "yll_rel_upper" else "rel_upper") * 100)}))))
g8[, a := factor(LA8[a], levels = LA8)]
pt8 <- c(d8("independent", "cum_2014_2023", "2023", "yll_value") / 1e6, d8("independent", "cum_2014_2023", "2023", "value") / 1e3,
         d8("independent", "cum_2014_2019", "2019", "value") / 1e3, d8("independent", "annual", "2023", "value") / 1e3, d8("independent", "annual", "2019", "value") / 1e3)
LAB8 <- c(sprintf("Life-years, cumulative 2014\u20132023\n%s million (point estimate)", num(pt8[1], 2)), sprintf("Deaths, cumulative 2014\u20132023\n%s thousand (point estimate)", num(pt8[2])),
          sprintf("Deaths, cumulative to 2019\n%s thousand (point estimate)", num(pt8[3])), sprintf("Deaths in 2023\n%s thousand (point estimate)", num(pt8[4])),
          sprintf("Deaths in 2019\n%s thousand (point estimate)", num(pt8[5])))
stopifnot(nrow(g8) == 15L, abs(pt8[1] - 40.72) < .005, abs(pt8[2] - 2336.4) < .05, abs(pt8[3] - 772.4) < .05, abs(pt8[4] - 422.5) < .05, abs(pt8[5] - 255.5) < .05,
          abs(d8("independent", "cum_2014_2023", "2023", "rel_lower") * 100 + 4.4) < .05, abs(d8("independent", "cum_2014_2023", "2023", "rel_upper") * 100 - 3.1) < .05,
          abs(d8("persistent_cell", "cum_2014_2023", "2023", "rel_lower") * 100 + 6.8) < .05, abs(d8("persistent_cell", "cum_2014_2023", "2023", "rel_upper") * 100 - 6.5) < .05,
          abs(d8("shared_cause", "cum_2014_2023", "2023", "rel_lower") * 100 + 13.2) < .05, abs(d8("shared_cause", "cum_2014_2023", "2023", "rel_upper") * 100 - 15.1) < .05,
          abs(d8("shared_cause", "annual", "2023", "rel_upper") * 100 - 19.9) < .05, all(g8$lo < 0 & g8$hi > 0),
          all(DP[analysis == "persistent_cell"]$value == DP[analysis == "independent"]$value),
          all(DP[analysis == "shared_cause"]$value == DP[analysis == "independent"]$value))            # 三种假设的点估计相同，只有区间不同
p16 <- ggplot(g8, aes(row)) +     # 横轴为 95% 区间相对点估计的偏离（%），纵轴五项指标
  geom_vline(xintercept = 0, colour = "grey40", linewidth = .3) +
  geom_segment(aes(x = lo, xend = hi, y = row, yend = row), colour = "grey25", linewidth = .7) +
  geom_point(aes(x = 0, y = row), size = 2.2, colour = "firebrick") +
  facet_grid(. ~ a) +
  scale_y_continuous(breaks = 5:1, labels = LAB8) +
  scale_x_continuous(breaks = seq(-20, 20, 10), limits = c(-21.5, 21.5)) +
  labs(x = "95% interval as % above or below the point estimate", y = NULL) + thm +
  theme(strip.text = element_text(size = 9.5), axis.text.y = element_text(size = 9), panel.spacing = grid::unit(1.4, "lines"))
ggsave(file.path(fig, "fig16_supp_death_error.png"), pan(p16, "A") & tagthm, width = 7, height = 4.1, dpi = 300)

# ================= fig17：逐省代入（补充图 S9；表 S15） =================
PA <- fread("output/engine_matrix/province_aggregation.csv")
an9 <- PA[metric == "annual"][order(year)]; cu9 <- PA[metric == "cumulative 2014-2023"]
#   2026-12-13（主稿 v0.32 / 补充材料 v0.17）：图例键与纵轴题不再写 engine（稿子里该词已改为 method），卫星一组按暴露来源写；APP 与 COL9 的键必须逐字相同
APP <- c(A_national = "National mean\n(satellite exposure)", A_level = "Provincial 2013 levels,\nnational decline",
         A_decline = "National level,\nprovincial declines", A_province = "Province by province")
COL9 <- c("National mean\n(satellite exposure)" = "grey25", "Provincial 2013 levels,\nnational decline" = "darkorange3",
          "National level,\nprovincial declines" = "darkgreen", "Province by province" = "steelblue")
g9 <- function(y, k) an9[year == y][[k]] / 1e3
stopifnot(nrow(an9) == 10L, abs(g9(2017L, "A_national") - 107.0) < .05, abs(g9(2019L, "A_province") - 178.3) < .05, abs(g9(2023L, "A_province") - 314.9) < .05,
          abs(g9(2023L, "A_level") - 374.6) < .05, abs(g9(2020L, "A_decline") - 276.5) < .05, abs(g9(2023L, "A_national") - 349.1) < .05,
          abs(cu9$A_national / 1e3 - 1850.7) < .05, abs(cu9$A_province / 1e3 - 1643.8) < .05, abs(cu9$ratio - 0.8881) < .0005, abs(cu9$ratio_level - 1.0736) < .0005,
          abs(cu9$ratio_decline - 1.0405) < .0005, round(an9[year == 2017L]$ratio, 2) == 0.81, round(an9[year == 2020L]$ratio, 2) == 0.92,
          all(an9[year >= 2016L]$ratio < 1), all(an9[year >= 2016L]$ratio_level > 1), all(an9[year >= 2016L]$ratio_decline > 1))   # 附录 18 正文：2016 年起逐年偏低
l9 <- melt(an9[, .(year = as.integer(year), A_national, A_level, A_decline, A_province)], id.vars = "year", variable.name = "app", value.name = "v")
l9[, app := factor(APP[as.character(app)], levels = APP)]
l9 <- l9[order(app, year)]
pA <- ggplot(l9, aes(year, v / 1e3, colour = app)) +
  geom_hline(yintercept = 0, colour = "grey55", linewidth = .3) +
  geom_line(linewidth = .8) + geom_point(size = 1.4) +
  scale_colour_manual(values = COL9, breaks = names(COL9), name = NULL) +
  guides(colour = guide_legend(nrow = 4, byrow = TRUE)) +
  scale_x_continuous(breaks = c(2014, 2018, 2023)) +
  coord_cartesian(xlim = c(2013.6, 2023.4)) +
  labs(x = NULL, y = "Avoided deaths per year\n(thousands; satellite exposure)") + thm +
  theme(legend.text = element_text(size = 9), legend.key.size = grid::unit(3.5, "pt"))
# B：相对全国均值计算的比值，2016 年起（此前两年全国值接近零，比值无意义；表 S15 也只列 2017 年以后）；菱形为累计 2014–2023 的比值
RAT <- c(ratio = "Province by province", ratio_level = "Provincial 2013 levels,\nnational decline", ratio_decline = "National level,\nprovincial declines")
COLR <- COL9[RAT]
r9 <- melt(an9[year >= 2016L, .(year = as.integer(year), ratio, ratio_level, ratio_decline)], id.vars = "year", variable.name = "app", value.name = "v")
r9[, app := factor(RAT[as.character(app)], levels = RAT)]
r9 <- r9[order(app, year)]
cu9l <- data.table(app = factor(RAT, levels = RAT), year = 2024.4, v = c(cu9$ratio, cu9$ratio_level, cu9$ratio_decline))
pB <- ggplot(r9, aes(year, v, colour = app)) +
  geom_hline(yintercept = 1, colour = "grey40", linewidth = .3) +
  geom_vline(xintercept = 2023.75, linetype = 3, colour = "grey55") +
  geom_line(linewidth = .8) + geom_point(size = 1.4) +
  geom_segment(data = cu9l, aes(x = year, xend = year, y = .79, yend = v), linetype = 3, linewidth = .35, colour = "grey55", inherit.aes = FALSE) +
  geom_point(data = cu9l, aes(year, v), shape = 18, size = 2.8, colour = "grey10", inherit.aes = FALSE) +
  geom_text(data = cu9l, aes(year + .55, v, label = num(v, 2)), hjust = 0, size = 2.8, colour = "grey20", inherit.aes = FALSE) +
  annotate("text", 2023.5, .705, hjust = 1, vjust = 0, size = 2.7, colour = "grey35", label = "Cumulative\n2014\u20132023") +
  scale_colour_manual(values = COLR, breaks = names(COLR), name = NULL) +
  scale_x_continuous(breaks = c(2016, 2020, 2023)) + scale_y_continuous(breaks = seq(.8, 1.1, .1)) +
  coord_cartesian(xlim = c(2015.6, 2026.9), ylim = c(.68, 1.12)) +
  labs(x = NULL, y = "Ratio to the national\nmean calculation") + thm + noleg
PC <- fread("output/engine_matrix/province_aggregation_by_cause_2023.csv")
CBC <- c("COPD", "Stroke", "LRI", "IHD", "Lung cancer")
pc <- PC[cause %in% CBC]
pc[, cause := factor(cause, levels = rev(CBC))]
stopifnot(abs(pc[cause == "COPD"]$ratio - 0.9413) < .0005, abs(pc[cause == "Stroke"]$ratio - 0.8905) < .0005, abs(pc[cause == "IHD"]$ratio - 0.8810) < .0005,
          abs(pc[cause == "Lung cancer"]$ratio - 0.8426) < .0005, abs(pc[cause == "LRI"]$ratio - 0.8885) < .0005, PC[cause == "T2DM"]$A_national < 50)   # T2DM 每年不足 0·1 千，不入图（同正文）
pC <- ggplot(pc, aes(ratio, cause)) +
  geom_vline(xintercept = 1, linetype = 3, colour = "grey45") +
  geom_segment(aes(x = 1, xend = ratio, yend = cause), colour = "grey75", linewidth = .5) +
  geom_point(size = 2.6, colour = "steelblue") +
  geom_text(aes(label = num(ratio, 2)), hjust = -.5, size = 2.8, colour = "grey20") +
  scale_x_continuous(breaks = seq(.8, 1, .1), limits = c(.8, 1.07)) +
  labs(x = "Ratio in 2023", y = NULL) + thm
ggsave(file.path(fig, "fig17_supp_province.png"),
       (pan(pA, "A") | pan(pB, "B") | pan(pC, "C")) + plot_layout(widths = c(1.1, 1.3, 1)) & tagthm,
       width = 7, height = 5.5, dpi = 300)

cat("seven supplementary figures (fig11, fig12, fig13, fig14, fig15, fig16, fig17) written to", fig, "\n")
