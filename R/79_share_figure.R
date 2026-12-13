# 79_share_figure.R —— 补充图 S2（主稿 v0.26 起自正文图 1 移入补充材料；主稿 v0.33）：GBD 环境归因是含家庭份额的拆分（三行五格，7×10.2 英寸，300 dpi）
#   A：中国 2013–2023 成人五病因（25+）PAF 分解——下为家庭部分、上为环境部分，线为总 PM2·5 PAF
#   B：印度的同一分解（仅提取年份；柱）
#   C：八国"观测/应有 ΔlnRR"（2013→2023，六病因、2 岁及以上，死亡数加权；对数轴；横柱），
#      柱端标比值与"反号病因数/可判病因数"（只数应有变化 |ΔlnRR| ≥ 0·01 的病因，与稿件 §2.3 口径一致）
#   D：按官方 2013 暴露由归因反推的 2023 暴露（开口）对官方 2023 值（实心）——2026-12-07 自原主稿表 1B 改画
#   E：中印归因死亡三段堆叠（成人五病因，百万）：家庭｜按 2013 份额计的环境部分｜份额上升带来的重新归因（中国 2023 年 409 千）
#      ——2026-12-07 自原主稿表 1A 改画；中国 2011–2023 逐年、印度仅提取年份（两 facet 同一 y 轴）
#   输入：output/multi_audit/hap_share_aggregate.csv、hap_share_endpoints.csv（R/78），multi_country_summary.csv 与
#         multi_country_within.csv（R/71）
#   输出：output/figures/fig8_share_decomposition.png
# 用法: Rscript R/79_share_figure.R

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
fig <- "output/figures"; dir.create(fig, recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）
thm <- theme_bw(base_size = 11) + theme(legend.position = "bottom",
           panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95", linewidth = 0))
pan <- function(p, tg) p + labs(tag = tg)
tagthm <- theme(plot.tag = element_text(face = "bold", size = 16), plot.tag.position = "topleft",
                plot.margin = margin(t = 22, r = 8, b = 4, l = 8))   # 2026-12-05：面板字母加粗、左上角，上边距留白（同 R/59）
MID <- "\u00b7"

# ================= A：中国 PAF 分解 =================
A <- fread("output/multi_audit/hap_share_aggregate.csv")[location == "China" & year >= 2013]
stopifnot(nrow(A) == 11L, max(abs(A$paf_oap + A$paf_hap - A$paf_pm)) < 1e-12)
al <- melt(A[, .(year, Ambient = paf_oap, Household = paf_hap, paf_pm)],
           id.vars = c("year", "paf_pm"), variable.name = "part", value.name = "paf")
al[, part := factor(part, levels = c("Ambient", "Household"))]   # ggplot2 堆叠：第一个水平在上 → Ambient 在上
pA <- ggplot(al, aes(year, paf)) +
  geom_area(aes(fill = part), colour = NA, alpha = .85) +
  geom_line(aes(y = paf_pm, colour = "Total PM2.5 PAF"), linewidth = .9) +
  geom_vline(xintercept = 2013, linetype = 3, colour = "grey50", linewidth = .4) +
  annotate("text", 2013.4, 0.165, size = 3.1, colour = "white", hjust = 0, label = "share 0.66") +   # 原在 0.125，压在环境/家庭分界线上
  annotate("text", 2022.8, 0.125, size = 3.1, colour = "white", hjust = 1, label = "0.90") +
  scale_fill_manual(values = c(Ambient = "firebrick", Household = "grey62"), name = NULL) +
  scale_colour_manual(values = c("Total PM2.5 PAF" = "grey10"), name = NULL) +
  scale_x_continuous(breaks = seq(2013, 2023, 2)) +
  scale_y_continuous(breaks = seq(0, 0.4, 0.1), limits = c(0, 0.45), expand = c(0, 0)) +
  # 两个图例显式定序（2026-12-07）：不写 order 时填充图例与折线图例的先后不由代码决定——脚本里增删一行无关代码就会翻转；
  #   写明 order 后五种扰动下文件逐字节一致（见 release/VERIFICATION.md）
  guides(fill = guide_legend(order = 1), colour = guide_legend(override.aes = list(linewidth = .8), order = 2)) +
  labs(x = NULL, y = "PAF, five adult causes\n(ages 25+)") + thm

# ================= B：印度 PAF 分解（仅提取年份） =================
I <- fread("output/multi_audit/hap_share_aggregate.csv")[location == "India"]
stopifnot(nrow(I) == 5L, identical(I$year, c(2011L, 2013L, 2017L, 2020L, 2023L)),
          max(abs(I$paf_oap + I$paf_hap - I$paf_pm)) < 1e-12,
          abs(I[year == 2013]$share_oap - 0.332) < 5e-4, abs(I[year == 2023]$share_oap - 0.528) < 5e-4,   # 对拍原表 1A：0·332 → 0·528
          abs(I[year == 2013]$x - 52.3) < .05, abs(I[year == 2023]$x - 54.1) < .05)                     # 暴露持平 52·3 → 54·1
il <- melt(I[, .(year, Ambient = paf_oap, Household = paf_hap, paf_pm)],
           id.vars = c("year", "paf_pm"), variable.name = "part", value.name = "paf")
il[, part := factor(part, levels = c("Ambient", "Household"))]
pB <- ggplot(il, aes(factor(year), paf)) +
  geom_col(aes(fill = part), width = .68, colour = "grey25", linewidth = .15) +
  geom_line(aes(y = paf_pm, group = 1, colour = "Total PM2.5 PAF"), linewidth = .8) +
  geom_point(aes(y = paf_pm, colour = "Total PM2.5 PAF"), size = 1.8, show.legend = FALSE) +
  annotate("text", 1, 0.37, size = 3.1, colour = "white", label = "0.33") +
  annotate("text", 5, 0.31, size = 3.1, colour = "white", label = "0.53") +
  scale_fill_manual(values = c(Ambient = "firebrick", Household = "grey62"), name = NULL) +
  scale_colour_manual(values = c("Total PM2.5 PAF" = "grey10"), name = NULL) +
  scale_y_continuous(breaks = seq(0, 0.4, 0.1), limits = c(0, 0.45), expand = c(0, 0)) +
  labs(x = NULL, y = NULL) + thm

# ================= C：八国观测/应有（横柱，对数轴） =================
S <- fread("output/multi_audit/multi_country_summary.csv")
REF <- "Reference countries"; AUD <- "China, India (household share moving)"
S[, grp := ifelse(tag %in% c("cn", "in"), AUD, REF)]
# 反号计数：只数应有变化 |exp_d| ≥ 0·01 的病因（T2DM 等饱和曲线的应有变化≈0，符号无意义）
WI <- fread("output/multi_audit/multi_country_within.csv")[abs(exp_d) >= 0.01, .(k = sum(wrong_sign), m = .N), by = tag]
S[WI, on = "tag", `:=`(k = i.k, m = i.m)]
stopifnot(S[tag == "cn", k == 4 & m == 5], S[tag == "in", k == 0 & m == 1], S[grp == REF, all(k == 0 & m == 6)])
setorder(S, -grp, response_ratio)                    # Reference 在前（按比值升序），中印在后
S[, name := factor(name, levels = name)]             # 水平顺序：新加坡 … 捷克、中国、印度（自下而上）
S[, lab := sprintf("%s (%d of %d)", c(sg = "0.46", be = "1.01", lu = "1.03", fr = "1.04", sk = "1.39", cz = "1.40", cn = "0.03", `in` = "9.2")[tag], k, m)]
stopifnot(nrow(S) == 8L, sum(S$grp == REF) == 6L,
          all(abs(S$response_ratio - c(sg = 0.456, be = 1.014, lu = 1.033, fr = 1.044, sk = 1.395, cz = 1.397, cn = 0.0312, `in` = 9.248)[S$tag]) < 0.01))
pC <- ggplot(S, aes(y = name, x = response_ratio, fill = grp)) +
  annotate("rect", ymin = 0.4, ymax = 1.5, xmin = 0.02, xmax = 150, fill = "grey85", alpha = .35) +
  annotate("segment", x = 0.02, xend = 12.5, y = 1, yend = 1, linetype = 3, colour = "grey20", linewidth = .45) +   # 参考线只画到标注列之前
  geom_col(width = .66, colour = "grey20", linewidth = .25) +
  geom_text(aes(x = 14, label = lab), hjust = 0, size = 2.9, colour = "grey15") +
  scale_fill_manual(values = setNames(c("firebrick", "steelblue"), c(AUD, REF)), name = NULL) +
  scale_x_log10(breaks = c(0.03, 0.1, 0.3, 1, 3, 10), limits = c(0.02, 150), labels = c("0.03", "0.1", "0.3", "1", "3", "10")) +
  scale_y_discrete(limits = rev(levels(S$name))) +
  labs(x = "Observed / required\nchange in ln RR (log scale)", y = NULL) + thm

# ================= D：反推的 2023 暴露 对 官方 2023 值（原表 1B） =================
#   inv_y1_given_off_y0：2013 年固定为官方值、由归因反推的 2023 年暴露；x1 官方 2023 年暴露
IMPL <- c(sg = 20.0, be = 8.0, lu = 7.5, fr = 8.0, sk = 11.5, cz = 10.5, cn = 48.0, `in` = 65.5)      # 原表 1B"Implied 2023 exposure"列
OFF23 <- c(sg = 15.1, be = 8.4, lu = 7.4, fr = 8.2, sk = 13.7, cz = 12.7, cn = 32.0, `in` = 54.1)    # 原表 1B"official"括注
OFF13 <- c(sg = 25.5, be = 15.7, lu = 14.3, fr = 14.3, sk = 20.2, cz = 19.2, cn = 51.7, `in` = 52.3)
S[, `:=`(impl = inv_y1_given_off_y0, off23 = x1, off13 = x0, hl = tag %in% c("cn", "in", "sg"))]
stopifnot(all(abs(S$impl - IMPL[S$tag]) < .05), all(abs(S$off23 - OFF23[S$tag]) < .05), all(abs(S$off13 - OFF13[S$tag]) < .05))
gap5 <- S[tag %in% c("be", "lu", "fr", "sk", "cz"), abs(impl - off23)]
stopifnot(abs(min(gap5) - 0.1) < .06, abs(max(gap5) - 2.2) < .06)          # 对拍正文 §3.1：0·1–2·2
pD <- ggplot(S, aes(y = name)) +
  geom_segment(aes(x = off23, xend = impl, yend = name, colour = hl), linewidth = .7, show.legend = FALSE) +
  geom_point(aes(x = off23, shape = "Official 2023 exposure"), size = 2.4, colour = "grey20") +
  geom_point(aes(x = impl, shape = "Implied by the attribution"), size = 2.8, colour = "firebrick",
             stroke = .9, fill = "white") +
  geom_text(data = S[tag %in% c("cn", "in", "sg")], aes(x = impl, label = sprintf("%.1f", impl)), hjust = -.45, size = 2.9,
            colour = "firebrick4", show.legend = FALSE) +
  geom_text(data = S[tag %in% c("cn", "in", "sg")], aes(x = off23, label = sprintf("%.1f", off23)), hjust = 1.45, size = 2.9,
            colour = "grey20", show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey55")) +
  scale_shape_manual(values = c("Official 2023 exposure" = 16, "Implied by the attribution" = 21), name = NULL,
                     breaks = c("Official 2023 exposure", "Implied by the attribution")) +
  guides(shape = guide_legend(nrow = 2)) +
  scale_x_continuous(breaks = seq(0, 70, 10), limits = c(0, 76)) +
  scale_y_discrete(limits = rev(levels(S$name))) +
  labs(x = "PM2\u00b75 (\u00b5g/m\u00b3),\npopulation-weighted", y = NULL) + thm +   # 半幅宽度放不下一行的 expression 标题
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())

# ================= E：中印归因死亡三段堆叠 =================
Agg <- fread("output/multi_audit/hap_share_aggregate.csv")[, .(location, year, oap, hap)][, pm := oap + hap]   # 总 PM 归因死亡 = 环境 + 家庭
stopifnot(Agg[location == "China", .N == 13L], Agg[location == "India", .N == 5L],   # 中国 2011–2023 逐年；印度仅提取年份
          abs(Agg[location == "China" & year == 2023]$oap / 1e6 - 1.555) < .002,      # 对拍正文 §3.1：1·55 百万（+23%）
          abs(Agg[location == "China" & year == 2013]$oap / 1e6 - 1.264) < .002,
          abs(Agg[location == "India" & year == 2023]$oap / Agg[location == "India" & year == 2013]$oap - 1.843) < .003)  # +84%（原表 1A：465→857 千）
# 按 2013 份额计的环境归因死亡 = 当年总 PM 归因死亡 × 2013 年环境份额；与 R/78 端点表 oap1_if_share0 逐年对拍
EP <- fread("output/multi_audit/hap_share_endpoints.csv")[pair == "2013-2023"]
Agg[, s0 := (oap / pm)[year == 2013], by = location]
Agg[, `:=`(at0 = pm * s0, reall = oap - pm * s0)]
for (lc in c("China", "India")) stopifnot(abs(Agg[location == lc & year == 2023]$at0 - EP[location == lc]$oap1_if_share0) < 1,
                                           abs(Agg[location == lc & year == 2013]$reall) < 1e-6)
RL <- c(China = Agg[location == "China" & year == 2023]$reall, India = Agg[location == "India" & year == 2023]$reall)
stopifnot(abs(RL[["China"]] - 409221) < 1, abs(RL[["China"]] / Agg[location == "China" & year == 2023]$oap - 0.263) < 2e-3,   # 正文：409,000（26%）
          abs(EP[location == "China"]$oap1 / EP[location == "China"]$oap0 - 1.229) < 3e-3,                                        # +23%
          abs(EP[location == "China"]$pm1 / EP[location == "China"]$pm0 - 0.909) < 3e-3,                                          # 总计 −9%
          abs(EP[location == "India"]$pm1 / EP[location == "India"]$pm0 - 1.161) < 3e-3)                                          # 印度总计 +16%
Agg[, loc := factor(location, levels = c("China", "India"))]
al2 <- melt(Agg[, .(loc, year, `Household` = hap / 1e6, `Ambient at the 2013 share` = at0 / 1e6,
                    `Added by the rise in the ambient share` = reall / 1e6)],
            id.vars = c("loc", "year"), variable.name = "part", value.name = "d")
al2[, part := factor(part, levels = c("Added by the rise in the ambient share", "Ambient at the 2013 share", "Household"))]  # Ambient 在上（同 A）
pct <- function(lc) round(100 * RL[[lc]] / Agg[location == lc & year == 2023]$oap)
ann2 <- data.table(loc = factor(c("China", "India")), x = c(13.5, 5.45), y = 2.38,
                   lab = c("ambient +23%, total \u22129%\nreallocation: 409 thousand (26%)",
                           sprintf("ambient +84%%, total +16%%\nreallocation: %d thousand (%d%%)", round(RL[["India"]] / 1e3), pct("India"))))
stopifnot(pct("China") == 26L, round(RL[["India"]] / 1e3) == 317L)
pE <- ggplot(al2, aes(factor(year), d, fill = part)) +
  geom_col(width = .72, colour = "grey25", linewidth = .12) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = .3) +
  geom_text(data = ann2, aes(x = x, y = y, label = lab), hjust = 1, vjust = 1, size = 2.9, lineheight = .9, colour = "grey20",
            inherit.aes = FALSE) +
  facet_wrap(~ loc, scales = "free_x") +
  scale_fill_manual(values = c(`Added by the rise in the ambient share` = "darkorange2", `Ambient at the 2013 share` = "firebrick",
                               Household = "grey62"), name = NULL,
                    breaks = c("Added by the rise in the ambient share", "Ambient at the 2013 share", "Household")) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = NULL, y = "Attributable deaths from the five adult causes (millions)", fill = NULL) +
  coord_cartesian(ylim = c(0, 2.42)) + thm +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(fig, "fig8_share_decomposition.png"),
       (((pan(pA, "A") | pan(pB + theme(legend.position = "none"), "B")) /
          (pan(pC, "C") | pan(pD, "D")) / pan(pE, "E")) + plot_layout(heights = c(1, 1.12, 1.02))) & tagthm,
       width = 7, height = 10.2, dpi = 300)
cat("written fig8_share_decomposition.png\n")
print(A[, .(year, x = round(x, 1), paf_oap = round(paf_oap, 3), paf_hap = round(paf_hap, 3), paf_pm = round(paf_pm, 3), share = round(share_oap, 3))])
print(S[, .(name, ratio = round(response_ratio, 2), k, m, lab, implied = round(inv_y1_given_off_y0, 1), official = round(x1, 1))])
print(Agg[year >= 2013, .(location, year, oap = round(oap), at0 = round(at0), reall = round(reall))])
