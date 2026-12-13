# 82_synth_figure.R —— Figure S7（京津冀合成控制图；主稿 v0.26 时为补充图 S6，v0.24 时为 S2）：Lancet 投稿版式
#   2026-12-05 自 R/58_jjj_synth.R 的出图段拆出：图内不再写标题与副标题（期刊要求图内无标题，说明进图注），
#   面板字母加粗置左上角（同 R/59）。只读 R/58 写出的三张表，不重新估计；R/58 末尾改为调用本脚本，重跑结果一致。
# 输入：output/synth_control/sc_series.csv、placebo.csv、sc_results.csv（R/58）
# 输出：output/synth_control/fig9_synth_control.png（7×6.6 英寸，300 dpi）
# 用法（项目根目录）: Rscript R/82_synth_figure.R

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
od <- "output/synth_control"
d1 <- fread(file.path(od, "sc_series.csv"))                 # year, actual, synthetic, synthetic_nbexcl
pl <- fread(file.path(od, "placebo.csv"))                   # donor, pre, post_mean
rs <- fread(file.path(od, "sc_results.csv"))                # metric, value
getv <- function(m) rs[metric == m, value]
stopifnot(nrow(d1) == 26L, nrow(pl) == 20L, !is.na(getv("post_mean_gap")), !is.na(getv("p_raw")))
post_mean <- getv("post_mean_gap")
cat(sprintf("read: post-2013 mean gap %.2f µg/m³, one-sided p %.2f\n", post_mean, getv("p_raw")))
thm <- function(base = 11) theme_bw(base_size = base) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
tagthm <- theme(plot.tag = element_text(face = "bold", size = 16), plot.tag.position = "topleft",
                plot.margin = margin(t = 22, r = 8, b = 4, l = 8))

pA <- ggplot(d1, aes(year)) +
  geom_ribbon(aes(ymin = pmin(actual, synthetic), ymax = pmax(actual, synthetic)), fill = "grey85", alpha = .6) +
  geom_line(aes(y = actual, colour = "JJJ observed"), linewidth = 1) +
  geom_line(aes(y = synthetic, colour = "Synthetic JJJ (20 PM10-only provinces)"), linewidth = 1, linetype = 2) +
  geom_vline(xintercept = 2013, linetype = 3, colour = "grey40") +
  scale_colour_manual(values = c("JJJ observed" = "firebrick", "Synthetic JJJ (20 PM10-only provinces)" = "steelblue"), name = NULL) +
  labs(x = NULL, y = expression(PM[2.5]~"("*mu*g/m^3*"), population-weighted"), tag = "A") + thm()
pB <- ggplot(pl, aes(x = post_mean, y = reorder(donor, -post_mean))) +
  geom_point(size = 2.2, colour = "grey45") +
  geom_vline(xintercept = 0, colour = "grey60", linewidth = .3) +
  geom_point(data = data.table(post_mean = post_mean, donor = "JJJ (treated)"),
             aes(x = post_mean), colour = "firebrick", size = 3.4, shape = 18) +
  labs(x = "Mean post-2013 gap (µg/m³)", y = NULL, tag = "B") + thm()
ggsave(file.path(od, "fig9_synth_control.png"), (pA / pB) & tagthm, width = 7, height = 6.6, dpi = 300)
cat("fig9_synth_control.png written\n")
