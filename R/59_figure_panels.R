# [release] 与作者工作副本的差别：删去了已不用于本稿的 fig8 审计配图一节（三线图 + 指数化面板；属另一篇稿件的分析）。
# [release] 本稿图件（正文与补充材料图号，主稿 v0.33）：fig4 = 图 1，fig10 = 图 2，fig7 = 图 3，fig2 = 图 4，fig3 = 图 5，fig5 = 补充图 S5；R/79 画的 fig8 = 补充图 S2。
# 59_figure_panels.R —— 结果图（Lancet 风格多格复合面板），覆盖 output/figures/ 原文件名
#   2026-12-08（主稿 v0.27）各图对应图号（v0.24 的旧对应：fig4=图 2、fig10=图 3、fig2=图 4、fig7=图 5、fig3=图 6、fig5=S4）：
#     fig4  → Figure 1：A 情景 + B 累计 + C 按病因 + D 寿命年 + E 每 10 万人的粗率与年龄标化率 + F 实测归因死亡变化的分解（瀑布）
#     fig10 → Figure 2：A 引擎×暴露矩阵 + B 2019/2023 估计随 2013 锚点水平的变化 + C 2023 端点的逐项扰动
#             + D 累计区间（死亡误差假设、省级代入；红色 = 正文累计值所用的格内持续假设）
#     fig2  → Figure 4：A 暴露轨迹 + B 地面记录对 GBD（站点网、官方城市均值）+ C 省级降幅地图（标准地图底图，标注降幅最大四省，附南海诸岛小图）
#     fig7  → Figure 3：A 20 国斜率图 + B 人口五千万以上 30 国的降幅分布 + C 204 国降幅前十（95% 区间）+ D 中印暴露轨迹 + E 印度走中国路径
#     fig3  → Figure 5：A 前看阶梯（带 95% UI）+ B 每 µg 边际收益
#     fig5  → Figure S5（RR 曲线，单幅）；Figure S7 由 R/82 画（output/synth_control/），
#             补充图 S1、S3、S4、S6、S8–S10 由 R/88_supp_figures.R 画（只读已归档的输出表）
#   原补充图 S2 的两格（fig6_china_india.png）并入 fig7 的 D、E，fig6 不再输出。新增各格的数字都来自已归档的引擎与敏感性输出，无新分析。
#   注意：本脚本输出覆盖 R/40/R/46 的同名单幅图；重跑 R/40 会还原单幅版（fig5 RR 曲线已改由本脚本出图，R/40 不再画它）
#   2026-12-05（主稿 v0.16，LRH-WP 投稿版式）：面板字母改为加粗、置于各面板左上角；图内不再写 "Figure n" 标题；
#     纵轴单位 10^4 → thousands；fig2 指定面板高度比（地图撑满版心宽度）；fig7 数值标在线段两端外侧（原画法相邻两国数字相互压盖）。
#   2026-12-07（v0.23 加格）：fig4 加 C 按病因逐年、D 寿命年（引擎输出 by_cause_full_years / yll_matrix）；fig2 的地图改用
#     标准地图 datav_100000_full.json（含台湾省与九段线要素 '100000_JD'，未作修改），标注降幅最大四省并加南海诸岛附图；
#     fig7 加 C 204 国年均降幅前十（95% 区间按两国年区间独立合成，同 B 面的算法）。
#   2026-12-13（主稿 v0.33）：图 2C、图 3C、图 3E、图 4B 的字母改画到自己绘图区左上角的外侧（letter()，见 tagthm 之后的说明）；
#     图 5A 的数值标签改到主方法各点的正上方。只动显示层，数据与断言不变
#   版式约束：docx 按宽 6·2 英寸嵌入、高度不超过一页（8·8 英寸，见 doc_build/generate_ms.js），多格图用横排（|）压低高宽比。

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(sf); library(patchwork) })
fig <- "output/figures"; dir.create(fig, recursive = TRUE, showWarnings = FALSE)   # 输出目录（全新目录下也能直接运行）
thm <- theme_bw(base_size = 11) + theme(legend.position = "bottom",
           panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95", linewidth = 0))
pan <- function(p, tg) p +labs(tag = tg)
tagthm <- theme(plot.tag = element_text(face = "bold", size = 16), plot.tag.position = "topleft",
                plot.margin = margin(t = 22, r = 8, b = 4, l = 8))   # 留出上边距放面板字母：纵轴标题比面板高时也不相撞（c(0, 1) 坐标位置会压住纵轴标题顶端）
# 2026-12-13（主稿 v0.33）：plot.tag 的字母落在“整个面板”的左上角；面板左侧的行标或纵轴标题一宽，字母就离自己的图很远，
#   紧挨左邻面板时（图 2C、图 3C、图 3E、图 4B）离左邻的图框只有 3 个像素（300 dpi），读起来像标在左邻面板上。
#   letter() 把字母画在自己绘图区左上角的外侧，随绘图区走；vjust = -0·17 使字母底边离图框顶边 6 个像素，与 plot.tag 的字母相同用它的面板要写 coord_cartesian(clip = "off")。字号、粗细与 plot.tag 相同（300 dpi 下实测定标，不要按字号推算；y 是无穷大时 nudge_y 不起作用）
letter <- function(tg, vj = -0.17) geom_text(data = data.table(x = -Inf, y = Inf), aes(x = x, y = y), label = tg, hjust = 0, vjust = vj,
                                                         size = 16 / .pt, fontface = "bold", inherit.aes = FALSE)

# ================= fig2：A 轨迹 + B 地面记录 + C 省级地图 =================
gbd <- fread("data_processed/gbd2023/expo_national_gbd.csv")[year >= 1998]
sat <- fread("data_processed/gbd2023/expo_national_satpw.csv")[year >= 1998, .(year, pm)]
pA <- ggplot(gbd, aes(year, pm)) +
  geom_ribbon(aes(ymin = pm_lo, ymax = pm_hi, fill = "GBD 2023 (95% UI)"), alpha = .18) +
  geom_line(aes(colour = "GBD 2023 (95% UI)"), linewidth = .9) +
  geom_line(data = sat, aes(colour = "Satellite V6.GL.03"), linewidth = .9) +   # 2026-12-07：标签去掉 "(national population-weighted)"（半幅宽度放不下；纵轴标题已写明）
  geom_vline(xintercept = 2013, linetype = 2, colour = "grey40") +
  annotate("text", 2012.4, 75, hjust = 1, size = 3.1, colour = "grey25", label = "Action Plan (2013)") +
  scale_fill_manual(values = "steelblue") + scale_colour_manual(values = c("GBD 2023 (95% UI)" = "steelblue", "Satellite V6.GL.03" = "firebrick")) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE), fill = "none") +
  labs(x = NULL, y = expression(PM[2.5]~"("*mu*g/m^3*")"), colour = NULL, fill = NULL) +   # 半幅高度放不下两行的纵轴标题；人口加权写在图注里
  coord_cartesian(ylim = c(20, 80)) + thm
# B：地面记录（R/66 输出 station_tri.csv）：同质化站点网的人口加权均值、GBD、卫星（2015–2019），生态环境部官方城市均值（2016–2019）
st <- fread("output/supp_analyses/station_tri.csv")
stopifnot(nrow(st) == 5L, identical(as.integer(st$year), 2015:2019), identical(as.numeric(st[!is.na(mee_city)]$mee_city), c(47, 43, 39, 36)),
          abs(st[year == 2015]$station_minus_gbd - 4.46) < .01, abs(st[year == 2019]$station_minus_gbd - 2.37) < .01,      # 正文 §3.3、附录 17：高 2·4–4·5，差距收窄
          abs(st[year == 2015]$station_pw - 53.9) < .05, abs(st[year == 2019]$station_pw - 39.6) < .05,
          all(abs(st$station_minus_gbd - (st$station_pw - st$gbd)) < 1e-9))
stl <- melt(st[, .(year, `Station network` = station_pw, `GBD 2023` = gbd, `Satellite V6.GL.03` = sat)],
            id.vars = "year", variable.name = "s", value.name = "pm")
pB <- ggplot(stl, aes(year, pm, colour = s)) +
  geom_line(linewidth = .8) + geom_point(size = 1.8) +
  geom_point(data = st[!is.na(mee_city)], aes(year, mee_city, shape = "Official 338/339-city mean"), size = 3, colour = "grey10", inherit.aes = FALSE) +
  geom_text(data = st, aes(year, station_pw, label = sprintf("+%.1f", station_minus_gbd)), vjust = -1, size = 2.8, colour = "grey20", inherit.aes = FALSE) +
  scale_colour_manual(values = c(`Station network` = "darkorange3", `GBD 2023` = "steelblue", `Satellite V6.GL.03` = "firebrick"), name = NULL,
                      breaks = c("Station network", "GBD 2023", "Satellite V6.GL.03")) +
  scale_shape_manual(values = c("Official 338/339-city mean" = 4), name = NULL) +
  scale_x_continuous(breaks = 2015:2019) +
  # 两个图例显式定序（2026-12-07）：不写 order 时二者的先后不由代码决定——隔离重跑得到的顺序与工作副本相反，脚本里增删一行无关代码也会翻转；
  #   写明 order 后五种扰动下文件逐字节一致（见 release/VERIFICATION.md）
  guides(colour = guide_legend(nrow = 2, byrow = TRUE, order = 1), shape = guide_legend(order = 2)) +
  labs(x = NULL, y = expression(PM[2.5]~"("*mu*g/m^3*")"), colour = NULL, shape = NULL) +
  coord_cartesian(ylim = c(33, 60), clip = "off") + thm + theme(legend.box = "vertical", legend.box.just = "left")   # clip：字母（letter）画在绘图区外
xw <- fread("data_meta/province_crosswalk.csv", encoding = "UTF-8")[region_group != "不纳入"]
pv <- fread("data_processed/province_year_v1.csv", encoding = "UTF-8")
pv <- pv[year %in% c(2013, 2023), .(decline = pm_pw_official[year == 2013] - pm_pw_official[year == 2023]), by = adcode]
# 2026-12-07：底图改用国家地理信息公共服务平台标准地图（datav_100000_full.json，未作修改）——
#   35 个要素 = 31 省 + 台湾省 + 港澳 + 九段线（adcode '100000_JD'），省界由 adcode 关联（原 Natural Earth 按英文名关联）
mp <- st_read("data_raw/boundaries/datav_100000_full.json", quiet = TRUE)
mp$adcode <- as.character(mp$adcode)
stopifnot(nrow(mp) == 35L, "100000_JD" %in% mp$adcode, all(c("710000", "810000", "820000") %in% mp$adcode))
shp <- mp[mp$adcode %in% as.character(xw$adcode), c("adcode", "geometry")]
shp$decline <- pv$decline[match(shp$adcode, as.character(pv$adcode))]
# 2026-12-11（审稿意见）：色阶改用带符号的变化量（2023 − 2013，下降为负），与四省标注的负值一致——
#   原先填色的是下降幅度（0–30，正值），标注却是 "Beijing −33"；四个省（内蒙古、新疆、黑龙江、宁夏）暴露上升，原色阶左端实为负的“下降”
shp$change <- -shp$decline
stopifnot(all(is.finite(shp$change)), sum(shp$change > 0) == 4L)                    # 上升的省：四个（内蒙古、新疆、黑龙江、宁夏）
nod <- mp[mp$adcode %in% c("710000", "810000", "820000"), c("adcode", "geometry")]     # 台湾、港、澳：无数据，灰底
jd <- mp[mp$adcode == "100000_JD", "geometry"]                                          # 九段线
stopifnot(nrow(shp) == 31L, all(is.finite(shp$decline)))
# 标注降幅最大四省（英文名取自 crosswalk 的 name_ne；降幅取整，与图注一致）
#   2026-12-07：改为白字并从省域中心错开（北京、河北的中心只差 0·9 个纬度，两枚标注相互压盖；深蓝底上灰字也看不清），细白线指回各省中心
lab4 <- shp[order(-shp$decline)[1:4], ]
lab4$lab <- paste0(xw$name_ne[match(lab4$adcode, as.character(xw$adcode))], " ", sprintf("\u2212%.0f", lab4$decline))
lab4 <- st_point_on_surface(lab4)
xy4 <- st_coordinates(lab4)
OFF <- list(`110000` = c(-2.2, .65), `130000` = c(-.7, -1.75), `410000` = c(-.9, .55), `370000` = c(-.25, -.45))   # 经度、纬度偏移
lab4$lab[lab4$adcode == "370000"] <- "Shandong\n\u221225"   # 山东：标注写两行放在省域中部（单行会伸到渤海上，白字落在白底上）；lab4 是 sf 对象，用下标赋值
stopifnot(setequal(lab4$adcode, names(OFF)), setequal(lab4$lab, c("Beijing \u221233", "Henan \u221233", "Hebei \u221231", "Shandong\n\u221225")))   # 与图注"降幅最大四省"对拍
lab4$lx <- xy4[, 1] + sapply(lab4$adcode, function(a) OFF[[a]][1])
lab4$ly <- xy4[, 2] + sapply(lab4$adcode, function(a) OFF[[a]][2])
lab4$lon <- xy4[, 1]; lab4$lat <- xy4[, 2]
pC <- ggplot(shp) +
  geom_sf(data = nod, fill = "grey92", colour = "grey45", linewidth = .12) +
  geom_sf(aes(fill = change), colour = "grey30", linewidth = .12) +
  geom_sf(data = jd, colour = "grey35", linewidth = .3, fill = NA) +
  geom_curve(data = lab4, aes(x = lx, y = ly, xend = lon, yend = lat), colour = "white", linewidth = .28, curvature = .15) +
  geom_text(data = lab4, aes(x = lx, y = ly, label = lab), size = 2.7, colour = "white", fontface = "bold", lineheight = .9) +
  scale_fill_gradient2(low = "#08306b", mid = "white", high = "#a50f15", midpoint = 0, breaks = seq(-30, 0, 10)) +   # 深蓝 = 下降，红 = 上升；刻度带负号
  coord_sf(xlim = c(73, 135.8), ylim = c(15.9, 53.9), expand = FALSE, datum = NA) +      # 主图裁到大陆+海南；九段线北段留在主图内
  labs(fill = expression("Change 2013\u20132023 ("*mu*g/m^3*")")) + thm +
  theme(axis.title = element_blank(), axis.text = element_blank(), axis.ticks = element_blank(), panel.grid = element_blank())
# 南海诸岛附图：同一底图裁剪（未修改），含九段线、海南、台湾岛南端；放在主图右下海域上（主图 122°E 以东为海）
pSC <- ggplot(shp) +
  geom_sf(data = nod, fill = "grey92", colour = "grey45", linewidth = .25) +
  geom_sf(aes(fill = change), colour = "grey30", linewidth = .25) +
  geom_sf(data = jd, colour = "grey35", linewidth = .45, fill = NA) +
  scale_fill_gradient2(low = "#08306b", mid = "white", high = "#a50f15", midpoint = 0, guide = "none") +
  coord_sf(xlim = c(103, 124.5), ylim = c(2.5, 24), expand = FALSE, datum = NA) +
  theme_void() + theme(plot.background = element_rect(colour = "grey45", linewidth = .4, fill = NA))
ggsave(file.path(fig, "fig2_exposure_trajectories.png"),
       ((free(pan(pA, "A") | (pB + letter("B"))) / (pan(pC, "C") + inset_element(pSC, left = 0.775, bottom = 0.025, right = 0.99, top = 0.325)))
        + plot_layout(heights = c(1, 1.62))) & tagthm,   # 须指定面板高度比：否则受地图固定纵横比牵制，整幅图窄而居中、两侧大片留白；
       width = 7, height = 9.2, dpi = 300)               # free() 只包第一行：两行便不互相对齐绘图区（对齐会把地图挤窄）；地图行不能包在 free() 里，否则整行不显示

# ================= fig4：A 情景 + B 累计 + C 按病因 + D 寿命年 + E 每十万人 + F 实测变化分解 =================
pt <- fread("output/burden_national_gbdexpo/table_point_by_cause.csv")
tr <- pt[scenario %in% c("hold_2013", "hold_mean_2011_2013", "hold_2012") & cause == "TOTAL",
         .(avoided = avoided / 1e3), by = .(scenario, year)]                      # 千人（2026-12-05：原按万除 1e4、轴标 10^4；换算与轴标必须同步改）
dr <- fread("output/engine_matrix/hold2013_annual_total_draws.csv")
mat <- as.matrix(dr[year %in% 2014:2023, -1]); cum <- apply(mat, 2, cumsum)
cl <- data.table(year = rep(2014:2023, each = ncol(cum)), v = as.vector(t(cum)))
cs0 <- cl[, .(md = median(v) / 1e3, lo = quantile(v, .025) / 1e3, hi = quantile(v, .975) / 1e3), by = year]
# 2026-12-08：B 面的带改用“死亡数误差在年龄×性别×病因格子内跨年持续”的 95% 区间（R/86 的 cum_path 行）——正文自 v0.27 起把这一口径
#   作为累计总量的主区间（2023 年 2,178–2,487 千）。引擎默认的逐年独立抽样区间更窄（2,233–2,408 千），在图 2D 与补充图 S9 里给出；
#   先用它对拍 R/86 的 independent 行，确认两条路径同源。注意：抽样的中位数与点估计不是一回事（2023 年 2,322·3 对 2,336·4 千），
#   线画点估计（与正文 2·34 million、图中标注一致；v0.26 及以前画的是抽样中位数，线端 2,322 而标注写 2,336）。
p86 <- function(a) fread("output/engine_matrix/death_error_persistence.csv")[metric == "cum_path" & analysis == a][order(year)]
stopifnot(identical(p86("persistent_cell")$year, 2014:2023),
          max(abs(cs0$lo - p86("independent")$lower / 1e3)) < .5, max(abs(cs0$hi - p86("independent")$upper / 1e3)) < .5,
          abs(cs0[year == 2023]$md - 2322.3) < .05)                                                    # 抽样中位数（仅作对照，不画）
cs <- p86("persistent_cell")[, .(year, md = value / 1e3, lo = lower / 1e3, hi = upper / 1e3)]
stopifnot(abs(cs[year == 2023]$lo - 2178.2) < .05, abs(cs[year == 2023]$hi - 2487.4) < .05, abs(cs[year == 2023]$md - 2336.4) < .05,
          abs(cs[year == 2019]$md - 772.4) < .05)                                                    # 与表 S13 的 persistent_cell 行对拍
# 2026-12-05：A 面补主情景年度 95% UI 带（图注一直写的是 line and 95% UI band；复合图版此前只画了线）
ann <- dr[, c(list(year = year), as.data.table(t(apply(as.matrix(.SD), 1, quantile, probs = c(.025, .975), names = FALSE)))),
           .SDcols = -"year"]
setnames(ann, c("year", "lo", "hi"))
stopifnot(abs(ann[year == 2023]$lo / 1e3 - 387.3) < .5, abs(ann[year == 2023]$hi / 1e3 - 455.7) < .5,   # 与正文 387,300–455,700 对拍
          abs(ann[year == 2019]$lo / 1e3 - 238.7) < .5, abs(ann[year == 2017]$lo / 1e3 - 141.1) < .5)
sc_lab <- c(hold_2013 = "Hold 2013 (main)", hold_mean_2011_2013 = "Hold 2011-2013 mean", hold_2012 = "Hold 2012")
pA <- ggplot(tr[year >= 1998], aes(year, avoided)) +
  geom_ribbon(data = ann, aes(x = year, ymin = lo / 1e3, ymax = hi / 1e3), inherit.aes = FALSE, fill = "steelblue", alpha = .15) +
  geom_line(aes(colour = scenario)) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = .3) + geom_vline(xintercept = 2013, linetype = 2, colour = "grey40") +
  scale_colour_manual(values = c(hold_2013 = "steelblue", hold_mean_2011_2013 = "darkgreen", hold_2012 = "grey55"),
                      labels = sc_lab, name = NULL) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = NULL, y = "Avoided deaths per year\n(thousands)", colour = NULL) + coord_cartesian(ylim = c(-120, 500)) + thm
pB <- ggplot(cs, aes(year)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "steelblue", alpha = .18) +
  geom_line(aes(y = md), colour = "steelblue", linewidth = .9) +
  geom_vline(xintercept = 2019, linetype = 3, colour = "grey40") +
  annotate("point", x = 2019, y = cs[year == 2019]$md, size = 2.2) +
  annotate("text", 2018.6, cs[year == 2019]$md + 430, hjust = 1, size = 3.1, colour = "grey20",
           label = "2019 endpoint:\n772 thousand") +   # 2026-12-08：上移并左移（原先标注的下一行贴在端点圆点上，读起来像标签的一部分）
  annotate("text", 2014.2, 2960, hjust = 0, vjust = 1, size = 3.1, colour = "grey20",
           label = "2023: 2,336 thousand\n(2.34 million)") +   # 2026-12-07：移到左上角并分两行（半幅宽度；放右端会压住累计曲线的末端）
  labs(x = NULL, y = "Cumulative avoided deaths\n(thousands)") + coord_cartesian(ylim = c(0, 3000)) + thm
# C：按病因逐年（2014–2023）。T2DM <0·1 千/年不入图（同表注）；数据 = 引擎输出 by_cause_full_years（表 S4 同源）
bc <- fread("output/engine_matrix/by_cause_full_years.csv")[year >= 2014 & !cause %in% c("Total", "T2DM")]
bc[, cause := factor(cause, levels = c("Stroke", "COPD", "IHD", "Lung cancer", "LRI"))]
stopifnot(bc[, uniqueN(year)] == 10L, uniqueN(bc$cause) == 5L,
          abs(bc[cause == "COPD" & year == 2023]$value / 1e3 - 137.7) < .1,               # 对拍表 S4：2023 年 COPD 137·7 千
          abs(bc[cause == "LRI" & year == 2023]$value / 1e3 - 9.3) < .1)
pC <- ggplot(bc, aes(year, value / 1e3, colour = cause)) +
  geom_hline(yintercept = 0, colour = "grey55", linewidth = .3) +
  geom_line(linewidth = .8) + geom_point(size = 1.5) +
  scale_colour_brewer(palette = "Dark2", name = NULL) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = NULL, y = "Avoided deaths per year,\nby cause (thousands)") +
  coord_cartesian(xlim = c(2013.6, 2023.4)) + thm
# D：每年避免的寿命年（引擎 A，95% UI）＋累计标注；单年区间与引擎输出对拍，累计区间改用格子内持续的口径（正文 40·7（38·1–43·1）百万）
yl <- fread("output/engine_matrix/yll_matrix.csv")[engine == "A" & metric == "annual" & year >= 2014]
cumrow <- fread("output/engine_matrix/yll_matrix.csv")[engine == "A" & metric == "cum_2014_2023"]
stopifnot(abs(cumrow$value / 1e6 - 40.72) < .05, abs(cumrow$lower / 1e6 - 38.91) < .05, abs(cumrow$upper / 1e6 - 41.92) < .05,
          abs(yl[year == 2023]$value / 1e6 - 7.28) < .01)
dpy <- fread("output/engine_matrix/death_error_persistence.csv")[analysis == "persistent_cell" & metric == "cum_2014_2023"]
stopifnot(abs(dpy$yll_value / 1e6 - 40.72) < .005, abs(dpy$yll_lower / 1e6 - 38.14) < .005, abs(dpy$yll_upper / 1e6 - 43.07) < .005)   # 表 S13
ytop <- max(yl$upper) / 1e6
pD <- ggplot(yl, aes(year, value / 1e6)) +
  geom_ribbon(aes(ymin = lower / 1e6, ymax = upper / 1e6), fill = "steelblue", alpha = .15) +
  geom_line(colour = "steelblue", linewidth = .9) +
  geom_vline(xintercept = 2019, linetype = 3, colour = "grey40") +
  annotate("text", 2014.25, ytop + .75, hjust = 0, size = 3.1, colour = "grey20",
           label = "cumulative 2014\u201323:\n40\u00b77 million life-years\n(38\u00b71\u201343\u00b71)") +   # 2026-12-07：三行（半幅宽度）；2026-12-08：累计区间改为格子内持续的口径（同 B 面）
  labs(x = NULL, y = "Avoided life-years\nper year (millions)") +
  coord_cartesian(xlim = c(2013.6, 2023.4), ylim = c(-.6, ytop + 2.05)) + thm
# E：每 10 万人的避免死亡（引擎 A）：粗率带 95% 区间、年龄标化率（2013 年人口标准；附录 1、6，表 S8）
cr <- fread("output/engine_matrix/crude_rates.csv")
asr <- fread("output/engine_matrix/asr_hold2013.csv")[year >= 2014]
stopifnot(nrow(cr) == 10L, nrow(asr) == 10L, identical(as.integer(cr$year), 2014:2023), identical(as.integer(asr$year), 2014:2023),
          abs(cr[year == 2023]$rate - 29.53) < .01, abs(cr[year == 2023]$rate_lo - 27.07) < .01, abs(cr[year == 2023]$rate_hi - 31.85) < .01,
          abs(asr[year == 2023]$asr - 21.12) < .01, abs(asr[year == 2017]$asr - 9.45) < .01, abs(asr[year == 2019]$asr - 14.94) < .01)
pE <- ggplot(cr, aes(year, rate)) +
  geom_ribbon(aes(ymin = rate_lo, ymax = rate_hi, fill = "Crude rate (95% interval)"), alpha = .18) +
  geom_line(aes(colour = "Crude rate (95% interval)"), linewidth = .9) +
  geom_line(data = asr, aes(year, asr, colour = "Age-standardised rate (2013 standard)"), linewidth = .9, linetype = "22") +
  geom_vline(xintercept = 2019, linetype = 3, colour = "grey40") +
  scale_fill_manual(values = "steelblue", name = NULL) +
  scale_colour_manual(values = c("Crude rate (95% interval)" = "steelblue", "Age-standardised rate (2013 standard)" = "darkgreen"),
                      breaks = c("Crude rate (95% interval)", "Age-standardised rate (2013 standard)"), name = NULL) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE), fill = "none") +
  labs(x = NULL, y = "Avoided deaths\nper 100,000", colour = NULL, fill = NULL) +   # 半幅高度放不下更长的纵轴标题
  coord_cartesian(xlim = c(2013.6, 2023.4)) + thm
# F：实测归因死亡（六病因）2013→2023 变化的三因子分解（R/28b；正文 §3.2：+579 人口、−274 死亡率、−9 PAF → +296 千）
dc <- fread("output/burden_national_gbdexpo/decomposition_observed_2013_2023.csv")[scope == "six causes"]
po <- fread("output/burden_national_gbdexpo/table_point_by_cause.csv")[scenario == "hold_2013" & cause == "TOTAL" & year %in% c(2013L, 2023L)][order(year)]
stopifnot(abs(dc$population - 579201.5) < 1, abs(dc$rate + 274338.0) < 1, abs(dc$paf + 9140.8) < 1, abs(dc$total - 295722.7) < 1,
          abs(dc$population + dc$rate + dc$paf - dc$total) < .5, nrow(po) == 2L,
          abs(po$attr_obs[1] - 1290853.3) < 1, abs(diff(po$attr_obs) - dc$total) < 1)       # 端点之差 = 分解的总变化
wv <- c(po$attr_obs[1], dc$population, dc$rate, dc$paf, po$attr_obs[2]) / 1e3            # 千人：起点、三个分量、终点
wf <- data.table(x = 1:5, v = wv)
wf[, `:=`(lo = c(0, wv[1], wv[1] + wv[2], wv[1] + wv[2] + wv[3], 0),
          hi = c(wv[1], wv[1] + wv[2], wv[1] + wv[2] + wv[3], wv[5], wv[5]),
          kind = c("total", "up", "down", "down", "total"))]
wf[, lab := c(formatC(round(wv[1]), format = "d", big.mark = ","), sprintf("%+.0f", wv[2]), sprintf("\u2212%.0f", abs(wv[3])),
              sprintf("\u2212%.0f", abs(wv[4])), formatC(round(wv[5]), format = "d", big.mark = ","))]
stopifnot(wf$lab[2:4] == c("+579", "\u2212274", "\u22129"))
pF <- ggplot(wf, aes(x)) +
  geom_rect(aes(xmin = x - .31, xmax = x + .31, ymin = pmin(lo, hi), ymax = pmax(lo, hi), fill = kind), colour = "grey25", linewidth = .15) +   # 瀑布：lo 是起点、hi 是终点（下降项 lo > hi）
  geom_segment(data = wf[x < 5], aes(x = x + .31, xend = x + .69, y = hi, yend = hi), linetype = 3, colour = "grey55", linewidth = .35) +   # 连接线：前一项的终点水平
  geom_text(data = wf[kind == "down"], aes(y = hi, label = lab), vjust = 1.5, size = 2.9, colour = "grey20") +
  geom_text(data = wf[kind != "down"], aes(y = hi, label = lab), vjust = -.4, size = 2.9, colour = "grey20") +
  scale_fill_manual(values = c(total = "grey62", up = "firebrick", down = "steelblue"), guide = "none") +
  scale_x_continuous(breaks = 1:5, labels = c("2013", "Population\ngrowth,\nageing", "Death\nrates", "PAFs", "2023")) +
  scale_y_continuous(breaks = seq(0, 2000, 500), limits = c(0, 2080), expand = c(0, 0)) +   # 上限须高于最高一项的终点（1870）：按 limits 截断会把越界的柱整根删掉
  labs(x = NULL, y = "Observed attributable deaths\n(six causes; thousands)", fill = NULL) + thm +   # 半幅高度放不下更长的标题；千人为单位写在图注
  theme(axis.text.x = element_text(size = 8))
ggsave(file.path(fig, "fig4_scenario_paths.png"),
       ((pan(pA, "A") | pan(pB, "B")) / (pan(pC, "C") | pan(pD, "D")) / (pan(pE, "E") | pan(pF, "F"))) & tagthm,
       width = 7, height = 10.2, dpi = 300)

# ================= fig10：敏感性（正文图 3；表 S11、S14、S15、S17） =================
EM <- fread("output/engine_matrix/engine_matrix.csv")
APr <- fread("output/engine_matrix/engine_Aprime.csv")
YRS <- c(2017L, 2019L, 2020L, 2023L)
LAB6 <- c(E = "GEMM curves, 25+ five causes", D = "Satellite, pure curve, 25+ five causes", C = "GBD, pure curve, 25+ five causes",
          B = "Satellite, anchored, ages 2+", Ap = "GBD, anchored, 25+ five causes", A = "GBD, anchored, ages 2+ (primary)")   # 自下而上；"GBD"/"Satellite" 指暴露来源（同表 S17 的行标）
mx <- rbind(EM[metric == "annual" & year %in% YRS, .(ec = engine, year = as.integer(year), v = value / 1e3, lo = lower / 1e3, hi = upper / 1e3)],
            APr[year %in% YRS, .(ec = "Ap", year = as.integer(year), v = value / 1e3, lo = lower / 1e3, hi = upper / 1e3)])
mx[, est := factor(ec, levels = names(LAB6), labels = LAB6)]
T2 <- rbind(A = c(150.0, 255.5, 315.8, 422.5), Ap = c(149.9, 255.4, 315.7, 422.3), B = c(107.0, 198.0, 267.4, 349.1),   # 对拍表 S17（原主稿表 2；千人）
            C = c(145.8, 250.1, 314.1, 435.6), D = c(103.9, 192.5, 264.8, 356.7), E = c(183.8, 303.3, 374.6, 513.9))
for (e in rownames(T2)) stopifnot(all(abs(mx[ec == e][order(year)]$v - T2[e, ]) < .05))
stopifnot(nrow(mx) == 24L,
          abs(mx[ec == "A" & year == 2023]$lo - 387.3) < .05, abs(mx[ec == "A" & year == 2023]$hi - 455.7) < .05,
          abs(mx[ec == "A" & year == 2019]$lo - 238.7) < .05, abs(mx[ec == "A" & year == 2019]$hi - 272.2) < .05,
          abs(mx[ec == "B" & year == 2023]$lo - 319.8) < .05, abs(mx[ec == "B" & year == 2023]$hi - 377.1) < .05,
          all(mx$lo < mx$v & mx$v < mx$hi))
mx[, ye := c(`2017` = .27, `2019` = .09, `2020` = -.09, `2023` = -.27)[as.character(year)]]   # 同一估计行内四个年份上下错开
mx[, `:=`(y = as.numeric(est) + ye, yr = factor(year, levels = YRS, labels = c("2017", "2019 (pre-pandemic)", "2020", "2023")))]
pA <- ggplot(mx, aes(v, y)) +
  geom_segment(aes(x = lo, xend = hi, yend = y, colour = yr), linewidth = .6) +
  geom_point(aes(colour = yr), size = 2.1) +
  geom_text(data = mx[year == 2023L], aes(x = hi + 8, label = sprintf("%.1f", v)), hjust = 0, size = 2.8, colour = "grey20") +
  scale_colour_manual(values = c("2017" = "#9ecae1", "2019 (pre-pandemic)" = "#4292c6", "2020" = "#2171b5", "2023" = "#08306b"),
                      breaks = c("2017", "2019 (pre-pandemic)", "2020", "2023"), name = "Year (bars are 95% UIs)") +
  scale_y_continuous(breaks = 6:1, labels = rev(LAB6), limits = c(0.5, 6.5)) +   # 第 6 行（最上）是主估计 A：标签顺序与因子水平相反
  scale_x_continuous(breaks = seq(0, 600, 100), limits = c(0, 625)) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = "Avoided deaths per year (thousands)", y = NULL) + thm +
  theme(axis.text.y = element_text(size = 10), legend.title = element_text(size = 10))
# B：2019、2023 估计随 2013 锚点水平的变化（表 S11 的 anchor_up 行）；卫星序列的锚点 49·4 取卫星产品
sv <- fread("output/supp_analyses/sens_v017.csv")
gb13 <- gbd[year == 2013L]$pm; sat13 <- sat[year == 2013L]$pm
stopifnot(abs(gb13 - 51.7) < .05, abs(sat13 - 49.4) < .05)
an <- sv[analysis == "anchor_up" & metric == "annual" & year %in% c(2019L, 2023L),
         .(anchor = as.numeric(sub("C0=", "", detail)), year = as.integer(year), v = value / 1e3, lo = lower / 1e3, hi = upper / 1e3)]
an <- rbind(an, EM[engine == "A" & scope == "all_6" & metric == "annual" & year %in% c(2019L, 2023L),
                   .(anchor = gb13, year = as.integer(year), v = value / 1e3, lo = lower / 1e3, hi = upper / 1e3)])
setorder(an, anchor, year)
av <- function(a, y, col = "v") an[abs(anchor - a) < .06 & year == y][[col]]     # 容差 0·06：主分析的锚点是未取整的 51·75；53·6 与 53·7 相距 0·1
stopifnot(abs(av(51.7, 2023) - 422.5) < .05, abs(av(51.7, 2023, "lo") - 387.3) < .05, abs(av(51.7, 2023, "hi") - 455.7) < .05,
          abs(av(53.6, 2023) - 453.1) < .05, abs(av(53.6, 2023, "lo") - 415.5) < .05, abs(av(53.6, 2023, "hi") - 488.8) < .05,
          abs(av(55.5, 2023) - 483.9) < .05, abs(av(55.5, 2023, "lo") - 444.1) < .05, abs(av(55.5, 2023, "hi") - 522.2) < .05,
          round(av(54.7, 2023)) == 473, round(av(56.0, 2023)) == 493,                                  # 正文 §3.3：54–56 → 473,000–493,000
          abs(av(51.7, 2019) - 255.5) < .05, abs(av(53.6, 2019) - 283.6) < .05, abs(av(55.5, 2019) - 311.7) < .05,
          length(unique(an$anchor)) == 7L, min(an$anchor) > gb13 - .01)
satb <- EM[engine == "B" & scope == "all_6" & metric == "annual" & year %in% c(2019L, 2023L),
           .(anchor = sat13, year = as.integer(year), v = value / 1e3, lo = lower / 1e3, hi = upper / 1e3)]
stopifnot(abs(satb[year == 2023]$v - 349.1) < .05, abs(satb[year == 2023]$lo - 319.8) < .05, abs(satb[year == 2023]$hi - 377.1) < .05)
an[, yr := factor(year, levels = c(2019L, 2023L), labels = c("2019 (pre-pandemic)", "2023"))]
satb[, yr := factor(year, levels = c(2019L, 2023L), labels = c("2019 (pre-pandemic)", "2023"))]
YC2 <- c("2019 (pre-pandemic)" = "grey45", "2023" = "firebrick")
pB <- ggplot(an, aes(anchor, v)) +
  geom_ribbon(data = an[year == 2023L], aes(ymin = lo, ymax = hi), fill = "firebrick", alpha = .15) +
  geom_line(aes(colour = yr), linewidth = .9) + geom_point(aes(colour = yr), size = 2.2) +
  geom_errorbar(data = satb, aes(x = anchor, ymin = lo, ymax = hi, colour = yr), width = .3, linewidth = .5) +
  geom_point(data = satb, aes(colour = yr), shape = 21, size = 2.4, stroke = 1, fill = "white") +
  geom_point(data = an[year == 2023L & (abs(anchor - 53.6) < .01 | abs(anchor - 55.5) < .01)], aes(anchor, v), shape = 1, size = 4.8,
             colour = "grey10", stroke = .7, inherit.aes = FALSE) +
  geom_text(data = an[year == 2023L & abs(anchor - 53.6) < .01], aes(anchor, v), label = "53\u00b76", vjust = -3.4, size = 3, colour = "grey10", inherit.aes = FALSE) +
  geom_text(data = an[year == 2023L & abs(anchor - 55.5) < .01], aes(anchor, v), label = "55\u00b75", vjust = -3.4, size = 3, colour = "grey10", inherit.aes = FALSE) +
  annotate("text", gb13 - .5, 372, hjust = 0, size = 3, colour = "grey10", label = "51\u00b77 (primary)") +
  annotate("text", sat13, 163, size = 3, colour = "grey10", label = "satellite\n(49\u00b74)") +
  scale_colour_manual(values = YC2, breaks = names(YC2), name = NULL) +
  scale_x_continuous(breaks = seq(49, 56, 1), limits = c(48.6, 56.9)) +
  coord_cartesian(ylim = c(150, 585)) +
  labs(x = "2013 exposure held constant\n(\u00b5g/m\u00b3)", y = "Avoided deaths per year\n(thousands)", colour = NULL) + thm
# C：2023 端点的逐项扰动（表 S11、附录 9）
s23 <- function(a, d) sv[analysis == a & detail == d & metric == "annual" & year == 2023L]
ag <- fread("output/supp_analyses/engine_age_anchored19.csv")[year == 2023L]
lg <- fread("output/supp_analyses/lag_sweep.csv")[order(lag)]
pb <- fread("output/engine_matrix/paf_bias_sensitivity.csv")
D19 <- "deaths of every year set to the 2019 cell values"
stopifnot(abs(s23("deaths_2019_base", D19)$value / 1e3 - 367.0) < .05, abs(s23("deaths_2019_base", D19)$lower / 1e3 - 343.0) < .05,
          abs(s23("deaths_2019_base", D19)$upper / 1e3 - 387.7) < .05,
          abs(s23("share_jump_removed", "s2023=0.824 (x0.920)")$value / 1e3 - 435.0) < .05, abs(s23("share_jump_removed", "s2023=0.839 (x0.937)")$value / 1e3 - 432.5) < .05,
          abs(ag$value / 1e3 - 389.4) < .05, abs(ag$lower / 1e3 - 365.7) < .05, abs(ag$upper / 1e3 - 413.8) < .05,
          all(as.numeric(lg$lag) == c(1, 5, 10, 15, 20)), all(abs(lg$total_2023 / 1e3 - c(447.6, 442.9, 422.5, 411.7, 407.8)) < .05),   # 窗口 1 年 = 当年（附录 9）
          all(abs(pb$y2023 / 1e3 - c(406.9, 438.2, 414.7, 430.4, 407.3, 437.8)) < .05))
urow <- function(row, lab, d) data.table(row = row, lab = lab, v = d$value / 1e3, lo = d$lower / 1e3, hi = d$upper / 1e3, kind = "ui")
# 2026-12-08：行标改短、字号 8·2 → 9·6、C 面加宽（见 ggsave）——审稿意见“标签过密，排版后可读性差”
prt <- rbind(
  data.table(row = 9L, lab = "Primary estimate", v = av(51.7, 2023), lo = av(51.7, 2023, "lo"), hi = av(51.7, 2023, "hi"), kind = "main"),
  urow(8L, "Deaths held at\n2019 cell values", s23("deaths_2019_base", D19)),
  urow(7L, "2023 share held\nat 2022 value", s23("share_jump_removed", "s2023=0.824 (x0.920)")),
  urow(6L, "2023 share on\n2013\u20132022 trend", s23("share_jump_removed", "s2023=0.839 (x0.937)")),
  urow(5L, "Age-specific ratios\n(GBD 2019 curves)", ag),
  data.table(row = 4L, lab = "Lung-cancer window:\n1, 5, 15, 20 years", v = lg$total_2023 / 1e3, lo = NA_real_, hi = NA_real_, kind = "set"),
  data.table(row = 3L, lab = "Attribution level,\n\u00b110%", v = pb$y2023[1:2] / 1e3, lo = NA_real_, hi = NA_real_, kind = "set"),
  data.table(row = 2L, lab = "Attribution drift,\n\u00b15% (2013\u20132023)", v = pb$y2023[3:4] / 1e3, lo = NA_real_, hi = NA_real_, kind = "set"),
  data.table(row = 1L, lab = "Bias correlated with\nexposure decline, \u00b110%", v = pb$y2023[5:6] / 1e3, lo = NA_real_, hi = NA_real_, kind = "set"))
stopifnot(abs(prt$v[1] - 422.5) < .05, nrow(unique(prt[, .(row, lab)])) == 9L)
rng <- prt[kind == "set", .(lo = min(v), hi = max(v)), by = row]
pC <- ggplot(prt, aes(v, row)) +
  geom_vline(xintercept = prt$v[1], linetype = 3, colour = "grey45") +
  geom_segment(data = rng, aes(x = lo, xend = hi, y = row, yend = row), colour = "grey65", linewidth = .55, inherit.aes = FALSE) +
  geom_segment(data = prt[kind == "ui"], aes(x = lo, xend = hi, yend = row, colour = kind), linewidth = .6) +
  geom_point(aes(colour = kind), size = 2.1) +
  scale_colour_manual(values = c(main = "firebrick", ui = "grey25", set = "grey25"), guide = "none") +
  scale_y_continuous(breaks = 9:1, labels = unique(prt[order(-row)]$lab)) +
  scale_x_continuous(breaks = c(350, 400, 450), limits = c(330, 490)) +
  labs(x = "Avoided deaths in 2023\n(thousands; bars are 95% UIs)", y = NULL) + thm +
  theme(axis.text.y = element_text(size = 9.4, lineheight = .92)) +
  coord_cartesian(clip = "off")   # 字母（letter）画在绘图区左上角的外侧，要允许画出绘图区
# D：累计 2014–2023 的区间——死亡计数误差的三种假设（表 S13）；曲线按省级代入（卫星引擎；表 S14）
#   2026-12-08：累计总量以“格子内跨年持续”为主区间（正文 v0.27），这一行标红；独立抽样那一行不再写 main
dp <- fread("output/engine_matrix/death_error_persistence.csv")[metric == "cum_2014_2023"]
stopifnot(abs(dp[analysis == "independent"]$value / 1e3 - 2336.4) < .05, abs(dp[analysis == "independent"]$lower / 1e3 - 2232.6) < .05,
          abs(dp[analysis == "independent"]$upper / 1e3 - 2408.1) < .05, abs(dp[analysis == "persistent_cell"]$lower / 1e3 - 2178.2) < .05,
          abs(dp[analysis == "persistent_cell"]$upper / 1e3 - 2487.4) < .05, abs(dp[analysis == "shared_cause"]$lower / 1e3 - 2027.3) < .05,
          abs(dp[analysis == "shared_cause"]$upper / 1e3 - 2690.0) < .05)
pag <- fread("output/engine_matrix/province_aggregation.csv")[metric == "cumulative 2014-2023"]
EBc <- EM[engine == "B" & metric == "cum_2014_2023"]
stopifnot(abs(pag$A_national / 1e3 - 1850.7) < .05, abs(pag$A_level / 1e3 - 1987.0) < .05, abs(pag$A_decline / 1e3 - 1925.8) < .05,
          abs(pag$A_province / 1e3 - 1643.8) < .05, round(pag$A_province / pag$A_national, 2) == 0.89,             # 正文 §4.4：0·89
          abs(EBc$value / 1e3 - 1850.7) < .05, abs(EBc$lower / 1e3 - 1766) < .5, abs(EBc$upper / 1e3 - 1910) < .5)   # 表 S17 累计行 B 1,851 (1,766–1,910)
#   2026-12-13（主稿 v0.32 / 补充材料 v0.17）：D 面的组标题与行标不再写 engine（稿子里该词已改为 method）：卫星一组按暴露来源写，死亡数误差一组写 primary method
cd <- rbind(
  data.table(set = "Curve aggregation\n(satellite exposure)", row = 4:1,
             lab = c("National mean\n(satellite exposure)", "Provincial 2013 levels,\nnational decline",
                     "National level,\nprovincial declines", "Each province at its\nown level and decline"),
             v = c(pag$A_national, pag$A_level, pag$A_decline, pag$A_province) / 1e3,
             lo = c(EBc$lower / 1e3, NA, NA, NA), hi = c(EBc$upper / 1e3, NA, NA, NA), ref = c(TRUE, FALSE, FALSE, FALSE)),
  data.table(set = "Death-count errors\n(primary method)", row = 3:1,
             lab = c("Independent across\ncells and years", "Persistent within\nage \u00d7 sex \u00d7 cause cell",
                     "One error per cause\n(all cells and years)"),
             v = dp$value / 1e3, lo = dp$lower / 1e3, hi = dp$upper / 1e3, ref = dp$analysis == "persistent_cell"))
stopifnot(nrow(cd) == 7L, identical(dp$analysis, c("independent", "persistent_cell", "shared_cause")), sum(cd$ref) == 2L)   # 两组都按自上而下排列；各组的主行（卫星组的全国均值、死亡数误差组的格子内持续）用红色
cd[, lab := factor(lab, levels = rev(unique(lab)))]                                        # 因子水平取反：第一行在最上
cd[, set := factor(set, levels = rev(unique(set)))]
pD <- ggplot(cd, aes(v, lab)) +
  geom_segment(data = cd[!is.na(lo)], aes(x = lo, xend = hi, yend = lab, colour = ref), linewidth = .6) +
  geom_point(aes(colour = ref), size = 2.2) +
  geom_text(aes(x = ifelse(is.na(hi), v, hi) + 18, label = formatC(round(v), format = "d", big.mark = ",")), hjust = 0, size = 2.8, colour = "grey20") +
  facet_grid(rows = vars(set), scales = "free_y", space = "free_y", switch = "y") +
  scale_colour_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey25"), guide = "none") +
  scale_x_continuous(breaks = seq(1600, 2600, 200), limits = c(1600, 2950)) +
  labs(x = "Cumulative avoided deaths 2014\u20132023 (thousands)", y = NULL) + thm +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, size = 9.5), axis.text.y = element_text(size = 9.5, lineheight = .95))
ggsave(file.path(fig, "fig10_sensitivity.png"),
       ((free(pan(pA, "A")) / free((pan(pB, "B") | (pC + letter("C"))) + plot_layout(widths = c(1, 1.35))) / free(pan(pD, "D"))) +
          plot_layout(heights = c(1, 1.55, 1.12))) & tagthm,   # free()：各行不互相对齐绘图区——默认对齐会把 B、C 挤到与 A 的长行标齐平处
                                                              # 2026-12-08：B|C 一行加高、C 面占 1·35 份（widths 要写在嵌套的 B|C 上才生效），C 的九行行标两行 9·4 号字才不打架；A 面高度不能压（六行行标会叠）
       width = 7, height = 10.2, dpi = 300)

# ================= fig7：A 21 国斜率 + B 人口 5000 万及以上 30 国 + C 前十降幅 + D 中印轨迹 + E 印度走中国路径 =================
pw7 <- fread("output/global_exposure/table_policy_windows.csv")
pw7 <- pw7[country != "Global"][, .(country, y2013 = pm2013, y2023 = pm2023, d = d13_23_yr)][order(-d)]
ordc <- reorder(pw7$country, -pw7$d); pw7[, rank := as.numeric(ordc)]
pw7[, `:=`(v_lo = pmin(y2013, y2023), v_hi = pmax(y2013, y2023))]        # 数值标在线段两端的外侧（左小右大），不再上下错开
pA <- ggplot(pw7, aes(y = rank)) +
  geom_segment(aes(x = y2013, xend = y2023, yend = rank, colour = d < 0), show.legend = FALSE) +
  geom_point(aes(x = y2013), size = 2, shape = 21, fill = "white", colour = "grey30") +
  geom_point(aes(x = y2023, colour = d < 0), size = 2.2, show.legend = FALSE) +
  geom_text(aes(x = v_lo, label = sprintf("%.0f", v_lo)), hjust = 1.5, size = 2.4, colour = "grey35") +
  geom_text(data = pw7[abs(y2013 - y2023) >= 0.5], aes(x = v_hi, label = sprintf("%.0f", v_hi)), hjust = -.5, size = 2.4, colour = "grey35") +
  scale_y_continuous(breaks = pw7$rank, labels = pw7$country) +
  scale_colour_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey45")) +
  labs(x = expression(PM[2.5]~"("*mu*g/m^3*"), population-weighted"), y = NULL) +
  coord_cartesian(xlim = c(0, 78)) + thm
pm <- fread("data_raw/gbd2023/ghdx_pm_x/IHME_GBD_2023_AIR_POLLUTION_1990_2023_PM_Y20250930.CSV")
# B：2023 年人口 5000 万及以上的 30 国（R/89_rank_pop50m.R；世行人口 SP.POP.TOTL），2013–2023 年均变化与 95% 区间，
#    按降幅排序分两栏（左 1–15、右 16–30）。2026-12-07 替换原“中/新密度图 P = 0·84”：正文不再把 204 国的 rank 1 概率当结论
#    （小国区间宽，概率只有 0·84），改报人口大国的分组；204 国的概率留在附录 2。
p50 <- fread("output/global_exposure/rank_pop50m.csv")
stopifnot(nrow(p50) == 30L, p50[order(ann)][1]$location_id == 6L, p50[order(ann)][2]$location_name == "France",   # 正文 §3.2：30 国；第二名法国
          abs(p50[order(ann)][1]$ann + 1.976) < .005, abs(p50[order(ann)][2]$ann + 0.606) < .005, all(is.finite(p50$se)))
SHORT <- c("Democratic Republic of the Congo" = "DR Congo", "United Republic of Tanzania" = "Tanzania", "Russian Federation" = "Russia",
           "United States of America" = "USA", "United Kingdom" = "UK", "Republic of Korea" = "South Korea",
           "Iran (Islamic Republic of)" = "Iran", "Viet Nam" = "Vietnam")
setorder(p50, ann)
p50[, r := .I]
p50[, short := unname(SHORT[location_name])][is.na(short), short := location_name]
p50[, col := ifelse(r <= 15L, "Ranks 1\u201315", "Ranks 16\u201330")]
lv <- c(rev(p50$short[p50$r <= 15L]), rev(p50$short[p50$r > 15L]))
p50[, lab := factor(as.character(short), levels = c("__L", lv[1:15], "__R", lv[16:30]))]   # 两栏各留一个顶上的空行（__L、__R）放栏标题；第一位在顶上
p50[, grp := fifelse(location_id == 6L, "China", fifelse(location_id == 163L, "India", "Other countries"))]
p50[, fmt := fifelse(ann < 0, sprintf("\u2212%.2f", abs(ann)), sprintf("+%.2f", ann))]                # 下降写负号、上升写正号（印度 +0·18）
pB <- ggplot(p50, aes(ann, lab)) +
  geom_vline(xintercept = 0, linetype = 3, colour = "grey45", linewidth = .35) +
  geom_errorbarh(aes(xmin = ann - 1.96 * se, xmax = ann + 1.96 * se), height = .18, linewidth = .35, colour = "grey50") +
  geom_point(aes(colour = grp), size = 1.9, show.legend = FALSE) +
  geom_text(data = p50[r <= 2L | location_id == 163L], aes(x = ann + 1.96 * se + .07, label = fmt),
            hjust = 0, size = 2.5, colour = "grey20") +                      # 只标中国、法国、印度的数值，放在点的右侧
  scale_colour_manual(values = c(China = "firebrick", India = "darkorange3", `Other countries` = "grey30")) +   # 图例写在图注里（中国红、印度橙）
  geom_text(data = data.table(col = c("Ranks 1\u201315", "Ranks 16\u201330"), lab = factor(c("__L", "__R"), levels = levels(p50$lab)),
                              title = c("Ranks 1\u201315", "Ranks 16\u201330")),
            aes(x = -2.25, y = lab, label = title), inherit.aes = FALSE, hjust = 0, vjust = 0.7, size = 2.8,
            fontface = "bold", colour = "grey15") +                         # 两栏各自的标题（不用分面标题条：半幅宽度放不下）
  scale_y_discrete(labels = function(x) ifelse(x %in% c("__L", "__R"), "", x), expand = expansion(add = c(0.55, 0.55))) +
  scale_x_continuous(breaks = c(-2, 0, 1), labels = c("\u22122", "0", "1")) +
  facet_wrap(~ col, ncol = 2, scales = "free_y") +
  labs(x = "Annualised change 2013\u20132023 (\u00b5g/m\u00b3/yr)", y = NULL) +
  coord_cartesian(xlim = c(-2.3, 1.7)) + thm +
  theme(strip.text = element_blank(), strip.background = element_blank())    # 放在 thm 之后才生效；栏标题用上面的 geom_text
# C：204 国与地区年均降幅前十（点估计降序）。95% 区间按两国年公布区间独立合成（同 B 面口径、正文 §3.4）
h3 <- fread("data_meta/gbd2021_location_hierarchy_level3.csv")
rk <- fread("output/global_exposure/country204_decline_ranking.csv")
w7 <- dcast(pm[location_id %in% h3$location_id & year_id %in% c(2013, 2023),
               .(location_id, year = year_id, m = mean, s = (upper - lower) / 3.92)],
            location_id ~ year, value.var = c("m", "s"))
w7[, `:=`(ann = (m_2023 - m_2013) / 10, se = sqrt(s_2013^2 + s_2023^2) / 10)]
t10 <- head(rk[order(ann)], 10)
t10[, `:=`(se = w7$se[match(location_id, w7$location_id)], cn6 = location_id == 6L,
           country = factor(location_name, levels = rev(location_name)))]
stopifnot(t10[1]$location_id == 6L, t10[2]$location_id == 69L,          # 中国第一、新加坡第二（对拍正文 §3.4）
          abs(t10[1]$ann + 1.976) < .005, all(is.finite(t10$se)))
pC <- ggplot(t10, aes(ann, country, colour = cn6)) +
  geom_vline(xintercept = 0, linetype = 3, colour = "grey45", linewidth = .35) +
  geom_errorbarh(aes(xmin = ann - 1.96 * se, xmax = ann + 1.96 * se), height = .25, linewidth = .45, show.legend = FALSE) +
  geom_point(size = 2.3, show.legend = FALSE) +
  geom_text(aes(x = ann + 1.96 * se + .04, label = sprintf("\u2212%.2f", abs(ann))), hjust = 0, size = 2.6,
            colour = "grey25", show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey30")) +
  labs(x = "Annualised decline 2013\u20132023\n(\u00b5g/m\u00b3/yr); ten largest of 204", y = NULL) +
  coord_cartesian(xlim = c(-2.25, 0.12), clip = "off") + thm   # clip：字母画在绘图区外
# D、E：中印（原 fig6；附录 10，表 S6）。A 轨迹；B 中国已实现、印度走中国相对路径、印度实际
tj <- fread("output/global_exposure/table_country_trajectories.csv")[country %in% c("China", "India")]
gap23 <- tj[country == "India" & year == 2023]$mean - tj[country == "China" & year == 2023]$mean
stopifnot(round(gap23) == 22, abs(gap23 - 22.06) < .05, abs(tj[country == "China" & year == 2013]$mean - 51.7) < .05,
          abs(tj[country == "India" & year == 2013]$mean - 52.3) < .05)      # 附录 10 / 表 S6；正文图 5D 图注：2023 年相差 22 µg/m³（54·1 − 32·0）
pD <- ggplot(tj, aes(year, mean, colour = country)) +
  geom_ribbon(aes(ymin = lower, ymax = upper, fill = country), alpha = .18, colour = NA) +
  geom_line(linewidth = .95) +
  geom_vline(xintercept = 2013, linetype = 2, colour = "grey40") +
  annotate("segment", x = 2024.1, y = tj[country == "China" & year == 2023]$mean, xend = 2024.1, yend = tj[country == "India" & year == 2023]$mean,
           arrow = arrow(ends = "both", length = unit(.08, "in")), colour = "grey25") +
  annotate("text", 2024.8, 58.5, hjust = 0, size = 3.1, colour = "grey15", label = "22 µg/m³\n(2023)") +   # 2026-12-07：箭头与标注移到 2023 年右侧（半幅宽度）
  scale_colour_manual(values = c("China" = "firebrick", "India" = "darkorange3")) +
  scale_fill_manual(values = c("China" = "firebrick", "India" = "darkorange3")) +
  scale_x_continuous(breaks = c(1990, 2000, 2010, 2020)) +
  labs(x = NULL, y = expression(PM[2.5]~"("*mu*g/m^3*")"), colour = NULL, fill = NULL) +   # 半幅高度放不下两行的纵轴标题；人口加权写在图注里
  coord_cartesian(xlim = c(1989.5, 2034), ylim = c(18, 92)) + thm
cmp <- fread("output/burden_india/table_china_india_comparison.csv")
ui <- fread("output/burden_india/table_ui_india_china_path.csv")[cause == "TOTAL"]
bar <- rbind(
  cmp[country == "China (realized)", .(year, series = "China, realised", v = avoided / 1e3)],
  cmp[grepl("China path", country, fixed = TRUE), .(year, series = "India on China's path", v = -avoided / 1e3)],
  cmp[country == "India (hold 2013)", .(year, series = "India, actual", v = avoided / 1e3)])
bar[, series := factor(series, levels = c("China, realised", "India on China's path", "India, actual"))]
ui2 <- ui[, .(year, lo = -upper / 1e3, hi = -lower / 1e3)]
ui2[, series := factor("India on China's path", levels = levels(bar$series))]
stopifnot(abs(bar[series == "India on China's path" & year == 2023]$v - 414.3) < .05, abs(ui2[year == 2023]$lo - 383.0) < .05,   # 正文 §3.5：414,000（383,000–443,000）
          abs(ui2[year == 2023]$hi - 442.8) < .05, abs(bar[series == "China, realised" & year == 2023]$v - 422.5) < .05, all(ui2$lo < ui2$hi))
pE <- ggplot(bar, aes(factor(year), v, fill = series)) +
  geom_col(position = position_dodge(.8), width = .6, colour = "grey25", linewidth = .15) +
  geom_errorbar(data = ui2, aes(x = factor(year), ymin = lo, ymax = hi, group = series),
                position = position_dodge(.8), width = .2, colour = "grey20", linewidth = .35, inherit.aes = FALSE) +
  geom_hline(yintercept = 0, colour = "grey30", linewidth = .3) +
  scale_fill_manual(values = c("China, realised" = "firebrick", "India on China's path" = "darkorange3", "India, actual" = "grey60"), name = NULL) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +   # 三个图例项排成一列（两行时半幅宽度放不下）
  labs(x = NULL, y = "Avoided deaths\n(thousands)", fill = NULL) + thm + coord_cartesian(clip = "off")   # clip：字母（letter）画在绘图区外
ggsave(file.path(fig, "fig7_global_context.png"), ((free(pan(pA, "A")) / free((pan(pB, "B") | (pC + letter("C"))) + plot_layout(widths = c(1.3, 1)))
       / free(pan(pD, "D") | (pE + letter("E")))) + plot_layout(heights = c(1.05, 1.34, 1))) & tagthm, width = 7, height = 10.2, dpi = 300)   # free()：三行不互相对齐绘图区（对齐会把 A 的绘图区挤窄、国名压到数值上）

# ================= fig3：A 阶梯（带 95% UI）+ B 边际收益 =================
lad <- fread("output/engine_matrix/ladder_ui.csv")
# ladder_ui.csv 的 lower、upper 两列带负号（与 value 反号）：区间 = (−upper, −lower)。对拍表 S18（原主稿表 3；千人；95% UI）
lad[, `:=`(rung = as.numeric(rung), avoidable = value / 1e3, lo = -upper / 1e3, hi = -lower / 1e3, ec = engine)]   # ec：引擎代码（映射图例前保留）
stopifnot(setequal(unique(lad$engine), c("A", "C", "E")), all(lad$lo < lad$avoidable & lad$avoidable < lad$hi), nrow(lad) == 18L)
T3 <- data.table(ec = rep(c("A", "C", "E"), each = 6), rung = rep(c(25, 20, 15, 10, 5, 2.4), 3),
                 v = c(228.7, 426.9, 664.3, 952.9, 1310.7, 1533.4, 235.9, 438.7, 678.7, 967.5, 1322.6, 1542.7, 243.2, 437.3, 654.4, 907.4, 1241.6, 1510.6),
                 lo = c(211.7, 395.5, 615.6, 884.0, 1214.6, 1421.2, 218.0, 405.0, 626.3, 891.6, 1217.0, 1418.4, 222.4, 400.2, 599.3, 832.3, 1141.6, 1392.5),
                 hi = c(245.3, 457.3, 711.6, 1022.0, 1406.8, 1647.7, 253.7, 471.7, 730.1, 1042.7, 1426.5, 1665.6, 260.3, 468.0, 700.9, 973.0, 1332.4, 1620.9))
m3 <- merge(T3, lad[, .(ec, rung, vf = avoidable, lof = lo, hif = hi)], by = c("ec", "rung"))
stopifnot(nrow(m3) == 18L, max(abs(m3$v - m3$vf)) < .06, max(abs(m3$lo - m3$lof)) < .06, max(abs(m3$hi - m3$hif)) < .06)
LE <- c(A = "GBD anchored (ages 2+)", C = "GBD curve (25+, TMREL)", E = "GEMM (25+)")      # 与原表 3（现表 S18）的列表头一致
lad[, engine := factor(LE[engine], levels = LE)]
RL <- c("25" = "25\nIT-2", "20" = "20", "15" = "15\nIT-3", "10" = "10\nIT-4", "5" = "5\nAQG", "2.4" = "2\u00b74\nTMREL")   # 2026-12-08：去掉括号并加宽 A 面（见 ggsave）——"(AQG)" 与 "TMREL" 原先贴在一起；TMREL 档即表 S17 的 "TMREL floor"
lad[, rf := factor(sprintf("%g", rung), levels = names(RL), labels = RL)]
pA <- ggplot(lad, aes(rf, avoidable, colour = engine, group = engine)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = .5, linewidth = .45, position = position_dodge(.7)) +
  geom_line(position = position_dodge(.7), linewidth = .7) +
  geom_point(position = position_dodge(.7), size = 2.2) +
  # 2026-12-13（主稿 v0.33）：数值是主方法（A）的估计，标签要落在 A 自己的点上方。图层里三种方法都得在（另两种写成空串），
  #   dodge 才会把标签挪到与 A 的点相同的位置；原先只给 A 一组，dodge 不起作用，标签落在每组三个点的正中、压在另两种方法的点上
  geom_text(aes(y = hi, label = ifelse(ec == "A", formatC(round(avoidable), format = "d", big.mark = ","), "")), position = position_dodge(.7),
            vjust = -.7, size = 2.9, colour = "grey20", show.legend = FALSE) +
  scale_colour_manual(values = c("steelblue", "firebrick", "darkgreen")) +
  scale_y_continuous(breaks = seq(0, 1800, 500), limits = c(0, 1900)) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = expression("Counterfactual PM"[2.5]~"("*mu*g/m^3*"), from 32 in 2023"), y = "Additional avoidable deaths\nper year (thousands; 95% UI)", colour = NULL) + thm +
  theme(axis.text.x = element_text(size = 9.5))
la <- lad[ec == "A"][order(-rung)]
step <- data.table(
  int = c("32–25", "25–20", "20–15", "15–10", "10–5", "5–2.4"),
  gain = c(la$avoidable[1] / 7, diff(la$avoidable) / c(5, 5, 5, 5, 2.6)))
stopifnot(round(step$gain[6]) == 86, round(step$gain[1]) == 33, all(diff(step$gain) > 0))   # 边际收益随浓度下降而增大（附录 11）
step[, int := factor(int, levels = int)]
pB <- ggplot(step, aes(int, gain)) +
  geom_col(fill = "steelblue", colour = "grey25", linewidth = .15, width = .62) +
  geom_text(aes(label = sprintf("%.0f", gain)), vjust = -.4, size = 3, colour = "grey20") +
  labs(x = expression("Concentration interval ("*mu*g/m^3*")"), y = "Marginal gain per 1 µg/m³\n(thousand deaths)") +
  coord_cartesian(ylim = c(0, 102)) + thm + theme(axis.text.x = element_text(size = 8))
ggsave(file.path(fig, "fig3_forward_ladder.png"), ((pan(pA, "A") | pan(pB, "B")) + plot_layout(widths = c(1.2, 1))) & tagthm,
       width = 7, height = 4.4, dpi = 300)   # 2026-12-08：A 面略加宽，横轴六个档位的标签（IT-2 … TMREL）才留得出间隙；B 面相应变窄，刻度字号调小（见 pB）

# ================= fig5：RR 曲线（TMREL 归一），单幅；补充材料图 S4（v0.24 时为 S1） =================
#   2026-12-05 自 R/40_figures.R 移入：去掉图内标题（Lancet 要求图内不写标题），糖尿病曲线的标注移到曲线下方（原先压线），灰带加注 TMREL
#   2026-12-13（主稿 v0.30 / 补充材料 v0.15）：图内显示名 T2DM 改为 Diabetes mellitus（GBD 2023 的病因 587 是各型合计）；
#     数据表里的键仍是 T2DM。标注改成两行，写成一行会超出面板右边
rr <- fread("data_processed/gbd2023/rr_curves_pm.csv")
ck <- c(ISCHEMIC_HEART_DISEASE = "IHD", STROKE = "Stroke", COPD = "COPD", LUNG_CANCER = "Lung cancer",
        LOWER_RESPIRATORY_INFECTIONS = "LRI", DIABETES = "Diabetes mellitus", DEMENTIA = "Dementia")
rr[, cause := ck[cause_key]]
rr6 <- rr[cause %in% c("IHD", "Stroke", "COPD", "Lung cancer", "LRI", "Diabetes mellitus")]
p5 <- ggplot(rr6[x <= 100], aes(x, rr_tmrel, colour = cause)) +
  geom_vline(xintercept = c(2.4, 5.9), linetype = 3, colour = "grey55") +
  geom_vline(xintercept = 32, linetype = 3, colour = "steelblue") +
  annotate("rect", xmin = 2.4, xmax = 5.9, ymin = 1, ymax = 2.6, alpha = .06, fill = "grey20") +
  geom_line(linewidth = .75) +
  annotate("text", 4.15, 2.6, size = 2.9, colour = "grey35", label = "TMREL") +
  annotate("text", 33, 2.6, hjust = 0, size = 3, colour = "steelblue4", label = "China 2023 (32)") +
  annotate("text", 58, 1.14, hjust = 0, size = 3, colour = "grey30", label = "Diabetes mellitus:\n99.9% of max RR by 29") +
  scale_colour_brewer(palette = "Dark2", name = NULL) +
  labs(x = expression(PM[2.5]~"("*mu*g/m^3*")"), y = "RR (TMREL-normalised)") +
  coord_cartesian(ylim = c(1, 2.7)) + thm
ggsave(file.path(fig, "fig5_rr_saturation.png"), p5, width = 7, height = 4.4, dpi = 300)

cat("five composite figures (fig2, fig3, fig4, fig7, fig10) and fig5 written to", fig, "\n")
