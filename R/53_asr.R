# 53_asr.R —— 补3：年龄标准化避免率（中国 2013 人口为标准）＋主情景分年点值
# 用法: Rscript R/53_asr.R <cells_gbd> <out_csv>
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
cells <- fread(a[1]); C <- build_curve(fread(sub("[.]csv$", "_curves.csv", a[1])), step = 0.5, xmax = 300)
z <- cells[scenario == "hold_2013"]
z[, avoided := avoided_point(z, C, "anchored")$avoided]
# 标准权重：2013 年年龄-性别人口构成
w13 <- unique(z[year == 2013, .(age_id, sex_id, w = pop)])
w13[, w := w / sum(w)]
z <- w13[z, on = .(age_id, sex_id)]
asr <- z[year >= 2013, .(asr = sum(w * avoided / pop) * 1e5), by = year][order(year)]
fwrite(asr, a[2])
print(asr[, .(year, asr_per100k = round(asr, 2))])
