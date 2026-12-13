# 28b_observed_decomposition.R —— 观测的环境 PM 归因死亡变化（2013→2023）的三因子分解
#   死亡数 = 人口 × 病因别死亡率 × PAF；按 Shapley 对称分解（gbd_burden.R 的 decomp3）把变化拆成人口、率、PAF 三项
#   只用格子表里的 pop、deaths、paf_obs，不用暴露序列和 RR 曲线，所以与肺癌滞后期无关
#   输出：<out_csv>  每行一个口径（六病因合计 / 五个成人病因合计 / 逐病因），列 total, population, rate, paf（例）
# 用法: Rscript R/28b_observed_decomposition.R <cells_csv> <out_csv> [y0=2013] [y1=2023]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_burden.R"))
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/28b_observed_decomposition.R <cells_csv> <out_csv> [y0] [y1]")
y0 <- if (length(a) >= 3) as.integer(a[3]) else 2013L; y1 <- if (length(a) >= 4) as.integer(a[4]) else 2023L
cells <- fread(a[1])
if ("scenario" %in% names(cells)) cells <- cells[scenario == "hold_2013"]
CN <- c(`493` = "IHD", `494` = "Stroke", `509` = "COPD", `426` = "Lung cancer", `322` = "LRI", `587` = "T2DM")
cells[, cause := CN[as.character(cause_id)]]
one <- function(d, lab) {
  w <- dcast(d[year %in% c(y0, y1)], sex_id + age_id + cause_id ~ year, value.var = c("pop", "deaths", "paf_obs"))
  w <- w[complete.cases(w)]
  r <- decomp3(w[[paste0("pop_", y0)]], w[[paste0("deaths_", y0)]] / w[[paste0("pop_", y0)]], w[[paste0("paf_obs_", y0)]],
               w[[paste0("pop_", y1)]], w[[paste0("deaths_", y1)]] / w[[paste0("pop_", y1)]], w[[paste0("paf_obs_", y1)]])
  data.table(scope = lab, cells = nrow(w), total = r$total, population = r$population, rate = r$rate, paf = r$paf)
}
res <- rbind(one(cells, "six causes"), one(cells[cause_id != 587L], "five adult causes"),
             rbindlist(lapply(names(CN), function(k) one(cells[cause_id == as.integer(k)], CN[[k]]))))
fwrite(res, a[2])
print(res[, .(scope, cells, total = round(total), population = round(population), rate = round(rate), paf = round(paf))])
cat("written", a[2], "\n")
