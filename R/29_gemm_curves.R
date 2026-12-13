# 29_gemm_curves.R —— 由 Burnett 2018 PNAS Table S2（含中国男性队列版）生成 GEMM RR 曲线表
# 公式（SI Table S2 脚注）：GEMM(z) = exp{ θ·log(z/α+1) / (1+exp{−(z−μ)/ν}) }，z = max(0, PM2.5 − 2.4 µg/m³)
# θ 的年龄行（NCD+LRI/IHD/Stroke）按 5 岁组中点映射到 Results Tool 年龄 id；COPD/肺癌/LRI 单行（>25）
# GEMM 无 T2DM 曲线（其五病种为 IHD/卒中/COPD/肺癌/LRI）→ GEMM 情景不含 T2DM
# UI 近似：θ ± 1.96·SE（GEMM 论文用 bootstrap 集成，此处为单参数近似，报告时注明）
# 用法: Rscript R/29_gemm_curves.R <gemm_params_csv> <out_csv>

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/29_gemm_curves.R <params_csv> <out_csv>")
p <- fread(a[1])

# 病因与年龄映射：cause_key -> GBD cause_id；age_id(tool) -> GEMM 年龄中点
CAUSE_MAP <- c(IHD = 493L, STROKE = 494L, COPD = 509L, LUNG_CANCER = 426L, LRI = 322L)
AGE_MAP <- setNames(c(27.5, 32.5, 37.5, 42.5, 47.5, 52.5, 57.5, 62.5, 67.5, 72.5, 77.5, 85),
                    10:21)                       # 25-29 … 75-79, 80+

gemm_rr <- function(theta, alpha, mu, nu, pm) {
  z <- pmax(0, pm - 2.4)
  exp(theta * log(z / alpha + 1) / (1 + exp(-(z - mu) / nu)))
}

grid <- seq(0, 300, by = 0.5)
out <- list()
for (ck in names(CAUSE_MAP)) {
  pp <- p[cause == ck]
  ages_use <- if (nrow(pp) == 1L) AGE_MAP else pp[age_mid %in% AGE_MAP]   # 单行病因用同一 θ 配所有年龄
  for (ag in names(AGE_MAP)) {
    row <- if (nrow(pp) == 1L) pp[1] else pp[age_mid == AGE_MAP[[ag]]]
    if (!nrow(row)) next
    for (sx in 1:2) {                                               # 引擎按 (cause,age,sex) 连接：复制到两性
      out[[length(out) + 1L]] <- data.table(
        cause_id = CAUSE_MAP[[ck]], age_id = as.integer(ag), sex_id = sx,
        x = grid,
        rr = gemm_rr(row$theta, row$alpha, row$mu, row$nu, grid),
        rr_lo = gemm_rr(row$theta - 1.96 * row$theta_se, row$alpha, row$mu, row$nu, grid),
        rr_hi = gemm_rr(row$theta + 1.96 * row$theta_se, row$alpha, row$mu, row$nu, grid),
        cause_key = ck, age_mid = row$age_mid)
    }
  }
}
cur <- rbindlist(out)
stopifnot(cur[, all(rr >= rr_lo & rr <= rr_hi)], cur[order(x), all(diff(rr) >= -1e-9), by = .(cause_id, age_id)][, all(V1)])
fwrite(cur, a[2])
cat(sprintf("wrote %s | %d rows | causes: %s\n", a[2], nrow(cur),
    paste(unique(cur$cause_key), collapse = ", ")))

# ---- 数值自检（与论文 Fig S6/S9 目测对照）----
cat("\nGEMM RR 抽查（θ 取 60-64 岁行 = age_mid 62.5；COPD/LC/LRI 为单行）:\n")
chk <- cur[age_id == 17L & x %in% c(10, 25, 35, 50, 84, 100)]
print(dcast(chk, cause_key ~ x, value.var = "rr"))
cat("\nNCD+LRI（对照 Fig S9 的 2.4–84 观测范围）age 62.5:\n")
print(cur[cause_key == "NCD_LRI" & age_id == 17L & x %in% c(5, 10, 25, 50, 84, 150)][, .(x, rr, rr_lo, rr_hi)])
