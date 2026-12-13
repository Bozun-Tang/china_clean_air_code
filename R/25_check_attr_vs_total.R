# 25_check_attr_vs_total.R —— 校验 Q5（APMP 归因死亡）与 Q1（总死亡）的逐格一致性
# 一致性要求：同一 (year, sex, age, cause) 上 attr ≤ total；隐含 PAF = attr/total ∈ [0, 0.95] 左右
# 用法: Rscript R/25_check_attr_vs_total.R <q1_csv> <q5_csv>

suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/25_check_attr_vs_total.R <q1_csv> <q5_csv>")
q1 <- fread(a[1]); q5 <- fread(a[2])
key <- c("year", "sex", "age", "cause")
t <- q1[metric == "Number", .(year, sex, age, cause, cause_id, age_id, total = value)]
k <- q5[metric == "Number", .(year, sex, age, cause, cause_id, age_id, attr = value, attr_lo = lower, attr_hi = upper)]
m <- t[k, on = key, nomatch = 0]                                 # 只查两侧都有的格；Q5 缺格 = 该格归因为 0 或未建模
m[, `:=`(paf = attr / total, cover_lo = attr <= total + 1e-9, ui_inside = attr_hi <= total * 1.05)]
cat(sprintf("matched cells: %s | attr > total: %d | attr_ui_hi > 1.05*total: %d\n",
            format(nrow(m), big.mark = ","), sum(!m$cover_lo), sum(!m$ui_inside)))
cat(sprintf("implied PAF: min %.4f  median %.4f  max %.4f\n", min(m$paf), median(m$paf), max(m$paf)))
cat("\nPAF by cause (2013, Both sexes, All ages):\n")
m[year == 2013 & sex == "Both" & age == "All ages", .(cause, attr = round(attr), total = round(total), paf = round(paf, 3))][order(-paf)] |> print()
cat("\nQ5 cells without matching Q1 row (should be 0): ")
k[!t, on = key] |> nrow() |> cat(fill = TRUE)
cat("\nQ1 (finest ages, deaths>0) cells lacking Q5 row (structural zeros, count by cause):\n")
fin <- t[age_id %in% c(2:21, 388L, 389L, 238L, 34L) & total > 0 & sex != "Both"]
fin[!k, on = key][, .(n_missing = .N), by = cause] |> print()
