# 69_extract_to_audit_cells.R —— Results Tool 原始导出目录（死亡数 + 环境 PM 归因死亡数）→ R/67 审计格子表
#   复用 R/gbd_io.R（zip 不落盘解压、列名版本自适应）；原始导出文件只读、不改名
#   取 measure=Deaths、metric=Number、六病因；互斥年龄组（2-4 岁 + 5-9 … 80+）；
#   男女分性别存在时弃 Both（避免重复计数）；与归因表内连接（只保留有归因估计的格子）
# 用法: Rscript R/69_extract_to_audit_cells.R <deaths_dir> <attr_dir> <out_csv> [location_id]
suppressMessages(library(data.table))
source("R/gbd_io.R")
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("usage: Rscript R/69_extract_to_audit_cells.R <deaths_dir> <attr_dir> <out_csv> [location_id]")
C6 <- c(493L, 494L, 509L, 426L, 322L, 587L)
pick <- function(dir) {
  d <- gbd_read_all(dir)$data
  d <- d[measure == "Deaths" & metric == "Number" & cause_id %in% C6 & !is.na(value)]
  d[, age_id := suppressWarnings(as.integer(age_id))]
  d[age_id %in% c(34L, 6:21)]
}
D <- pick(a[1]); A <- pick(a[2])
D <- D[is.na(rei) | grepl("all risk", rei, ignore.case = TRUE)]
A <- A[grepl("Ambient particulate matter", rei, fixed = TRUE) | (!is.na(rei_id) & rei_id == 86L)]
if (length(a) >= 4) { D <- D[location_id == as.integer(a[4])]; A <- A[location_id == as.integer(a[4])] }
drop_both <- function(d) if (all(c(1L, 2L) %in% d$sex_id)) d[sex_id != 3L] else d
D <- drop_both(D); A <- drop_both(A)
k <- c("location_id", "year", "sex_id", "age_id", "cause_id")
D <- D[, c(k, "location", "age", "value", "lower", "upper"), with = FALSE]
A <- A[, c(k, "value", "lower", "upper"), with = FALSE]
setnames(D, c("value", "lower", "upper"), c("deaths", "deaths_lo", "deaths_hi"))
setnames(A, c("value", "lower", "upper"), c("attr", "attr_lo", "attr_hi"))
cells <- merge(D, A, by = k, all = FALSE)
setcolorder(cells, c(k, "location", "age", "deaths", "deaths_lo", "deaths_hi", "attr", "attr_lo", "attr_hi"))
setorder(cells, year, cause_id, sex_id, age_id)
cat(sprintf("deaths rows %d | attr rows %d | merged %d | locations: %s | years: %s | ages: %d (%s) | sexes: %s\n",
            nrow(D), nrow(A), nrow(cells), paste(sort(unique(cells$location)), collapse = "; "),
            paste(sort(unique(cells$year)), collapse = ","), uniqueN(cells$age_id),
            paste(sort(unique(cells$age)), collapse = " / "), paste(sort(unique(cells$sex_id)), collapse = ",")))
cat(sprintf("attr > deaths: %d | deaths <= 0: %d\n", sum(cells$attr > cells$deaths, na.rm = TRUE), sum(cells$deaths <= 0)))
fwrite(cells, a[3])
