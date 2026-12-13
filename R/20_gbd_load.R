# 20_gbd_load.R —— 读取并校验一个 GBD Results Tool 查询的导出文件（原始文件只读、不改名、不解压到原目录）
# 用法: Rscript R/20_gbd_load.R <query_dir> <query_id> [spec=data_meta/gbd_query_spec.csv] [out_dir=data_processed/gbd2023]
# 输出: <out_dir>/<query_id>.csv            规范化的长表（measure, metric, location, year, sex, age, cause, rei, value, lower, upper, sex_std, age_std）
#       <out_dir>/<query_id>_report.txt     校验报告（重复、缺值、区间、Both = Male + Female、年龄加总、相对规格的完整性）
#       <out_dir>/<query_id>_manifest.csv   原始文件的大小、修改时间与 MD5（数据版本冻结用）
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
source(file.path(dirname(normalizePath(.f)), "gbd_io.R"))
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 2) stop("usage: Rscript R/20_gbd_load.R <query_dir> <query_id> [spec_csv] [out_dir]")
dir <- a[1]; qid <- a[2]
specf <- if (length(a) >= 3) a[3] else "data_meta/gbd_query_spec.csv"
outd <- if (length(a) >= 4) a[4] else "data_processed/gbd2023"
dir.create(outd, recursive = TRUE, showWarnings = FALSE)
spec <- fread(specf, encoding = "UTF-8"); sr <- spec[query_id == qid]
if (nrow(sr) != 1) stop("query_id not found (or not unique) in ", specf)
xw <- fread("data_meta/province_crosswalk.csv", encoding = "UTF-8")

rd <- gbd_read_all(dir)
rep <- gbd_check(rd$data, sr, xw)
lines <- gbd_report_lines(rep, rd$used, rd$columns_raw)
cat(sprintf("== %s ==\n%s\n", qid, paste(lines, collapse = "\n")))
fwrite(rep$data, file.path(outd, paste0(qid, ".csv")))
writeLines(enc2utf8(lines), file.path(outd, paste0(qid, "_report.txt")), useBytes = TRUE)
man <- data.table(query_id = qid, file = rd$files$path, member = rd$files$member, bytes = file.size(rd$files$path),
                  mtime = format(file.mtime(rd$files$path), "%Y-%m-%d %H:%M:%S"), md5 = unname(tools::md5sum(rd$files$path)))
fwrite(man, file.path(outd, paste0(qid, "_manifest.csv")))
cat(sprintf("wrote %s | %s rows | verdict: %s\n", file.path(outd, paste0(qid, ".csv")), format(nrow(rep$data), big.mark = ","), if (gbd_pass(rep)) "PASS" else "CHECK NEEDED"))
