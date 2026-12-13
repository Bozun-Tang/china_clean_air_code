# 20a_gbd_load_selftest.R —— 用合成的导出文件自测 GBD 读取与校验函数（20_gbd_load.R / gbd_io.R）
# 合成数据只用于测试程序，不是真实数据，全部写在 output/validation/gbd_loader_test/ 下（文件名均含 SYNTHETIC）
# 覆盖：Id 式列名 + 年份在 Param 列 + UTF-8 BOM + 拆成两个文件；snake_case 列名 + year_id + zip 压缩（zip 由本脚本写出）；
#       按 ValType 分行的区间（Mean / Lower / Upper）；只有名称没有 ID；以及人为植入的错误是否被检出
#       合成数据的编号按 GBD 约定：sex_id 1 = Male、2 = Female、3 = Both；age_id 2–21 为互斥年龄组、22 = All ages
#       规格文件的 years 字段写成区间（syn）与年份清单（syn_a）两种形式，各测一遍
# 用法: Rscript R/20a_gbd_load_selftest.R [stage = all | build | check]
.args <- commandArgs(trailingOnly = FALSE); .f <- sub("^--file=", "", .args[grepl("^--file=", .args)])
options(error = function() { traceback(3); quit(status = 1) })
source(file.path(dirname(normalizePath(.f)), "gbd_io.R"))
stage <- commandArgs(trailingOnly = TRUE)[1]; if (is.na(stage)) stage <- "all"
td <- "output/validation/gbd_loader_test"
dirs <- c("a_new_split", "b_snake_zip", "c_valtype_long", "d_names_only", "e_bad", "out")

# 最简 ZIP 写出（仅存储、不压缩；自测用，不依赖外部 zip 程序）：本地文件头 + 数据 + 中央目录 + 目录结束记录
zip_store <- function(file, zip, member) {
  b <- readBin(file, "raw", n = file.size(file)); nm <- charToRaw(member)
  tab <- integer(256)                                                 # CRC-32 查表（多项式 0xEDB88320 的反射形式）
  for (n in 0:255) { c <- n; for (k in 1:8) c <- if (c %% 2) bitwXor(c %/% 2, -306674912L) else c %/% 2; tab[n + 1] <- c }
  h <- -1L
  for (x in as.integer(b)) h <- bitwXor(as.integer((h + 4294967296) %/% 256), tab[bitwAnd(h, x) + 1L])   # 逻辑右移 8 位
  h <- bitwXor(h, -1L); crc <- if (h < 0) h + 4294967296 else h
  con <- file(zip, open = "wb"); on.exit(close(con))
  w16 <- function(v) writeBin(as.integer(v), con, size = 2, endian = "little")
  w32 <- function(v) writeBin(as.integer(v), con, size = 4, endian = "little")
  wcrc <- function() w16(c(crc %% 65536, crc %/% 65536))
  w32(0x04034b50L); w16(c(20L, 0L, 0L, 0L, 33L)); wcrc(); w32(c(length(b), length(b))); w16(c(length(nm), 0L))                 # 本地文件头
  writeBin(nm, con); writeBin(b, con)
  w32(0x02014b50L); w16(c(20L, 20L, 0L, 0L, 0L, 33L)); wcrc(); w32(c(length(b), length(b)))                          # 中央目录
  w16(c(length(nm), 0L, 0L, 0L, 0L)); w32(c(0L, 0L)); writeBin(nm, con)
  w32(0x06054b50L); w16(c(0L, 0L, 1L, 1L)); w32(c(46L + length(nm), 30L + length(nm) + length(b))); w16(0L)        # 目录结束记录
  invisible(zip)
}

if (stage %in% c("all", "build")) {
  for (d in dirs) unlink(file.path(td, d), recursive = TRUE)
  for (d in dirs) dir.create(file.path(td, d), recursive = TRUE)

  # ---- 合成的“真值”：先造年龄组 × 性别层，再派生 Both 与 All Ages（保证加总关系精确成立） ----
  loc <- data.table(location_id = c(6L, 501L, 502L, 503L), location = c("China", "Beijing", "Hebei", "Taiwan (Province of China)"))
  cau <- data.table(cause_id = c(493L, 511L), cause = c("Ischaemic heart disease", "Tracheal, bronchus, and lung cancer"))
  ag <- data.table(age_id = 2:22, age = c("Early Neonatal", "Late Neonatal", "Post Neonatal", "1-4 years", paste0(seq(5, 75, 5), "-", seq(9, 79, 5), " years"), "80+", "All Ages"))
  sx <- data.table(sex_id = 1:3, sex = c("Male", "Female", "Both"))
  cell <- setnames(CJ(loc$location_id, 2013:2015, 2:21, 1:2, cau$cause_id), c("location_id", "year", "age_id", "sex_id", "cause_id"))
  cell[, value := as.numeric(1000 * location_id + 100 * (year - 2013) + 10 * age_id + 5000 * (sex_id == 2) + 3 * cause_id)]
  tr <- rbind(cell,
              cell[, .(value = sum(value)), by = .(location_id, year, age_id, cause_id)][, sex_id := 3L],
              cell[, .(value = sum(value)), by = .(location_id, year, sex_id, cause_id)][, age_id := 22L],
              cell[, .(value = sum(value)), by = .(location_id, year, cause_id)][, `:=`(sex_id = 3L, age_id = 22L)])
  tr <- Reduce(function(x, y) merge(x, y, by = intersect(names(x), names(y))), list(tr, loc, cau, ag, sx))
  tr[, `:=`(lower = round(0.8 * value), upper = round(1.25 * value))]
  stopifnot(nrow(ag) == 21L, nrow(tr) == 1512L, !anyDuplicated(tr[, c("location_id", "year", "age_id", "sex_id", "cause_id"), with = FALSE]))

  write_bom <- function(x, path) {                                   # 带 UTF-8 BOM 的 CSV（先写临时文件，再在前面加 BOM）
    tmp <- tempfile(fileext = ".csv"); fwrite(x, tmp); raw <- readBin(tmp, "raw", n = file.size(tmp)); unlink(tmp)
    con <- file(path, open = "wb"); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con); writeBin(raw, con); close(con)
  }
  xa <- tr[, .(MeasureId = 1L, MeasureName = "Deaths", MetricId = 1L, MetricName = "Number", ParamType = "Year", Param = year, ValType = "",
               LocationId = location_id, LocationName = location, SexId = sex_id, SexName = sex, AgeId = age_id, AgeName = age,
               CauseId = cause_id, CauseName = cause, ReiId = NA_integer_, ReiName = NA_character_, Value = value, Lower = lower, Upper = upper)]
  half <- floor(nrow(xa) / 2)                                        # A：拆成两个文件
  write_bom(xa[1:half], file.path(td, "a_new_split", "SYNTHETIC_CODE_a1.csv")); write_bom(xa[(half + 1):nrow(xa)], file.path(td, "a_new_split", "SYNTHETIC_CODE_a2.csv"))
  xb <- copy(xa[, .(measure_id = MeasureId, measure_name = MeasureName, metric_id = MetricId, metric_name = MetricName, year_id = Param,
                    location_id = LocationId, location_name = LocationName, sex_id = SexId, sex_name = SexName, age_id = AgeId, age_name = AgeName,
                    cause_id = CauseId, cause_name = CauseName, rei_id = ReiId, rei_name = ReiName, value = Value, lower = Lower, upper = Upper)])
  fwrite(xb, file.path(td, "b_snake_zip", "SYNTHETIC_b1.csv"))      # B：同一文件再压成 zip（模拟“下载了 zip 又解压到同一文件夹”）
  zip_store(file.path(td, "b_snake_zip", "SYNTHETIC_b1.csv"), file.path(td, "b_snake_zip", "SYNTHETIC_b_export.zip"), "SYNTHETIC_b1.csv")
  pick <- c("MeasureId", "MeasureName", "MetricId", "MetricName", "ParamType", "Param", "LocationId", "LocationName", "SexId", "SexName", "AgeId", "AgeName", "CauseId", "CauseName", "ReiId", "ReiName")
  blk <- function(col, vt) { z <- copy(xa[, c(pick, col), with = FALSE]); setnames(z, col, "Value"); z[, ValType := vt] }
  xc <- rbind(blk("Value", "Mean"), blk("Lower", "Lower"), blk("Upper", "Upper"))
  fwrite(xc, file.path(td, "c_valtype_long", "SYNTHETIC_c.csv"))     # C：区间按行
  xd <- xa[, .(Measure = MeasureName, Metric = MetricName, Year = Param, Location = LocationName, Sex = SexName, Age = AgeName, Cause = CauseName, Value, Lower, Upper)]
  fwrite(xd, file.path(td, "d_names_only", "SYNTHETIC_d.csv"))       # D：只有名称
  xe <- rbind(copy(xa), xa[1])                                       # E：植入 4 类错误（重复行 …
  xe[2, `:=`(Value = Upper + 1000)]                                  # … 超出区间 …
  drop <- which(xe$LocationName == "Hebei" & xe$Param == 2015L & xe$SexName == "Female" & xe$AgeName == "5-9 years" & xe$CauseName == cau$cause[1])[1]
  xe <- xe[-drop]                                                    # … 缺一格 …
  xe[3, Value := NA_real_]                                           # … 缺值
  write_bom(xe, file.path(td, "e_bad", "SYNTHETIC_e.csv"))

  # ---- 规格文件（模拟 data_meta/gbd_query_spec.csv 的行）：syn 用年份区间，syn_a 用年份清单 ----
  spec <- data.table(query_id = "syn", dir = "", gbd_estimate = "", measure = "Deaths", metric = "Number", risk = "", cause = "", age = "", sex = "Both;Male;Female",
                     year = "2013-2015", priority = "", years = "2013-2015", min_locations = 3L, sexes = "Both;Male;Female", min_ages = 5L,
                     causes = "Ischaemic heart disease;Tracheal, bronchus, and lung cancer", measures = "Deaths", metrics = "Number", reis = "")
  fwrite(spec, file.path(td, "spec_syn.csv"))
  spec[, `:=`(query_id = "syn_a", year = "2013, 2014, 2015", years = "2013,2014,2015")]; fwrite(spec, file.path(td, "spec_syn_a.csv"))
  saveRDS(tr, file.path(td, "truth.rds"))                            # 真值只供自测比对（本脚本自己生成）
  cat("synthetic files built under", td, "|", nrow(tr), "rows\n")
}
if (stage == "build") quit(save = "no")

# ---- 逐个格式读取并与真值比较（先排序；只有名称的格式不含 ID，比较时去掉 ID 列） ----
tr <- readRDS(file.path(td, "truth.rds")); n_syn <- nrow(tr)
std_cols <- c("measure", "metric", "location_id", "location", "year", "sex_id", "sex", "age_id", "age", "cause_id", "cause", "value", "lower", "upper")
truth <- tr[, `:=`(measure = "Deaths", metric = "Number")]
cmp <- function(d) {
  idc <- c("location_id", "sex_id", "age_id", "cause_id")
  keep <- if (all(is.na(d$location_id))) setdiff(std_cols, idc) else std_cols
  a <- as.data.frame(setorderv(copy(d[, keep, with = FALSE]), keep)); b <- as.data.frame(setorderv(copy(truth[, keep, with = FALSE]), keep))
  ae <- all.equal(a, b, tolerance = 0, check.attributes = FALSE)
  list(rows = nrow(d), same = isTRUE(ae), msg = if (isTRUE(ae)) "" else paste(ae, collapse = " / "))
}
xw <- fread("data_meta/province_crosswalk.csv", encoding = "UTF-8"); spec <- fread(file.path(td, "spec_syn.csv"), encoding = "UTF-8")
res <- list()
for (d in c("a_new_split", "b_snake_zip", "c_valtype_long", "d_names_only")) {
  rd <- gbd_read_all(file.path(td, d)); rep <- gbd_check(rd$data, spec[query_id == "syn"], xw)
  cm <- cmp(rep$data)
  res[[d]] <- list(rows = cm$rows, same = cm$same, pass = gbd_pass(rep), dup = rep$n_duplicates,
                   note = sprintf("duplicates removed: %s | sex additivity compared %s, mismatches: %s | age additivity compared %s, mismatches: %s | sex_std values: %s | %s",
                                  format(rep$n_duplicates, big.mark = ","),
                                  if (is.null(rep$sex_additivity)) "n/a" else format(rep$sex_additivity$n_compared, big.mark = ","), if (is.null(rep$sex_additivity)) "n/a" else rep$sex_additivity$n_mismatch,
                                  if (is.null(rep$age_additivity)) "n/a" else format(rep$age_additivity$n_compared, big.mark = ","), if (is.null(rep$age_additivity)) "n/a" else rep$age_additivity$n_mismatch,
                                  paste(sort(unique(rep$data$sex_std)), collapse = ","), cm$msg))
  lines <- gbd_report_lines(rep, rd$used, rd$columns_raw)
  cat(sprintf("\n---- %s ----\n%s\n", d, paste(lines, collapse = "\n")))
}
rd <- gbd_read_all(file.path(td, "e_bad")); rep <- gbd_check(rd$data, spec[query_id == "syn"], xw)   # E：错误应被检出
res$e_bad <- list(rows = nrow(rep$data), same = FALSE, pass = gbd_pass(rep),
                  note = sprintf("duplicates %d | value outside UI %d | NA value %d | grid missing %d | sex additivity mismatches %s",
                                 rep$n_duplicates, rep$n_ui_order_violations, rep$n_na_value, rep$grid_missing, if (is.null(rep$sex_additivity)) "n/a" else rep$sex_additivity$n_mismatch))
cat(sprintf("\n---- e_bad ----\n%s\n", paste(gbd_report_lines(rep)[grepl("rows:|NA values|UI present|check|spec: full|VERDICT", gbd_report_lines(rep))], collapse = "\n")))

# ---- 规格文件 years 字段的年份清单形式：清单齐全应无缺年；清单里多写一个 2016 应被报出 ----
sp_l <- fread(file.path(td, "spec_syn_a.csv"), encoding = "UTF-8"); d_a <- gbd_read_all(file.path(td, "a_new_split"))$data
yr_list <- gbd_check(d_a, sp_l, xw)$spec_years_missing
yr_miss <- gbd_check(d_a, copy(sp_l)[, years := "2013,2014,2016"], xw)$spec_years_missing
list_form_ok <- length(yr_list) == 0 && identical(as.integer(yr_miss), 2016L)

# ---- 命令行入口端到端测试：命令行写出的规范表再读一遍，应与真值一致且校验通过 ----
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
st <- system2(rscript, c(shQuote(file.path(dirname(normalizePath(.f)), "20_gbd_load.R")), shQuote(file.path(td, "a_new_split")), "syn_a", shQuote(file.path(td, "spec_syn_a.csv")), shQuote(file.path(td, "out"))),
              stdout = TRUE, stderr = TRUE)
st_status <- attr(st, "status"); if (is.null(st_status)) st_status <- 0L
cat(sprintf("\n---- CLI end-to-end (exit %s) ----\n%s\n", st_status, paste(tail(st, 1), collapse = "\n")))
cli_ok <- identical(as.integer(st_status), 0L) && all(file.exists(file.path(td, "out", c("syn_a.csv", "syn_a_report.txt", "syn_a_manifest.csv")))) &&
  isTRUE(cmp(fread(file.path(td, "out", "syn_a.csv"), encoding = "UTF-8"))$same) &&
  identical(unname(gbd_pass(gbd_check(fread(file.path(td, "out", "syn_a.csv"), encoding = "UTF-8"), sp_l, xw))), TRUE)

tab <- rbindlist(lapply(names(res), function(n) data.table(case = n, rows = res[[n]]$rows, matches_truth = res[[n]]$same, verdict_PASS = res[[n]]$pass)))
cat("\n==== summary ====\n"); print(tab)
cat("\nnotes:\n"); for (n in names(res)) cat(sprintf("  %s: %s\n", n, res[[n]]$note))
cat(sprintf("  years written as a list in the specification: %s\n", if (list_form_ok) "OK" else "FAILED"))
# B 目录里故意同时放着散的 csv 和含同一文件的 zip：模拟“下载了 zip 又解压到同一文件夹”，读取应正确、重复应被全部标出（判定不通过是预期结果）
clean <- c("a_new_split", "c_valtype_long", "d_names_only")
add_ok <- function(r) isTRUE(r$sex_additivity$n_compared > 0) && isTRUE(r$sex_additivity$n_mismatch == 0) && isTRUE(r$age_additivity$n_compared > 0) && isTRUE(r$age_additivity$n_mismatch == 0)
reps <- lapply(c("a_new_split", "b_snake_zip", "c_valtype_long"), function(d) gbd_check(gbd_read_all(file.path(td, d))$data, spec[query_id == "syn"], xw))   # D 没有编号，年龄加总无从核对
ok <- all(vapply(res[clean], function(r) isTRUE(r$same) && isTRUE(r$pass) && r$rows == n_syn, TRUE)) && all(vapply(reps, add_ok, TRUE)) &&
  isTRUE(res$b_snake_zip$same) && res$b_snake_zip$rows == n_syn && identical(unname(res$b_snake_zip$dup), as.integer(n_syn)) && identical(unname(res$b_snake_zip$pass), FALSE) &&
  identical(unname(res$e_bad$pass), FALSE) && rep$n_duplicates == 1 && rep$n_ui_order_violations == 1 && rep$n_na_value == 1 && identical(unname(rep$grid_missing), 1L) &&
  list_form_ok && cli_ok
cat(sprintf("\nSELFTEST %s\n", if (ok) "OK" else "FAILED"))
