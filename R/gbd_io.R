# gbd_io.R —— GBD Results Tool 导出文件的读取与校验函数（被 20_gbd_load.R 与 20a_gbd_load_selftest.R 共用）
# 原则：原始导出文件只读、不改名；每个查询的文件放在各自目录里，路径通过参数传入，脚本不进入该目录运行。
#       不假设导出版本：列名可能是 Id 式（MeasureId）或 snake_case 式（measure_id）；年份可能是单独一列，
#       也可能放在 ParamType = "Year" 的 Param 列里；不确定区间可能是 Lower/Upper 两列，也可能按 ValType 分行。

suppressPackageStartupMessages(library(data.table))

gbd_norm <- function(x) gsub("[^a-z0-9]", "", tolower(trimws(as.character(x))))
gbd_num <- function(x) suppressWarnings(as.numeric(x))
gbd_int <- function(x) suppressWarnings(as.integer(round(as.numeric(x))))
STD_COLS <- c("measure_id", "metric_id", "location_id", "sex_id", "age_id", "cause_id", "rei_id")
ID_SOURCES <- list(measure_id = "measureid", metric_id = "metricid", location_id = "locationid", sex_id = "sexid",
                   age_id = c("ageid", "agegroupid"), cause_id = "causeid", rei_id = c("reiid", "riskid"))

# 按候选名取列；取不到时返回 NULL（allow_missing）或报错并列出实际列名
gbd_pick <- function(x, cands, what, allow_missing = FALSE) {
  hit <- intersect(cands, names(x))
  if (!length(hit)) {
    if (allow_missing) return(NULL)
    stop(sprintf("cannot find a column for '%s' (expected one of: %s); columns present: %s", what, paste(cands, collapse = ", "),
                 paste(names(x), collapse = ", ")), call. = FALSE)
  }
  x[[hit[1]]]
}
gbd_has <- function(x, cand) any(cand %in% names(x))

# 列出目录里的导出文件：csv 直接读；zip 不在原目录解压，而是逐个成员读入
gbd_list_files <- function(dir, pattern = "[.](csv|zip)$") {
  f <- list.files(dir, pattern = pattern, full.names = TRUE, ignore.case = TRUE, recursive = TRUE)
  if (!length(f)) stop(sprintf("no .csv/.zip files in %s", dir), call. = FALSE)
  out <- list()
  for (p in f) {
    if (grepl("[.]zip$", p, ignore.case = TRUE)) {
      m <- utils::unzip(p, list = TRUE)$Name
      m <- m[grepl("[.]csv$", m, ignore.case = TRUE)]
      if (length(m)) out[[length(out) + 1]] <- data.table(path = p, member = m, kind = "zip")
    } else out[[length(out) + 1]] <- data.table(path = p, member = NA_character_, kind = "csv")
  }
  if (!length(out)) stop(sprintf("no csv members found under %s", dir), call. = FALSE)
  rbindlist(out)
}

# 把任意版本的导出表规范为统一的列
gbd_standardise <- function(x, src) {
  x <- as.data.table(x); setnames(x, gbd_norm(names(x))); n <- nrow(x)
  get <- function(cands, what, miss = FALSE) gbd_pick(x, cands, what, allow_missing = miss)
  grab <- function(cands, what, fun = identity) { v <- get(cands, what, TRUE); if (is.null(v)) rep(NA, n) else fun(v) }
  grab_chr <- function(cands, what) { v <- as.character(grab(cands, what)); v[!is.na(v) & !nzchar(trimws(v))] <- NA_character_; v }   # 文本列：空串按缺省处理
  vt <- get(c("valtype", "valuetype"), "val type", TRUE)
  split_ui <- !is.null(vt) && any(grepl("lower|upper", vt, ignore.case = TRUE))
  out <- data.table(
    measure = grab_chr(c("measurename", "measure"), "measure name"),
    metric = grab_chr(c("metricname", "metric"), "metric name"),
    location = grab_chr(c("locationname", "location"), "location name"),
    sex = grab_chr(c("sexname", "sex"), "sex name"),
    age = grab_chr(c("agename", "agegroup", "age"), "age name"),
    cause = grab_chr(c("causename", "cause"), "cause name"),
    rei = grab_chr(c("reiname", "riskname", "rei", "risk"), "rei name"),
    value = grab(c("value", "val", "mean"), "value", gbd_num))
  # 年份：独立列优先；否则看 ParamType 是否为 Year；否则 Param 本身就是年份
  yr <- get(c("yearid", "year"), "year id", TRUE)
  if (is.null(yr)) {
    pt <- get(c("paramtype", "parametertype"), "param type", TRUE); pa <- get(c("param", "parametervalue"), "param", TRUE)
    if (is.null(pa)) stop("cannot find a year column (year_id / year / param)", call. = FALSE)
    if (!is.null(pt) && any(grepl("year", pt, ignore.case = TRUE))) {
      keep <- !is.na(pt) & grepl("year", pt, ignore.case = TRUE)
      out <- out[keep]; pa <- pa[keep]
    }
    yr <- pa
  }
  out[, year := gbd_int(yr)]
  out[, (names(ID_SOURCES)) := lapply(ID_SOURCES, function(cands) { v <- get(cands, "", TRUE); if (is.null(v)) NA_integer_ else gbd_int(v) })]
  # 不确定区间：列式，或按 ValType 分行（mean / lower / upper）
  lo <- get(c("lower", "lowerui", "lowerbound"), "lower", TRUE); up <- get(c("upper", "upperui", "upperbound"), "upper", TRUE)
  out[, `:=`(lower = if (is.null(lo)) NA_real_ else gbd_num(lo), upper = if (is.null(up)) NA_real_ else gbd_num(up))]
  if (split_ui) {
    out[, valtype := gbd_norm(vt)]
    w <- dcast(out[, c(setdiff(names(out), c("value", "lower", "upper", "valtype")), "valtype", "value"), with = FALSE], ... ~ valtype, value.var = "value")
    setnames(w, c("mean", "lower", "upper"), c("value", "lower", "upper"), skip_absent = TRUE)
    for (cc in c("lower", "upper")) if (!gbd_has(w, cc)) set(w, j = cc, value = NA_real_)
    out <- w
  }
  out[, `:=`(source_file = src[1], source_member = src[2])]
  setcolorder(out, c("measure", "metric", "location_id", "location", "year", "sex_id", "sex", "age_id", "age", "cause_id", "cause",
                     "rei_id", "rei", "value", "lower", "upper", "measure_id", "metric_id", "source_file", "source_member"))
  out[]
}

gbd_read_all <- function(dir) {
  fl <- gbd_list_files(dir); res <- list(); used <- character(0); cols_raw <- character(0)
  for (i in seq_len(nrow(fl))) {
    p <- fl$path[i]; m <- fl$member[i]
    if (is.na(m)) x <- fread(p, colClasses = "character", encoding = "UTF-8", showProgress = FALSE)
    else {
      td <- tempfile("gbd_unzip_"); dir.create(td)
      utils::unzip(p, files = m, exdir = td); x <- fread(file.path(td, m), colClasses = "character", encoding = "UTF-8", showProgress = FALSE)
      unlink(td, recursive = TRUE)
    }
    res[[i]] <- gbd_standardise(x, c(basename(p), m)); cols_raw <- union(cols_raw, names(x))
    used <- c(used, sprintf("%s%s  %s rows  columns: %s", basename(p), if (is.na(m)) "" else paste0(" :: ", m), format(nrow(x), big.mark = ","), paste(names(x), collapse = "|")))
  }
  list(data = rbindlist(res, fill = TRUE), files = fl, used = used, columns_raw = cols_raw)
}

gbd_key <- function() c("measure", "metric", "location", "year", "sex", "age", "cause", "rei")

# 加总核对：一行口径（如 Both）是否等于若干行之和（如 Male + Female）
gbd_additivity <- function(d, by_cols, sel_sum, sel_total, label, tol = 1e-6) {
  s <- d[sel_sum, .(s = sum(value)), by = by_cols]
  t <- d[sel_total & !is.na(value), .(t = value[1]), by = by_cols]
  m <- t[s, on = by_cols, nomatch = NULL][, rel := (t - s) / s]
  bad <- m[abs(rel) > tol]
  list(label = label, n_compared = nrow(m), n_mismatch = nrow(bad), max_abs_rel = if (nrow(m)) max(abs(m$rel), na.rm = TRUE) else NA_real_,
       examples = if (nrow(bad)) bad[order(-abs(rel))][1:3] else NULL)
}

# 年龄加总核对：按“互斥分区”求和后对照 All ages(22)。只比较分区成员齐全的 by-格子，
# 因为 (a) 本工具把婴儿期拆成 388(1-5月)/389(6-11月)/238(12-23月)/34(2-4岁)，经典 id 4（28-364天）不出现在导出里，
# (b) 5(1-4岁) 与 238+34 互相重叠，同一分区内只能用其中一套。
AGE_PARTITIONS <- list(
  P1 = c(2L, 3L, 4L, 5L, 6:21),                          # 经典拆分（含 post-neonatal 4）
  P2 = c(2L, 3L, 388L, 389L, 238L, 34L, 6:21)            # 本工具实际使用的婴儿替代拆分
)
gbd_age_additivity <- function(d, by_cols, parts, total_id = 22L, tol = 1e-6) {
  dp <- d[age_id %in% parts & !is.na(value)]
  cnt <- dp[, .(n_present = uniqueN(age_id)), by = by_cols]
  s <- dp[, .(s = sum(value)), by = by_cols]
  t <- d[age_id == total_id & !is.na(value), .(t = value[1]), by = by_cols]
  m <- cnt[s, on = by_cols, nomatch = NULL][t, on = by_cols, nomatch = NULL]
  m <- m[n_present == length(parts)]                        # 只比成员齐全的格子；不齐全的多半是病因不适用某年龄段
  m[, rel := (t - s) / s]
  bad <- m[abs(rel) > tol]
  list(label = sprintf("All Ages (%d) = sum of %s", total_id, paste(parts, collapse = "+")),
       n_compared = nrow(m), n_mismatch = nrow(bad), max_abs_rel = if (nrow(m)) max(abs(m$rel), na.rm = TRUE) else NA_real_,
       examples = if (nrow(bad)) bad[order(-abs(rel))][1:3] else NULL)
}

# 校验：重复、缺值、区间顺序、Both = Male + Female、年龄组加总、各维度取值、相对规格的完整性
# 返回 list：各项统计 + data（去重并带 sex_std / age_std 的规范表）
gbd_check <- function(d, spec_row = NULL, xw = NULL) {
  rep <- list(); k <- gbd_key()
  rep$n_rows_raw <- nrow(d)
  rep$columns_unused <- setdiff(names(d), c(STD_COLS, k, "value", "lower", "upper", "source_file", "source_member"))
  dup <- duplicated(d, by = k)
  rep$n_duplicates <- sum(dup); rep$dup_examples <- if (any(dup)) d[dup, utils::head(.SD, 5), by = k] else NULL
  d <- d[!dup]
  rep$n_rows <- nrow(d)
  rep$n_na_value <- sum(is.na(d$value)); rep$n_nonfinite_value <- sum(!is.finite(d$value) & !is.na(d$value))
  rep$n_negative_value <- sum(d$value < 0, na.rm = TRUE)
  rep$ui_present <- !all(is.na(d$lower) & is.na(d$upper))
  rep$n_ui_missing <- sum(is.na(d$lower) | is.na(d$upper))
  rep$n_ui_order_violations <- sum(d$value < d$lower | d$value > d$upper, na.rm = TRUE)
  rep$measure_values <- sort(unique(d$measure)); rep$metric_values <- sort(unique(d$metric)); rep$rei_values <- sort(unique(d$rei))
  rep$cause_values <- unique(d[, .(cause_id, cause)])[order(cause_id, cause)]
  rep$age_values <- unique(d[, .(age_id, age)])[order(age_id, age)]
  rep$sex_values <- unique(d[, .(sex_id, sex)])[order(sex_id, sex)]
  rep$year_range <- range(d$year, na.rm = TRUE); rep$n_years <- uniqueN(d$year)
  rep$locations <- sort(unique(d$location)); rep$n_locations <- length(rep$locations)
  # 与项目省份表的名称匹配（GBD 的稳定 location_id 在拿到真实文件后写入对照表）
  rep$locations_mainland_matched <- character(0); rep$locations_not_in_crosswalk <- rep$locations; rep$provinces_missing <- character(0)
  if (!is.null(xw)) {
    hit <- gbd_norm(rep$locations) %in% gbd_norm(xw$name_en_acag)
    rep$locations_mainland_matched <- rep$locations[hit]; rep$locations_not_in_crosswalk <- rep$locations[!hit]
    rep$provinces_missing <- xw[!gbd_norm(name_en_acag) %in% gbd_norm(rep$locations)]$name_cn
  }
  # 标准化标签（按 ID 优先，其次按名称）
  nm_s <- gbd_norm(d$sex)                                   # 名称只作 ID 缺失时的后备
  d[, `:=`(sex_name_std = fifelse(grepl("^both", nm_s), "B", fifelse(grepl("^female", nm_s), "F", fifelse(grepl("^male", nm_s), "M", NA_character_))),
           sex_std = c(`1` = "M", `2` = "F", `3` = "B")[as.character(sex_id)])]
  d[is.na(sex_std), sex_std := sex_name_std]
  d[, `:=`(sex_name_std = NULL, age_std = !is.na(age_id) & age_id >= 2L & age_id <= 21L)]   # 本工具的互斥年龄分区是 id 2–21（各年龄组之和 = All ages(22)）
  num <- !is.na(d$metric) & gbd_norm(d$metric) %in% c("number", "num")
  if (any(d$sex_std == "B", na.rm = TRUE) && any(d$sex_std %in% c("M", "F")) && any(num)) {
    dn <- d[num]; ss <- dn$sex_std
    rep$sex_additivity <- gbd_additivity(dn, setdiff(k, "sex"), ss %in% c("M", "F"), ss == "B", "Both = Male + Female (Number metric)")
  }
  if (any(d$age_std) && any(d$age_id == 22L, na.rm = TRUE) && any(num)) {
    dn <- d[num]
    k_age <- setdiff(k, "age")
    cand <- lapply(AGE_PARTITIONS, function(p) gbd_age_additivity(dn, k_age, p))
    best <- cand[[which.max(vapply(cand, function(a) a$n_compared, 0L))]]   # 用能比较最多格子的分区
    alt <- vapply(cand[setdiff(names(cand), names(cand)[which.max(vapply(cand, function(a) a$n_compared, 0L))])],
                  function(a) sprintf("%s compared %s cells", a$label, format(a$n_compared, big.mark = ",")), "")
    best$alternatives_tried <- alt
    rep$age_additivity <- best
  }
  rep$data <- d
  # 相对规格的完整性
  if (!is.null(spec_row)) {
    sp <- as.list(spec_row); sp$rei_values <- NULL
    split_field <- function(v) { v <- if (is.na(v)) "" else v; z <- gbd_norm(strsplit(v, ";")[[1]]); z[nzchar(z)] }
    # years 字段：区间（"1990-2023"），或逗号分隔的年份清单（只导出若干年份的查询）
    yv <- trimws(strsplit(if (is.na(sp$years)) "" else sp$years, ",")[[1]])
    yr_want <- if (length(yv) > 1) as.integer(yv) else { yr <- as.integer(strsplit(yv, "-")[[1]]); seq(yr[1], yr[2]) }
    rep$spec_years_missing <- setdiff(yr_want, d$year)
    rep$spec_sex_missing <- setdiff(split_field(sp$sexes), gbd_norm(d$sex))
    rep$spec_n_ages <- uniqueN(d$age); rep$spec_min_ages <- as.integer(sp$min_ages)
    rep$spec_min_locations <- as.integer(sp$min_locations)
    rep$spec_causes_missing <- setdiff(split_field(sp$causes), gbd_norm(d$cause))
    rep$spec_measure_missing <- setdiff(split_field(sp$measures), gbd_norm(rep$measure_values))
    rep$spec_metric_missing <- setdiff(split_field(sp$metrics), gbd_norm(rep$metric_values))
    rep$spec_rei_missing <- setdiff(split_field(sp$reis), gbd_norm(rep$rei_values))
    grid <- do.call(CJ, setNames(lapply(k, function(cc) unique(d[[cc]])), k))
    rep$grid_size <- nrow(grid); rep$grid_missing <- NA_integer_; rep$grid_missing_lines <- character(0)
    if (nrow(grid) <= 5e6) {
      miss <- grid[!unique(d[, c(k, "value"), with = FALSE]), on = k]
      rep$grid_missing <- nrow(miss)
      rep$grid_missing_lines <- unlist(lapply(k, function(cc) { z <- miss[, .N, by = cc][order(-N)]; sprintf("  missing by %s: %s", cc, paste(sprintf("%s (%s)", z[[cc]], format(z$N, big.mark = ",")), collapse = "; ")) }))
    }
  }
  rep
}

gbd_fmt_table <- function(x) paste(c(capture.output(print(x, nrows = 80)), ""), collapse = "\n")
gbd_pass <- function(rep) {
  none <- function(v) length(v) == 0
  basic <- rep$n_duplicates == 0 && rep$n_na_value == 0 && rep$n_nonfinite_value == 0 && rep$n_ui_order_violations == 0 &&
    (is.null(rep$sex_additivity) || rep$sex_additivity$n_mismatch == 0) && (is.null(rep$age_additivity) || rep$age_additivity$n_mismatch == 0)
  if (is.null(rep$spec_years_missing)) return(basic)
  basic && none(rep$spec_years_missing) && none(rep$spec_sex_missing) && none(rep$spec_causes_missing) && none(rep$spec_measure_missing) &&
    none(rep$spec_metric_missing) && none(rep$spec_rei_missing) && rep$spec_n_ages >= rep$spec_min_ages &&
    rep$n_locations >= rep$spec_min_locations && isTRUE(rep$grid_missing == 0)
}

# 生成可读报告（字符向量）
gbd_report_lines <- function(rep, used = NULL, columns_raw = NULL) {
  f <- function(x) paste(format(x, big.mark = ","), collapse = ", ")
  cv <- function(v) if (length(v)) paste(v, collapse = ", ") else "none"
  ad <- function(a) if (is.null(a)) "not applicable" else sprintf("%s: compared %s cells, mismatches %s, max |rel diff| %.1e", a$label, f(a$n_compared), f(a$n_mismatch), a$max_abs_rel)
  passed <- gbd_pass(rep)
  c(sprintf("rows: %s (duplicates removed: %s; raw: %s)", f(rep$n_rows), f(rep$n_duplicates), f(rep$n_rows_raw)),
    sprintf("NA values: %s | non-finite: %s | negative: %s", f(rep$n_na_value), f(rep$n_nonfinite_value), f(rep$n_negative_value)),
    sprintf("UI present: %s | rows missing lower/upper: %s | value outside [lower, upper]: %s", rep$ui_present, f(rep$n_ui_missing), f(rep$n_ui_order_violations)),
    sprintf("unused columns: %s", cv(rep$columns_unused)),
    if (!is.null(rep$dup_examples)) paste0("duplicate examples:\n", gbd_fmt_table(rep$dup_examples)),
    sprintf("measures: %s", paste(rep$measure_values, collapse = " | ")),
    sprintf("metrics: %s", paste(rep$metric_values, collapse = " | ")),
    sprintf("risks (REI): %s", cv(rep$rei_values)),
    paste0("causes:\n", gbd_fmt_table(rep$cause_values)),
    paste0("ages (", nrow(rep$age_values), "):\n", gbd_fmt_table(rep$age_values)),
    paste0("sexes:\n", gbd_fmt_table(rep$sex_values)),
    sprintf("years: %s-%s (%s distinct)", rep$year_range[1], rep$year_range[2], f(rep$n_years)),
    sprintf("locations (%s): %s", f(rep$n_locations), cv(rep$locations)),
    sprintf("  matched to mainland crosswalk: %s", f(length(rep$locations_mainland_matched))),
    sprintf("  not in crosswalk (expected only China, Taiwan, Hong Kong, Macao): %s", cv(rep$locations_not_in_crosswalk)),
    sprintf("  mainland provinces missing: %s", cv(rep$provinces_missing)),
    paste("check", ad(rep$sex_additivity)), paste("check", ad(rep$age_additivity)),
    if (!is.null(rep$spec_years_missing)) c(
      sprintf("spec: years missing: %s | sexes missing: %s | age labels %s (min %s) | locations %s (min %s)", cv(rep$spec_years_missing), cv(rep$spec_sex_missing),
              f(rep$spec_n_ages), f(rep$spec_min_ages), f(rep$n_locations), f(rep$spec_min_locations)),
      sprintf("spec: causes missing: %s | measures: %s | metrics: %s | risks: %s", cv(rep$spec_causes_missing), cv(rep$spec_measure_missing), cv(rep$spec_metric_missing), cv(rep$spec_rei_missing)),
      sprintf("spec: full grid of observed levels = %s cells; missing: %s", f(rep$grid_size), if (is.na(rep$grid_missing)) "not checked (grid too large)" else f(rep$grid_missing)),
      rep$grid_missing_lines),
    if (!is.null(used)) c("source files:", paste("  ", used)),
    if (!is.null(columns_raw)) sprintf("raw columns seen: %s", paste(columns_raw, collapse = "|")),
    sprintf("VERDICT: %s", if (gbd_pass(rep)) "PASS" else "CHECK NEEDED (see items above)"))
}
