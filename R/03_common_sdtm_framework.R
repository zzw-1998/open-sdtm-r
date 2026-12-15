# OpenSDTM-R metadata-driven SDTMIG 3.4 / SDTM 2.0 transformation layer.
# Structural authority is metadata/Virtual_SDTM_Spec.xlsx. No absolute paths.

if (!exists("get_project_root", mode = "function")) {
  starts <- character(0)
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (length(file_args)) {
    starts <- c(starts, dirname(sub("^--file=", "", file_args[[1L]])))
  }
  nframe <- sys.nframe()
  if (nframe > 0L) {
    for (i in seq_len(nframe)) {
      fr <- sys.frame(i)
      if (!exists("ofile", envir = fr, inherits = FALSE)) {
        next
      }
      of <- get("ofile", envir = fr, inherits = FALSE)
      if (is.character(of) && length(of) == 1L && !is.na(of) && nzchar(of)) {
        starts <- c(starts, dirname(of))
      }
    }
  }
  starts <- c(starts, getwd())
  sourced <- FALSE
  for (start in unique(starts)) {
    cur <- normalizePath(start, winslash = "/", mustWork = FALSE)
    for (step in seq_len(12L)) {
      cand <- file.path(cur, "R", "00_utils.R")
      if (file.exists(cand)) {
        source(cand, encoding = "UTF-8")
        sourced <- TRUE
        break
      }
      parent <- dirname(cur)
      if (identical(parent, cur)) {
        break
      }
      cur <- parent
    }
    if (sourced) {
      break
    }
  }
  if (!sourced) {
    stop("Cannot source R/00_utils.R.")
  }
}

STUDY_ID_VALUE <- "OPEN-SDTM-001"
RAW_TABLE_NAMES <- c(
  "DM_raw", "SV_raw", "SE_raw", "DS_raw", "IE_raw", "EC_raw",
  "AE_raw", "CM_raw", "MH_raw", "SU_raw", "VS_raw", "EG_raw", "LB_raw", "PE_raw"
)
SUPP_COLUMNS <- c(
  "STUDYID", "RDOMAIN", "USUBJID", "IDVAR", "IDVARVAL",
  "QNAM", "QLABEL", "QVAL", "QORIG", "QEVAL"
)
ISSUE_COLUMNS <- c(
  "Check_ID", "Domain", "Variable", "USUBJID", "Record_Key",
  "Source_Value", "Target_Value", "Message"
)
SDTM_DATASETS <- c(
  "TA", "TE", "TV", "TI", "TS",
  "DM", "SV", "SE", "DS", "IE", "EC", "EX", "AE", "CM", "MH", "SU", "VS", "EG", "LB", "PE",
  "SUPPDM", "SUPPEC", "SUPPEX", "SUPPAE", "SUPPCM", "SUPPMH", "SUPPEG", "SUPPLB", "SUPPPE"
)
SDTM_MAIN_DATASETS <- SDTM_DATASETS[!startsWith(SDTM_DATASETS, "SUPP")]
SDTM_SUPP_DATASETS <- SDTM_DATASETS[startsWith(SDTM_DATASETS, "SUPP")]

blank_chr <- function(x) {
  if (is.null(x)) {
    return(character(0))
  }
  if (inherits(x, "Date")) {
    out <- format(x, "%Y-%m-%d")
    out[is.na(x)] <- ""
    return(out)
  }
  if (inherits(x, "POSIXt")) {
    out <- format(x, "%Y-%m-%dT%H:%M:%S")
    out[is.na(x)] <- ""
    return(out)
  }
  if (is.numeric(x)) {
    out <- rep("", length(x))
    ok <- !is.na(x) & is.finite(x)
    if (any(ok)) {
      num <- x[ok]
      whole <- abs(num - round(num)) < 1e-8
      txt <- character(sum(ok))
      if (any(whole)) {
        txt[whole] <- sprintf("%.0f", num[whole])
      }
      if (any(!whole)) {
        txt[!whole] <- format(num[!whole], scientific = FALSE, trim = TRUE)
      }
      out[ok] <- txt
    }
    return(out)
  }
  out <- as.character(x)
  out[is.na(out)] <- ""
  trimws(out)
}

as_sdtm_df <- function(columns) {
  n <- if (length(columns)) lengths(columns)[[1L]] else 0L
  if (length(columns) && any(lengths(columns) != n)) {
    stop("Column lengths differ while building a data.frame.")
  }
  df <- as.data.frame(columns, optional = TRUE, stringsAsFactors = FALSE)
  rownames(df) <- NULL
  df
}

empty_issue_frame <- function() {
  stats::setNames(
    data.frame(
      matrix(character(0), nrow = 0L, ncol = length(ISSUE_COLUMNS)),
      stringsAsFactors = FALSE
    ),
    ISSUE_COLUMNS
  )
}

new_issue_log <- function() {
  env <- new.env(parent = emptyenv())
  env$rows <- list()
  env
}

add_issues <- function(log, issues) {
  if (is.null(log) || is.null(issues) || !nrow(issues)) {
    return(invisible(log))
  }
  missing <- setdiff(ISSUE_COLUMNS, names(issues))
  if (length(missing)) {
    stop("Issue frame is missing: ", paste(missing, collapse = ", "))
  }
  keep <- issues[, ISSUE_COLUMNS, drop = FALSE]
  for (col in ISSUE_COLUMNS) {
    keep[[col]] <- blank_chr(keep[[col]])
  }
  log$rows[[length(log$rows) + 1L]] <- keep
  invisible(log)
}

bind_issues <- function(log) {
  if (is.null(log) || !length(log$rows)) {
    return(empty_issue_frame())
  }
  out <- do.call(rbind, log$rows)
  rownames(out) <- NULL
  ord <- do.call(order, c(out[ISSUE_COLUMNS], list(method = "radix", na.last = TRUE)))
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

read_metadata_sheet <- function(path, sheet) {
  sheets <- openxlsx::getSheetNames(path)
  if (!sheet %in% sheets) {
    stop("Workbook ", basename(path), " has no sheet ", sheet, ".")
  }
  df <- openxlsx::read.xlsx(
    path,
    sheet = sheet,
    colNames = TRUE,
    detectDates = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE,
    check.names = FALSE
  )
  df <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  if (!ncol(df)) {
    stop("Sheet ", sheet, " in ", basename(path), " has no columns.")
  }
  for (col in names(df)) {
    df[[col]] <- blank_chr(df[[col]])
  }
  rownames(df) <- NULL
  df
}

restore_spec_numbers <- function(spec) {
  for (col in c("Length", "Order", "Sort_Order")) {
    if (!col %in% names(spec)) {
      stop("Master_Spec is missing column ", col, ".")
    }
    spec[[col]] <- suppressWarnings(as.numeric(spec[[col]]))
  }
  spec
}

restore_visit_numbers <- function(visits) {
  for (col in c("VISITNUM", "VISITDY", "Window_Low", "Window_High")) {
    if (col %in% names(visits)) {
      visits[[col]] <- suppressWarnings(as.numeric(visits[[col]]))
    }
  }
  visits
}

load_virtual_metadata <- function(root = get_project_root()) {
  meta_dir <- file.path(root, "metadata")
  paths <- c(
    spec = file.path(meta_dir, "Virtual_SDTM_Spec.xlsx"),
    codelist = file.path(meta_dir, "Project_Codelist.xlsx"),
    tests = file.path(meta_dir, "Finding_Test_Map.xlsx"),
    visits = file.path(meta_dir, "Visit_Epoch_Map.xlsx"),
    rules = file.path(meta_dir, "Domain_Rules.xlsx")
  )
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop("Metadata workbook not found: ", paste(basename(missing), collapse = ", "))
  }
  spec <- restore_spec_numbers(read_metadata_sheet(paths[["spec"]], "Master_Spec"))
  list(
    master_spec = spec,
    dataset_summary = read_metadata_sheet(paths[["spec"]], "Dataset_Summary"),
    study_overview = read_metadata_sheet(paths[["spec"]], "Study_Overview"),
    codelist = read_metadata_sheet(paths[["codelist"]], "Codelist"),
    finding_test_map = read_metadata_sheet(paths[["tests"]], "Finding_Test_Map"),
    visit_epoch_map = restore_visit_numbers(read_metadata_sheet(paths[["visits"]], "Visit_Epoch_Map")),
    domain_rules = read_metadata_sheet(paths[["rules"]], "Domain_Rules"),
    supp_definitions = read_metadata_sheet(paths[["rules"]], "SUPP_Definitions")
  )
}

charify_frame <- function(df) {
  df <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  for (col in names(df)) {
    df[[col]] <- blank_chr(df[[col]])
  }
  rownames(df) <- NULL
  df
}

read_raw_table_file <- function(csv_path, xlsx_path) {
  if (file.exists(csv_path)) {
    df <- utils::read.csv(
      csv_path,
      colClasses = "character",
      stringsAsFactors = FALSE,
      na.strings = character(0),
      check.names = FALSE,
      fileEncoding = "UTF-8",
      comment.char = ""
    )
    return(charify_frame(df))
  }
  if (file.exists(xlsx_path)) {
    df <- openxlsx::read.xlsx(
      xlsx_path,
      sheet = 1L,
      colNames = TRUE,
      detectDates = FALSE,
      skipEmptyRows = FALSE,
      skipEmptyCols = FALSE,
      check.names = FALSE
    )
    return(charify_frame(df))
  }
  stop("Raw table not found as CSV or XLSX: ", basename(csv_path))
}

read_raw_edc_tables <- function(raw_dir) {
  if (length(raw_dir) != 1L || is.na(raw_dir) || !nzchar(raw_dir) || !dir.exists(raw_dir)) {
    stop("raw_dir must be an existing directory.")
  }
  csv_dir <- file.path(raw_dir, "csv")
  xlsx_dir <- file.path(raw_dir, "xlsx")
  csv_ready <- dir.exists(csv_dir) &&
    any(grepl("_raw\\.csv$", list.files(csv_dir), ignore.case = TRUE))
  tables <- list()
  for (name in RAW_TABLE_NAMES) {
    csv_path <- if (csv_ready) file.path(csv_dir, paste0(name, ".csv")) else ""
    xlsx_path <- file.path(xlsx_dir, paste0(name, ".xlsx"))
    if (!csv_ready) {
      csv_path <- ""
    }
    tables[[name]] <- read_raw_table_file(csv_path, xlsx_path)
  }
  orphan_path <- file.path(raw_dir, "SUPPAE_orphan_stress.csv")
  tables[["SUPPAE_orphan_stress"]] <- if (file.exists(orphan_path)) {
    charify_frame(utils::read.csv(
      orphan_path,
      colClasses = "character",
      stringsAsFactors = FALSE,
      na.strings = character(0),
      check.names = FALSE,
      fileEncoding = "UTF-8",
      comment.char = ""
    ))
  } else {
    NULL
  }
  tables
}

empty_codelist_rows <- function() {
  data.frame(
    Codelist = character(0),
    Source_Code = character(0),
    Submission_Value = character(0),
    stringsAsFactors = FALSE
  )
}

codelist_rows_for <- function(domain, variable, meta) {
  cl <- meta$codelist
  rows <- cl[cl$Domain == domain & cl$Variable == variable, , drop = FALSE]
  if (nrow(rows)) {
    return(rows)
  }
  spec <- meta$master_spec
  names_cl <- unique(spec$Codelist[spec$Dataset == domain & spec$Variable == variable])
  names_cl <- names_cl[nzchar(names_cl)]
  if (!length(names_cl)) {
    return(empty_codelist_rows())
  }
  rows <- cl[cl$Codelist %in% names_cl, , drop = FALSE]
  if (!nrow(rows)) {
    return(empty_codelist_rows())
  }
  rows[!duplicated(rows$Source_Code), , drop = FALSE]
}

recycle_key <- function(x, n, label) {
  if (is.null(x)) {
    return(rep("", n))
  }
  x <- blank_chr(x)
  if (length(x) == n) {
    return(x)
  }
  if (length(x) == 1L) {
    return(rep(x, n))
  }
  stop(label, " must be NULL, length 1, or length ", n, ".")
}

map_codelist <- function(values, domain, variable, meta, usubjid = NULL,
                         record_key = NULL, unmapped_policy = c("BLANK", "RETAIN")) {
  policy <- match.arg(unmapped_policy)
  values <- blank_chr(values)
  n <- length(values)
  usubjid <- recycle_key(usubjid, n, "usubjid")
  record_key <- recycle_key(record_key, n, "record_key")
  rows <- codelist_rows_for(domain, variable, meta)
  if (!nrow(rows)) {
    return(list(values = values, issues = empty_issue_frame()))
  }
  source <- blank_chr(rows$Source_Code)
  target <- blank_chr(rows$Submission_Value)
  hit <- match(values, source)
  mapped <- rep("", n)
  known <- !is.na(hit)
  mapped[known] <- target[hit[known]]
  # A value that is already a submission value is accepted even when it is not a source code.
  already <- !known & nzchar(values) & values %in% target
  mapped[already] <- values[already]
  bad <- nzchar(values) & !known & !already
  if (any(bad) && policy == "RETAIN") {
    mapped[bad] <- values[bad]
  }
  issues <- empty_issue_frame()
  if (any(bad)) {
    cl_name <- unique(blank_chr(rows$Codelist))
    cl_name <- cl_name[nzchar(cl_name)]
    cl_txt <- if (length(cl_name)) cl_name[[1L]] else "controlled terminology"
    issues <- data.frame(
      Check_ID = rep("CT-UNMAPPED-001", sum(bad)),
      Domain = rep(domain, sum(bad)),
      Variable = rep(variable, sum(bad)),
      USUBJID = usubjid[bad],
      Record_Key = record_key[bad],
      Source_Value = values[bad],
      Target_Value = mapped[bad],
      Message = paste0(
        "Value is not a source code or submission value in codelist ", cl_txt,
        " for ", domain, ".", variable, "."
      ),
      stringsAsFactors = FALSE
    )
  }
  list(values = mapped, issues = issues)
}

apply_codelist <- function(values, domain, variable, meta, usubjid, record_key, issues,
                           unmapped_policy = "BLANK") {
  mapped <- map_codelist(
    values = values,
    domain = domain,
    variable = variable,
    meta = meta,
    usubjid = usubjid,
    record_key = record_key,
    unmapped_policy = unmapped_policy
  )
  add_issues(issues, mapped$issues)
  mapped$values
}

map_named_codelist <- function(values, codelist_name, domain, variable, meta,
                               usubjid, record_key, issues, unmapped_policy = "BLANK") {
  # Supplemental qualifiers are not parent variables, so they are mapped by codelist name.
  pseudo <- meta
  spec <- meta$master_spec
  host <- spec[spec$Codelist == codelist_name, , drop = FALSE]
  if (!nrow(host)) {
    stop("Codelist ", codelist_name, " is not referenced by Master_Spec.")
  }
  mapped <- map_codelist(
    values = values,
    domain = host$Dataset[[1L]],
    variable = host$Variable[[1L]],
    meta = pseudo,
    usubjid = usubjid,
    record_key = record_key,
    unmapped_policy = unmapped_policy
  )
  if (nrow(mapped$issues)) {
    mapped$issues$Domain <- domain
    mapped$issues$Variable <- variable
    mapped$issues$Message <- paste0(
      "Value is not a source code or submission value in codelist ",
      codelist_name, " for ", domain, ".", variable, "."
    )
  }
  add_issues(issues, mapped$issues)
  mapped$values
}

apply_iso <- function(date_vec, time_vec = NULL, domain, variable, usubjid, record_key, issues) {
  parsed <- normalize_iso_dtc(date_vec, time_vec)
  iss <- parsed$issues
  if (nrow(iss)) {
    src <- blank_chr(iss$input_date)
    tm <- blank_chr(iss$input_time)
    both <- nzchar(src) & nzchar(tm)
    src[both] <- paste(src[both], tm[both])
    src[!nzchar(src) & nzchar(tm)] <- tm[!nzchar(src) & nzchar(tm)]
    add_issues(issues, data.frame(
      Check_ID = blank_chr(iss$code),
      Domain = domain,
      Variable = variable,
      USUBJID = recycle_key(usubjid, length(parsed$dtc), "usubjid")[iss$index],
      Record_Key = recycle_key(record_key, length(parsed$dtc), "record_key")[iss$index],
      Source_Value = src,
      Target_Value = "",
      Message = blank_chr(iss$message),
      stringsAsFactors = FALSE
    ))
  }
  parsed$dtc
}

c_locale_order <- function(df, vars) {
  if (!length(vars)) {
    return(seq_len(nrow(df)))
  }
  missing <- setdiff(vars, names(df))
  if (length(missing)) {
    stop("Cannot sort. Missing columns: ", paste(missing, collapse = ", "))
  }
  args <- lapply(vars, function(var) {
    x <- df[[var]]
    if (is.factor(x)) {
      x <- as.character(x)
    }
    if (is.character(x) || is.logical(x)) {
      x <- blank_chr(x)
    }
    x
  })
  args$na.last <- TRUE
  args$method <- "radix"
  do.call(order, args)
}

assign_deterministic_seq <- function(df, seq_var, sort_vars) {
  df <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  if (!"USUBJID" %in% names(df)) {
    stop("assign_deterministic_seq() requires USUBJID.")
  }
  n <- nrow(df)
  if (!n) {
    df[[seq_var]] <- numeric(0)
    rownames(df) <- NULL
    return(df)
  }
  df$.__seq_row <- seq_len(n)
  keys <- unique(c("USUBJID", sort_vars, ".__seq_row"))
  ord <- c_locale_order(df, keys)
  df <- df[ord, , drop = FALSE]
  df[[seq_var]] <- as.numeric(ave(seq_len(n), df$USUBJID, FUN = seq_along))
  df$.__seq_row <- NULL
  rownames(df) <- NULL
  df
}

dtc_sort_key <- function(x) {
  x <- blank_chr(x)
  key <- rep("", length(x))
  full <- grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}$", x)
  hm <- grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}$", x)
  ymd <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  ym <- grepl("^\\d{4}-\\d{2}$", x)
  year <- grepl("^\\d{4}$", x)
  key[full] <- x[full]
  key[hm] <- paste0(x[hm], ":00")
  key[ymd] <- paste0(x[ymd], "T00:00:00")
  key[ym] <- paste0(x[ym], "-01T00:00:00")
  key[year] <- paste0(x[year], "-01-01T00:00:00")
  key
}

dtc_on_or_before <- function(dtc, ref) {
  dtc <- blank_chr(dtc)
  ref <- blank_chr(ref)
  if (length(ref) == 1L && length(dtc) != 1L) {
    ref <- rep(ref, length(dtc))
  }
  ok <- nzchar(dtc) & nzchar(ref)
  out <- rep(FALSE, length(dtc))
  if (!any(ok)) {
    return(out)
  }
  left <- dtc[ok]
  right <- ref[ok]
  both_time <- grepl("T", left, fixed = TRUE) & grepl("T", right, fixed = TRUE)
  left[!both_time] <- sub("T.*$", "", left[!both_time])
  right[!both_time] <- sub("T.*$", "", right[!both_time])
  # ISO dates and zero-padded times sort in chronological byte order.
  out[ok] <- left <= right
  out
}

derive_lobxfl <- function(df, dtc_var, dm_df, testcd_var, orres_var, stat_var, out_var) {
  df <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  n <- nrow(df)
  df[[out_var]] <- rep("", n)
  if (!n) {
    rownames(df) <- NULL
    return(df)
  }
  need <- c("USUBJID", dtc_var, testcd_var, orres_var, stat_var)
  missing <- setdiff(need, names(df))
  if (length(missing)) {
    stop("derive_lobxfl() is missing columns: ", paste(missing, collapse = ", "))
  }
  if (!all(c("USUBJID", "RFXSTDTC") %in% names(dm_df))) {
    stop("dm_df must contain USUBJID and RFXSTDTC.")
  }
  ref <- blank_chr(dm_df$RFXSTDTC[match(df$USUBJID, dm_df$USUBJID)])
  dtc <- blank_chr(df[[dtc_var]])
  orres <- blank_chr(df[[orres_var]])
  stat <- toupper(blank_chr(df[[stat_var]]))
  eligible <- nzchar(ref) & nzchar(orres) & stat != "NOT DONE" & nzchar(dtc) & dtc_on_or_before(dtc, ref)
  if (!any(eligible)) {
    rownames(df) <- NULL
    return(df)
  }
  visit <- if ("VISITNUM" %in% names(df)) suppressWarnings(as.numeric(df$VISITNUM)) else rep(NA_real_, n)
  idx <- which(eligible)
  group <- paste(df$USUBJID[idx], blank_chr(df[[testcd_var]][idx]), sep = "\r")
  winners <- unlist(lapply(split(idx, group), function(rows) {
    keys <- dtc_sort_key(dtc[rows])
    vn <- visit[rows]
    vn[is.na(vn)] <- -Inf
    ord <- order(keys, vn, dtc[rows], rows, method = "radix", na.last = TRUE)
    rows[[ord[[length(ord)]]]]
  }), use.names = FALSE)
  df[[out_var]][winners] <- "Y"
  rownames(df) <- NULL
  df
}

empty_supp_frame <- function() {
  stats::setNames(
    data.frame(
      matrix(character(0), nrow = 0L, ncol = length(SUPP_COLUMNS)),
      stringsAsFactors = FALSE
    ),
    SUPP_COLUMNS
  )
}

build_supp_dataset <- function(parent_df, rdomain, idvar, supp_rows_df, meta) {
  if (is.null(supp_rows_df) || !nrow(supp_rows_df)) {
    return(empty_supp_frame())
  }
  need <- c("USUBJID", "IDVARVAL", "QNAM", "QVAL")
  missing <- setdiff(need, names(supp_rows_df))
  if (length(missing)) {
    stop("supp_rows_df is missing: ", paste(missing, collapse = ", "))
  }
  defs <- meta$supp_definitions
  defs <- defs[defs$RDOMAIN == rdomain, , drop = FALSE]
  qnam <- blank_chr(supp_rows_df$QNAM)
  unknown <- unique(qnam[!qnam %in% defs$QNAM])
  if (length(unknown)) {
    stop(
      "QNAM is not defined for ", rdomain, " in SUPP_Definitions: ",
      paste(unknown, collapse = ", ")
    )
  }
  qval <- blank_chr(supp_rows_df$QVAL)
  keep <- nzchar(qval) & qval != "."
  if (!any(keep)) {
    return(empty_supp_frame())
  }
  study_default <- STUDY_ID_VALUE
  if (!is.null(parent_df) && nrow(parent_df) && "STUDYID" %in% names(parent_df)) {
    ids <- unique(blank_chr(parent_df$STUDYID))
    ids <- ids[nzchar(ids)]
    if (length(ids)) {
      study_default <- ids[[1L]]
    }
  }
  if ("STUDYID" %in% names(supp_rows_df)) {
    studyid <- blank_chr(supp_rows_df$STUDYID)
    studyid[!nzchar(studyid)] <- study_default
  } else {
    studyid <- rep(study_default, nrow(supp_rows_df))
  }
  hit <- match(qnam, defs$QNAM)
  out <- data.frame(
    STUDYID = studyid,
    RDOMAIN = rdomain,
    USUBJID = blank_chr(supp_rows_df$USUBJID),
    IDVAR = idvar,
    IDVARVAL = blank_chr(supp_rows_df$IDVARVAL),
    QNAM = qnam,
    QLABEL = blank_chr(defs$QLABEL[hit]),
    QVAL = qval,
    QORIG = blank_chr(defs$QORIG[hit]),
    QEVAL = blank_chr(defs$QEVAL[hit]),
    stringsAsFactors = FALSE
  )
  out <- out[keep, , drop = FALSE]
  key <- paste(out$STUDYID, out$RDOMAIN, out$USUBJID, out$IDVAR, out$IDVARVAL, out$QNAM, sep = "\r")
  out <- out[!duplicated(key), , drop = FALSE]
  ord <- c_locale_order(out, c("USUBJID", "IDVAR", "IDVARVAL", "QNAM"))
  out <- out[ord, SUPP_COLUMNS, drop = FALSE]
  rownames(out) <- NULL
  out
}

spec_slice <- function(meta, dataset_name) {
  spec <- meta$master_spec
  part <- spec[spec$Dataset == dataset_name, , drop = FALSE]
  if (!nrow(part)) {
    stop("Master_Spec has no variables for dataset ", dataset_name, ".")
  }
  part <- part[order(part$Order), , drop = FALSE]
  rownames(part) <- NULL
  part
}

enforce_master_spec <- function(df, dataset_name, meta) {
  part <- spec_slice(meta, dataset_name)
  vars <- part$Variable
  types <- part$Type
  labels <- part$Variable_Label
  if (any(nchar(labels) > 40L)) {
    stop("Variable label exceeds 40 characters in ", dataset_name, ".")
  }
  dataset_label <- unique(part$Dataset_Label)[[1L]]
  if (nchar(dataset_label) > 40L) {
    stop("Dataset label exceeds 40 characters for ", dataset_name, ".")
  }
  n <- nrow(df)
  columns <- vector("list", length(vars))
  names(columns) <- vars
  for (i in seq_along(vars)) {
    var <- vars[[i]]
    if (var %in% names(df)) {
      src <- df[[var]]
    } else if (identical(types[[i]], "Num")) {
      src <- rep(NA_real_, n)
    } else {
      src <- rep("", n)
    }
    if (identical(types[[i]], "Num")) {
      columns[[var]] <- suppressWarnings(as.numeric(src))
    } else {
      columns[[var]] <- blank_chr(src)
    }
  }
  out <- as.data.frame(columns, optional = TRUE, stringsAsFactors = FALSE)
  rownames(out) <- NULL
  attr(out, "label") <- dataset_label
  labelled::var_label(out) <- stats::setNames(as.list(labels), vars)
  out
}

write_dataset_csv <- function(df, path) {
  ensure_dir(dirname(path))
  plain <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  for (col in names(plain)) {
    if (is.numeric(plain[[col]])) {
      next
    }
    plain[[col]] <- blank_chr(plain[[col]])
  }
  quote_cols <- which(!vapply(plain, is.numeric, logical(1)))
  if (!length(quote_cols)) {
    quote_cols <- FALSE
  }
  utils::write.table(
    plain,
    path,
    sep = ",",
    row.names = FALSE,
    col.names = TRUE,
    na = "",
    quote = quote_cols,
    qmethod = "double",
    fileEncoding = "UTF-8"
  )
  invisible(path)
}

assert_xpt_ascii <- function(df, dataset_name) {
  for (nm in names(df)) {
    col <- df[[nm]]
    if (is.character(col) && contains_non_ascii(col)) {
      stop(
        dataset_name, " variable ", nm,
        " contains a non-ASCII character. XPT character values must be ASCII."
      )
    }
  }
  labels <- labelled::var_label(df)
  if (length(labels)) {
    lab <- vapply(labels, function(z) {
      if (is.null(z) || length(z) != 1L || is.na(z)) "" else as.character(z)
    }, character(1))
    if (contains_non_ascii(lab)) {
      stop(dataset_name, " has a non-ASCII variable label. XPT labels must be ASCII.")
    }
  }
  ds <- attr(df, "label", exact = TRUE)
  if (is.character(ds) && contains_non_ascii(ds)) {
    stop(dataset_name, " has a non-ASCII dataset label. XPT labels must be ASCII.")
  }
  invisible(df)
}

export_sdtm_dataset <- function(df, dataset_name, out_dir, meta) {
  df <- enforce_master_spec(df, dataset_name, meta)
  assert_xpt_ascii(df, dataset_name)
  dataset_label <- attr(df, "label", exact = TRUE)
  if (is.null(dataset_label) || !nzchar(dataset_label)) {
    stop("Dataset label is missing for ", dataset_name, ".")
  }
  ensure_dir(out_dir)
  base <- tolower(dataset_name)
  xpt_path <- file.path(out_dir, paste0(base, ".xpt"))
  haven::write_xpt(
    df,
    path = xpt_path,
    version = 5,
    name = dataset_name,
    label = dataset_label
  )
  write_clean_xlsx(
    stats::setNames(list(df), base),
    file.path(out_dir, paste0(base, ".xlsx"))
  )
  write_dataset_csv(df, file.path(out_dir, paste0(base, ".csv")))
  invisible(df)
}

make_usubjid <- function(studyid, siteid, subjid) {
  studyid <- blank_chr(studyid)
  siteid <- blank_chr(siteid)
  subjid <- blank_chr(subjid)
  studyid[!nzchar(studyid)] <- STUDY_ID_VALUE
  paste(studyid, siteid, subjid, sep = "-")
}

record_key <- function(...) {
  parts <- list(...)
  if (!length(parts)) {
    return(character(0))
  }
  parts <- lapply(parts, blank_chr)
  n <- max(lengths(parts))
  parts <- lapply(parts, function(x) recycle_key(x, n, "record key part"))
  do.call(paste, c(parts, list(sep = "|")))
}

annotate_visit <- function(visitnum, meta) {
  vm <- meta$visit_epoch_map
  vn <- suppressWarnings(as.numeric(visitnum))
  hit <- match(vn, vm$VISITNUM)
  epoch <- ifelse(is.na(hit), "", blank_chr(vm$EPOCH)[hit])
  epoch[!nzchar(epoch)] <- ""
  taetord <- rep(NA_real_, length(vn))
  taetord[epoch == "SCREENING"] <- 1
  taetord[epoch == "BASELINE"] <- 2
  taetord[epoch == "TREATMENT"] <- 3
  taetord[epoch == "FOLLOW-UP"] <- 4
  data.frame(
    VISITNUM = vn,
    VISIT = ifelse(is.na(hit), "", blank_chr(vm$VISIT)[hit]),
    VISITDY = ifelse(is.na(hit), NA_real_, vm$VISITDY[hit]),
    EPOCH = epoch,
    TAETORD = taetord,
    stringsAsFactors = FALSE
  )
}

apply_study_day <- function(event_dtc, usubjid, dm_df) {
  ref <- blank_chr(dm_df$RFSTDTC[match(usubjid, dm_df$USUBJID)])
  calc_study_day(event_dtc, ref)
}

overview_value <- function(meta, parameter) {
  ov <- meta$study_overview
  hit <- ov$Value[ov$Parameter == parameter]
  if (!length(hit)) {
    stop("Study overview has no parameter ", parameter, ".")
  }
  blank_chr(hit[[1L]])
}

arm_catalog <- function(meta) {
  data.frame(
    ARMCD = c("OS101-LD", "OS101-HD", "PBO"),
    ARM = c(
      overview_value(meta, "Arm OS101-LD"),
      overview_value(meta, "Arm OS101-HD"),
      overview_value(meta, "Arm PBO")
    ),
    DOSE = c(50, 100, 0),
    TRT = c("OS-101", "OS-101", "Matching Placebo"),
    stringsAsFactors = FALSE
  )
}

lookup_tests <- function(codes, domain, meta) {
  fm <- meta$finding_test_map
  fm <- fm[fm$Domain == domain, , drop = FALSE]
  codes <- blank_chr(codes)
  hit <- match(codes, blank_chr(fm$Source_Code))
  miss <- is.na(hit) & nzchar(codes)
  if (any(miss)) {
    hit[miss] <- match(codes[miss], blank_chr(fm$TESTCD))
  }
  found <- !is.na(hit)
  out <- data.frame(
    TESTCD = codes,
    TEST = rep("", length(codes)),
    CAT = rep("", length(codes)),
    UNIT = rep("", length(codes)),
    RESULT_TYPE = rep("", length(codes)),
    REF_LOW = rep("", length(codes)),
    REF_HIGH = rep("", length(codes)),
    FOUND = found,
    stringsAsFactors = FALSE
  )
  if (any(found)) {
    src <- fm[hit[found], , drop = FALSE]
    out$TESTCD[found] <- blank_chr(src$TESTCD)
    out$TEST[found] <- blank_chr(src$TEST)
    out$CAT[found] <- blank_chr(src$CAT)
    out$UNIT[found] <- blank_chr(src$Standard_Unit)
    out$RESULT_TYPE[found] <- blank_chr(src$Result_Type)
    out$REF_LOW[found] <- blank_chr(src$Ref_Low)
    out$REF_HIGH[found] <- blank_chr(src$Ref_High)
  }
  out
}

numeric_or_blank <- function(x) {
  x <- blank_chr(x)
  num <- suppressWarnings(as.numeric(x))
  list(stresc = ifelse(nzchar(x), x, ""), stresn = num, numeric = !is.na(num) & nzchar(x))
}

seq_id_text <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  out <- rep("", length(x))
  ok <- !is.na(x)
  out[ok] <- sprintf("%.0f", x[ok])
  out
}

max_dtc <- function(x) {
  x <- blank_chr(x)
  x <- x[nzchar(x)]
  if (!length(x)) {
    return("")
  }
  keys <- dtc_sort_key(x)
  x[[order(keys, method = "radix", na.last = TRUE)[[length(x)]]]]
}

min_dtc <- function(x) {
  x <- blank_chr(x)
  x <- x[nzchar(x)]
  if (!length(x)) {
    return("")
  }
  keys <- dtc_sort_key(x)
  keep <- nzchar(keys)
  if (!any(keep)) {
    return(x[[1L]])
  }
  x <- x[keep]
  keys <- keys[keep]
  x[[order(keys, method = "radix", na.last = TRUE)[[1L]]]]
}

dtc_by_subject <- function(usubjid, dtc, fun) {
  usubjid <- blank_chr(usubjid)
  dtc <- blank_chr(dtc)
  if (!length(usubjid)) {
    return(stats::setNames(character(0), character(0)))
  }
  vals <- tapply(dtc, usubjid, fun)
  stats::setNames(as.character(vals), names(vals))
}

completed_age <- function(birth, ref) {
  birth <- blank_chr(birth)
  ref <- blank_chr(ref)
  out <- rep(NA_real_, length(birth))
  ok <- grepl("^\\d{4}-\\d{2}-\\d{2}", birth) & grepl("^\\d{4}-\\d{2}-\\d{2}", ref)
  if (!any(ok)) {
    return(out)
  }
  b <- as.Date(substr(birth[ok], 1L, 10L))
  r <- as.Date(substr(ref[ok], 1L, 10L))
  years <- as.integer(format(r, "%Y")) - as.integer(format(b, "%Y"))
  anniv <- as.Date(sprintf("%s-%s", format(r, "%Y"), format(b, "%m-%d")))
  bad_anniv <- is.na(anniv)
  if (any(bad_anniv)) {
    anniv[bad_anniv] <- as.Date(sprintf("%s-03-01", format(r[bad_anniv], "%Y"))) - 1L
  }
  years[r < anniv] <- years[r < anniv] - 1L
  out[ok] <- as.numeric(years)
  out
}

iso_duration_years <- function(x) {
  x <- blank_chr(x)
  out <- rep("", length(x))
  if (!length(x)) {
    return(out)
  }
  valid <- is_valid_iso_duration(x)
  out[valid] <- x[valid]
  bare <- !valid & grepl("^\\d+$", x)
  out[bare] <- paste0("P", x[bare], "Y")
  word <- !valid & !bare & grepl("(?i)^\\d+\\s*years?$", x)
  if (any(word)) {
    n <- sub("(?i)\\s*years?$", "", x[word], perl = TRUE)
    out[word] <- paste0("P", n, "Y")
  }
  out
}

flag_contradiction <- function(issues, check_id, domain, variable, usubjid, record_key,
                               source_value, message) {
  usubjid <- blank_chr(usubjid)
  if (!length(usubjid)) {
    return(invisible(issues))
  }
  add_issues(issues, data.frame(
    Check_ID = check_id,
    Domain = domain,
    Variable = variable,
    USUBJID = usubjid,
    Record_Key = recycle_key(record_key, length(usubjid), "record_key"),
    Source_Value = recycle_key(source_value, length(usubjid), "source_value"),
    Target_Value = "",
    Message = message,
    stringsAsFactors = FALSE
  ))
}
