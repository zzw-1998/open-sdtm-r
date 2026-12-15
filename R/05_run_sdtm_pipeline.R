# End-to-end SDTMIG 3.4 / SDTM 2.0 conversion.
# Each run reads raw EDC and metadata again. No absolute paths are stored.

if (!exists("load_virtual_metadata", mode = "function")) {
  .pipeline_source_framework <- function() {
    starts <- character(0)
    args <- commandArgs(trailingOnly = FALSE)
    file_args <- grep("^--file=", args, value = TRUE)
    if (length(file_args)) {
      starts <- c(starts, dirname(sub("^--file=", "", file_args[[1L]])))
    }
    starts <- c(starts, getwd())
    for (start in unique(starts)) {
      cur <- normalizePath(start, winslash = "/", mustWork = FALSE)
      for (step in seq_len(12L)) {
        cand <- file.path(cur, "R", "03_common_sdtm_framework.R")
        if (file.exists(cand)) {
          source(cand, encoding = "UTF-8")
          return(invisible(TRUE))
        }
        parent <- dirname(cur)
        if (identical(parent, cur)) {
          break
        }
        cur <- parent
      }
    }
    stop("Cannot locate R/03_common_sdtm_framework.R.")
  }
  .pipeline_source_framework()
  rm(.pipeline_source_framework)
}

.pipeline_source_domains <- function() {
  root <- get_project_root()
  files <- c(
    "convert_td.R",
    "convert_dm_sv_se.R",
    "convert_ec_ex.R",
    "convert_ds_ie.R",
    "convert_ae_cm_mh_su.R",
    "convert_vs_eg_lb_pe.R"
  )
  for (file in files) {
    source(file.path(root, "R", "04_domains", file), encoding = "UTF-8")
  }
  invisible(root)
}
.pipeline_source_domains()

ensure_sdtm_packages <- function() {
  needed <- c("haven", "labelled", "openxlsx")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Required packages are not installed: ", paste(missing, collapse = ", "), ".")
  }
  # The labelled build notice is a startup warning, not a conversion defect.
  suppressPackageStartupMessages(suppressWarnings({
    loadNamespace("haven")
    loadNamespace("labelled")
    loadNamespace("openxlsx")
  }))
  invisible(TRUE)
}

convert_all_domains <- function(meta, raw, issues) {
  td <- convert_td(meta, raw, issues)
  dm <- convert_dm_sv_se(meta, raw, issues)
  ec <- convert_ec_ex(meta, raw, dm$DM, issues)
  ds <- convert_ds_ie(meta, raw, dm$DM, td$TI, issues)
  events <- convert_ae_cm_mh_su(meta, raw, dm$DM, issues)
  findings <- convert_vs_eg_lb_pe(meta, raw, dm$DM, issues)
  datasets <- c(td, dm, ec, ds, events, findings)
  missing <- setdiff(SDTM_DATASETS, names(datasets))
  extra <- setdiff(names(datasets), SDTM_DATASETS)
  if (length(missing) || length(extra)) {
    stop(
      "Domain converters returned an unexpected dataset set. Missing: ",
      paste(missing, collapse = ", "),
      ". Extra: ",
      paste(extra, collapse = ", "),
      "."
    )
  }
  datasets[SDTM_DATASETS]
}

run_conversion_once <- function(raw_dir, run_dir, root) {
  meta <- load_virtual_metadata(root)
  raw <- read_raw_edc_tables(raw_dir)
  issues <- new_issue_log()
  datasets <- convert_all_domains(meta, raw, issues)
  if (dir.exists(run_dir)) {
    unlink(run_dir, recursive = TRUE)
  }
  ensure_dir(run_dir)
  kept <- vector("list", length(SDTM_DATASETS))
  names(kept) <- SDTM_DATASETS
  for (name in SDTM_DATASETS) {
    kept[[name]] <- export_sdtm_dataset(datasets[[name]], name, run_dir, meta)
  }
  issue_df <- bind_issues(issues)
  write_dataset_csv(issue_df, file.path(run_dir, "conversion_issues.csv"))
  list(datasets = kept, issues = issue_df, meta = meta)
}

plain_cell <- function(x) {
  if (is.numeric(x)) {
    as.numeric(x)
  } else {
    blank_chr(x)
  }
}

frames_equal <- function(a, b) {
  if (!identical(names(a), names(b)) || nrow(a) != nrow(b)) {
    return(FALSE)
  }
  for (nm in names(a)) {
    x <- plain_cell(a[[nm]])
    y <- plain_cell(b[[nm]])
    if (!identical(typeof(x), typeof(y)) || !identical(x, y)) {
      return(FALSE)
    }
  }
  TRUE
}

dataset_label_chr <- function(df) {
  lab <- attr(df, "label", exact = TRUE)
  if (is.null(lab) || !length(lab)) {
    return("")
  }
  as.character(lab[[1L]])
}

variable_labels_chr <- function(df) {
  labs <- labelled::var_label(df)
  out <- vapply(names(df), function(nm) {
    lab <- labs[[nm]]
    if (is.null(lab) || !length(lab)) {
      return("")
    }
    lab <- as.character(lab[[1L]])
    if (length(lab) != 1L || is.na(lab)) "" else lab
  }, character(1))
  stats::setNames(out, names(df))
}

labels_equal <- function(a, b) {
  identical(dataset_label_chr(a), dataset_label_chr(b)) &&
    identical(variable_labels_chr(a), variable_labels_chr(b))
}

read_xpt_frame <- function(path) {
  df <- haven::read_xpt(path)
  df <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  rownames(df) <- NULL
  df
}

compare_double_run <- function(run1, run2, run1_dir, run2_dir) {
  rows <- lapply(SDTM_DATASETS, function(name) {
    a <- run1$datasets[[name]]
    b <- run2$datasets[[name]]
    x1 <- read_xpt_frame(file.path(run1_dir, paste0(tolower(name), ".xpt")))
    x2 <- read_xpt_frame(file.path(run2_dir, paste0(tolower(name), ".xpt")))
    labels_ok <- labels_equal(a, b) && labels_equal(a, x1) && labels_equal(b, x2)
    values_ok <- frames_equal(a, b)
    xpt_ok <- frames_equal(a, x1) && frames_equal(b, x2) && labels_ok
    result <- if (labels_ok && values_ok && xpt_ok) "PASS" else "FAIL"
    data.frame(
      Dataset = name,
      Run1_Rows = nrow(a),
      Run2_Rows = nrow(b),
      Run1_Cols = ncol(a),
      Run2_Cols = ncol(b),
      Labels_Match = if (labels_ok) "TRUE" else "FALSE",
      Values_Match = if (values_ok) "TRUE" else "FALSE",
      XPT_Roundtrip_OK = if (xpt_ok) "TRUE" else "FALSE",
      Result = result,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

issues_equal <- function(a, b) {
  if (nrow(a) != nrow(b) || !identical(names(a), names(b))) {
    return(FALSE)
  }
  if (!nrow(a)) {
    return(TRUE)
  }
  for (nm in names(a)) {
    if (!identical(blank_chr(a[[nm]]), blank_chr(b[[nm]]))) {
      return(FALSE)
    }
  }
  TRUE
}

relative_to_root <- function(path, root) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  root <- normalizePath(root, winslash = "/", mustWork = FALSE)
  root <- sub("/+$", "", root)
  prefix <- paste0(root, "/")
  if (startsWith(path, prefix)) {
    return(substring(path, nchar(prefix) + 1L))
  }
  basename(path)
}

json_escape <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\r", "\\r", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  x
}

json_string <- function(x) {
  paste0("\"", json_escape(x), "\"")
}

write_utf8_text <- function(text, path) {
  ensure_dir(dirname(path))
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(text)), con)
  invisible(path)
}

build_manifest_json <- function(scenario_name, root, raw_dir, out_dir, datasets, issues, double_run, compare) {
  generated_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  counts <- if (nrow(issues)) table(issues$Check_ID) else integer(0)
  count_lines <- character(0)
  if (length(counts)) {
    ids <- sort(names(counts))
    count_lines <- paste0("    ", json_string(ids), ": ", as.integer(counts[ids]))
  }
  dataset_blocks <- vapply(SDTM_DATASETS, function(name) {
    df <- datasets[[name]]
    bucket <- if (name %in% SDTM_SUPP_DATASETS) "supp" else "sdtm"
    base <- tolower(name)
    paste0(
      "    {\n",
      "      \"dataset\": ", json_string(name), ",\n",
      "      \"bucket\": ", json_string(bucket), ",\n",
      "      \"rows\": ", nrow(df), ",\n",
      "      \"cols\": ", ncol(df), ",\n",
      "      \"label\": ", json_string(dataset_label_chr(df)), ",\n",
      "      \"xpt\": ", json_string(file.path(bucket, "xpt", paste0(base, ".xpt"))), ",\n",
      "      \"xlsx\": ", json_string(file.path(bucket, "xlsx", paste0(base, ".xlsx"))), ",\n",
      "      \"csv\": ", json_string(file.path(bucket, "csv", paste0(base, ".csv"))), "\n",
      "    }"
    )
  }, character(1))
  double_result <- if (!isTRUE(double_run)) {
    "SKIPPED"
  } else if (all(compare$Result == "PASS")) {
    "PASS"
  } else {
    "FAIL"
  }
  paste0(
    "{\n",
    "  \"scenario\": ", json_string(scenario_name), ",\n",
    "  \"study_id\": ", json_string(STUDY_ID_VALUE), ",\n",
    "  \"standard\": ", json_string("SDTMIG 3.4 / SDTM 2.0"), ",\n",
    "  \"double_run\": ", if (isTRUE(double_run)) "true" else "false", ",\n",
    "  \"double_run_result\": ", json_string(double_result), ",\n",
    "  \"generated_at\": ", json_string(generated_at), ",\n",
    "  \"raw_dir\": ", json_string(relative_to_root(raw_dir, root)), ",\n",
    "  \"out_dir\": ", json_string(relative_to_root(out_dir, root)), ",\n",
    "  \"issue_count\": ", nrow(issues), ",\n",
    "  \"issue_counts\": {\n",
    paste(count_lines, collapse = ",\n"),
    if (length(count_lines)) "\n" else "",
    "  },\n",
    "  \"datasets\": [\n",
    paste(dataset_blocks, collapse = ",\n"),
    "\n  ]\n",
    "}\n"
  )
}

promote_run_outputs <- function(run_dir, out_dir) {
  for (bucket in c("sdtm", "supp")) {
    for (ext in c("xpt", "xlsx", "csv")) {
      dest <- file.path(out_dir, bucket, ext)
      if (dir.exists(dest)) {
        unlink(dest, recursive = TRUE)
      }
      ensure_dir(dest)
    }
  }
  for (name in SDTM_DATASETS) {
    bucket <- if (name %in% SDTM_SUPP_DATASETS) "supp" else "sdtm"
    base <- tolower(name)
    for (ext in c("xpt", "xlsx", "csv")) {
      src <- file.path(run_dir, paste0(base, ".", ext))
      dest <- file.path(out_dir, bucket, ext, paste0(base, ".", ext))
      ok <- file.copy(src, dest, overwrite = TRUE)
      if (!isTRUE(ok)) {
        stop("Failed to promote ", name, " ", ext, " output.")
      }
    }
  }
  invisible(TRUE)
}

run_sdtm_pipeline <- function(raw_dir, out_dir, root = get_project_root(),
                              double_run = TRUE, scenario_name = basename(raw_dir)) {
  ensure_sdtm_packages()
  if (length(raw_dir) != 1L || !dir.exists(raw_dir)) {
    stop("raw_dir must be an existing directory.")
  }
  if (length(scenario_name) != 1L || !nzchar(scenario_name)) {
    stop("scenario_name must be a single non-empty string.")
  }
  ensure_dir(out_dir)
  log_msg("INFO", "PIPELINE", paste("Converting", scenario_name, "run 1."))
  run1_dir <- file.path(out_dir, "run1")
  run1 <- run_conversion_once(raw_dir, run1_dir, root)
  compare <- NULL
  run2 <- NULL
  if (isTRUE(double_run)) {
    log_msg("INFO", "PIPELINE", paste("Converting", scenario_name, "run 2."))
    run2_dir <- file.path(out_dir, "run2")
    run2 <- run_conversion_once(raw_dir, run2_dir, root)
    compare <- compare_double_run(run1, run2, run1_dir, run2_dir)
    if (!issues_equal(run1$issues, run2$issues)) {
      stop("Conversion issue logs differ between run 1 and run 2 for ", scenario_name, ".")
    }
    logs_dir <- file.path(out_dir, "logs")
    ensure_dir(logs_dir)
    write_dataset_csv(compare, file.path(logs_dir, "double_run_compare.csv"))
    failed <- compare$Dataset[compare$Result != "PASS"]
    if (length(failed)) {
      stop(
        "Double-run parity failed for ", scenario_name, ": ",
        paste(failed, collapse = ", "), "."
      )
    }
    log_msg("INFO", "PIPELINE", paste(scenario_name, "double-run 29/29 PASS."))
  }
  promote_run_outputs(run1_dir, out_dir)
  logs_dir <- file.path(out_dir, "logs")
  ensure_dir(logs_dir)
  write_dataset_csv(run1$issues, file.path(logs_dir, "conversion_issues.csv"))
  manifest <- build_manifest_json(
    scenario_name = scenario_name,
    root = root,
    raw_dir = raw_dir,
    out_dir = out_dir,
    datasets = run1$datasets,
    issues = run1$issues,
    double_run = double_run,
    compare = compare
  )
  write_utf8_text(manifest, file.path(logs_dir, "pipeline_manifest.json"))
  unlink(run1_dir, recursive = TRUE)
  if (isTRUE(double_run)) {
    unlink(file.path(out_dir, "run2"), recursive = TRUE)
  }
  log_msg(
    "INFO", "PIPELINE",
    paste(scenario_name, "promoted", length(SDTM_DATASETS), "datasets;", nrow(run1$issues), "conversion issue(s).")
  )
  invisible(list(
    scenario = scenario_name,
    datasets = run1$datasets,
    issues = run1$issues,
    compare = compare
  ))
}

.is_direct_pipeline <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (!length(file_args)) {
    return(FALSE)
  }
  script <- sub("^--file=", "", file_args[[1L]])
  grepl("05_run_sdtm_pipeline\\.R$", script)
}

if (.is_direct_pipeline()) {
  options(warn = 1)
  root <- get_project_root()
  run_sdtm_pipeline(
    raw_dir = file.path(root, "data", "demo_clean"),
    out_dir = file.path(root, "output", "demo_clean"),
    root = root,
    double_run = TRUE,
    scenario_name = "demo_clean"
  )
  run_sdtm_pipeline(
    raw_dir = file.path(root, "data", "demo_qc_stress"),
    out_dir = file.path(root, "output", "demo_qc_stress"),
    root = root,
    double_run = TRUE,
    scenario_name = "demo_qc_stress"
  )
}
