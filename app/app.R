# OpenSDTM-R Studio. Six-tab SDTMIG 3.4 / SDTM 2.0 workbench.
# Launch with shiny::runApp("app") from the project root, or shiny::runApp(".") from app/.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(plotly)
  library(htmltools)
  library(fontawesome)
})

.studio_find_root <- function() {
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
  starts <- c(starts, getwd(), dirname(getwd()))
  for (start in unique(starts)) {
    cur <- tryCatch(normalizePath(start, winslash = "/", mustWork = FALSE), error = function(e) "")
    if (!nzchar(cur)) {
      next
    }
    for (step in seq_len(12L)) {
      if (file.exists(file.path(cur, "R", "00_utils.R")) &&
          file.exists(file.path(cur, "app", "app.R"))) {
        return(cur)
      }
      parent <- dirname(cur)
      if (identical(parent, cur)) {
        break
      }
      cur <- parent
    }
  }
  stop("Cannot locate the OpenSDTM-R project root.")
}

STUDIO_ROOT <- .studio_find_root()
source(file.path(STUDIO_ROOT, "R", "00_utils.R"), encoding = "UTF-8")
source(file.path(STUDIO_ROOT, "R", "02_generate_synthetic_edc.R"), encoding = "UTF-8")
source(file.path(STUDIO_ROOT, "R", "05_run_sdtm_pipeline.R"), encoding = "UTF-8")
source(file.path(STUDIO_ROOT, "R", "06_qc_engine.R"), encoding = "UTF-8")
source(file.path(STUDIO_ROOT, "R", "07_export_qc_reports.R"), encoding = "UTF-8")
source(file.path(STUDIO_ROOT, "R", "08_deid_audit.R"), encoding = "UTF-8")
source(file.path(STUDIO_ROOT, "app", "i18n.R"), encoding = "UTF-8")
try(get_project_root(), silent = TRUE)

STUDIO_TD <- c("TA", "TE", "TV", "TI", "TS")
STUDIO_MAIN <- c(
  "DM", "SV", "SE", "DS", "IE", "EC", "EX", "AE", "CM", "MH", "SU", "VS", "EG", "LB", "PE"
)
STUDIO_SUPP <- c(
  "SUPPDM", "SUPPEC", "SUPPEX", "SUPPAE", "SUPPCM", "SUPPMH", "SUPPEG", "SUPPLB", "SUPPPE"
)
if (!identical(SDTM_DATASETS, c(STUDIO_TD, STUDIO_MAIN, STUDIO_SUPP))) {
  stop("Dataset groups do not match SDTM_DATASETS.")
}

STUDIO_BUNDLE_DIRS <- c(
  file.path("sdtm", "xpt"), file.path("sdtm", "xlsx"), file.path("sdtm", "csv"),
  file.path("supp", "xpt"), file.path("supp", "xlsx"), file.path("supp", "csv"),
  "qc_reports", "logs"
)
QC_COLORS <- c(ERROR = "#b91c1c", WARNING = "#b45309")
.xpt_cache <- new.env(parent = emptyenv())

studio_int <- function(x, default = 0L) {
  if (is.null(x) || !length(x) || is.na(x[[1L]])) {
    return(as.integer(default))
  }
  as.integer(round(as.numeric(x[[1L]])))
}

studio_num <- function(x) {
  if (is.null(x) || !length(x) || is.na(suppressWarnings(as.numeric(x[[1L]])))) {
    return(NA_real_)
  }
  as.numeric(x[[1L]])
}

studio_chr <- function(x, default = "") {
  if (is.null(x) || !length(x) || is.na(x[[1L]])) {
    return(default)
  }
  as.character(x[[1L]])
}

studio_note <- function(title, text, tone = "neutral") {
  tags$div(
    class = paste("state-card", tone),
    tags$h3(title),
    tags$p(text)
  )
}

studio_safe_error <- function(e) {
  msg <- conditionMessage(e)
  msg <- gsub("(?<![A-Za-z])[A-Za-z]:[/\\\\][^[:space:]\"']*", "[path]", msg, perl = TRUE)
  msg
}

studio_empty_df <- function(columns) {
  stats::setNames(
    data.frame(
      matrix(character(0), nrow = 0L, ncol = length(columns)),
      stringsAsFactors = FALSE
    ),
    columns
  )
}

studio_as_df <- function(x, columns) {
  if (is.data.frame(x)) {
    out <- as.data.frame(x, stringsAsFactors = FALSE, optional = TRUE)
    rownames(out) <- NULL
    return(out)
  }
  studio_empty_df(columns)
}

studio_read_csv <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }
  df <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    na.strings = character(0),
    check.names = FALSE,
    fileEncoding = "UTF-8",
    comment.char = ""
  )
  rownames(df) <- NULL
  df
}

studio_prepare_findings <- function(df) {
  if (is.null(df) || !is.data.frame(df)) {
    df <- studio_empty_df(QC_COLUMNS)
  }
  for (col in QC_COLUMNS) {
    if (!col %in% names(df)) {
      df[[col]] <- ""
    }
  }
  df <- df[, QC_COLUMNS, drop = FALSE]
  for (col in QC_COLUMNS) {
    df[[col]] <- as.character(df[[col]])
    df[[col]][is.na(df[[col]])] <- ""
  }
  rownames(df) <- NULL
  df
}

studio_prepare_compare <- function(df) {
  df <- studio_as_df(df, QC_DOUBLE_RUN_COLUMNS)
  if (!nrow(df) && !all(QC_DOUBLE_RUN_COLUMNS %in% names(df))) {
    return(studio_empty_df(QC_DOUBLE_RUN_COLUMNS))
  }
  for (col in QC_DOUBLE_RUN_COLUMNS) {
    if (!col %in% names(df)) {
      df[[col]] <- ""
    }
  }
  df <- df[, QC_DOUBLE_RUN_COLUMNS, drop = FALSE]
  for (col in c("Labels_Match", "Values_Match", "XPT_Roundtrip_OK", "Result")) {
    values <- toupper(as.character(df[[col]]))
    values[is.na(df[[col]]) | is.na(values)] <- ""
    df[[col]] <- values
  }
  for (col in c("Run1_Rows", "Run2_Rows", "Run1_Cols", "Run2_Cols")) {
    values <- suppressWarnings(as.integer(round(as.numeric(df[[col]]))))
    df[[col]] <- values
  }
  rownames(df) <- NULL
  df
}

studio_prepare_scorecard <- function(df) {
  df <- studio_as_df(df, QC_SCORECARD_COLUMNS)
  if (!ncol(df) || !all(QC_SCORECARD_COLUMNS %in% names(df))) {
    if (!nrow(df)) {
      return(studio_empty_df(QC_SCORECARD_COLUMNS))
    }
  }
  for (col in QC_SCORECARD_COLUMNS) {
    if (!col %in% names(df)) {
      df[[col]] <- if (col %in% c("Injected_Rows", "Matched_Rows", "Finding_Count", "Coverage_Pct")) NA_real_ else ""
    }
  }
  df <- df[, QC_SCORECARD_COLUMNS, drop = FALSE]
  rownames(df) <- NULL
  df
}

studio_summary_from_json <- function(js, scenario_id) {
  summary_df <- studio_as_df(js$executive_summary, c(
    "Run_Label", "Timestamp", "Datasets", "Findings", "Errors", "Warnings",
    "Double_Run_Result", "Double_Run_Pass", "Double_Run_Total",
    "Fault_Classes", "Fault_Detected", "Fault_Coverage_Pct"
  ))
  if (!nrow(summary_df)) {
    summary_df <- data.frame(
      Run_Label = scenario_id,
      Timestamp = studio_chr(js$timestamp),
      Datasets = studio_int(js$datasets, 29L),
      Findings = studio_int(js$findings),
      Errors = studio_int(js$errors),
      Warnings = studio_int(js$warnings),
      Double_Run_Result = studio_chr(js$double_run_result, "MISSING"),
      Double_Run_Pass = studio_int(js$double_run_pass),
      Double_Run_Total = studio_int(js$double_run_total),
      Fault_Classes = studio_int(js$fault_classes),
      Fault_Detected = studio_int(js$fault_detected),
      Fault_Coverage_Pct = studio_num(js$fault_coverage_pct),
      stringsAsFactors = FALSE
    )
  }
  summary_df
}

studio_new_bundle <- function(id, label, raw_dir, out_dir, summary_df, domain_summary,
                              category_summary, findings, double_run, fault_scorecard) {
  manifest <- studio_read_csv(file.path(raw_dir, "fault_manifest.csv"))
  if (is.null(manifest)) {
    manifest <- studio_empty_df(c(
      "Fault_ID", "Domain", "SUBJID", "Record_Ref", "Variable",
      "Injected_Value", "Expected_Check_ID", "Description"
    ))
  }
  list(
    id = id,
    label = label,
    raw_dir = normalizePath(raw_dir, winslash = "/", mustWork = TRUE),
    out_dir = normalizePath(out_dir, winslash = "/", mustWork = TRUE),
    summary = summary_df,
    domain_summary = as.data.frame(domain_summary, stringsAsFactors = FALSE),
    category_summary = as.data.frame(category_summary, stringsAsFactors = FALSE),
    findings = studio_prepare_findings(findings),
    double_run = studio_prepare_compare(double_run),
    fault_scorecard = studio_prepare_scorecard(fault_scorecard),
    fault_manifest = manifest
  )
}

studio_bundle_from_qc <- function(id, label, raw_dir, out_dir, qc) {
  studio_new_bundle(
    id = id,
    label = label,
    raw_dir = raw_dir,
    out_dir = out_dir,
    summary_df = qc$summary,
    domain_summary = qc$domain_summary,
    category_summary = qc$category_summary,
    findings = qc$findings,
    double_run = qc$double_run,
    fault_scorecard = qc$fault_scorecard
  )
}

studio_bundle_from_disk <- function(id, label, raw_dir, out_dir) {
  json_path <- file.path(out_dir, "qc_reports", "qc_summary.json")
  if (!file.exists(json_path)) {
    return(NULL)
  }
  js <- jsonlite::fromJSON(json_path, simplifyVector = TRUE, simplifyDataFrame = TRUE)
  findings <- studio_read_csv(file.path(out_dir, "qc_reports", "ALL_findings.csv"))
  studio_new_bundle(
    id = id,
    label = label,
    raw_dir = raw_dir,
    out_dir = out_dir,
    summary_df = studio_summary_from_json(js, id),
    domain_summary = studio_as_df(js$domain_summary, c("Domain", "Rows", "Errors", "Warnings", "Findings")),
    category_summary = studio_as_df(js$category_summary, c("Category", "Errors", "Warnings", "Findings")),
    findings = findings,
    double_run = js$double_run,
    fault_scorecard = js$fault_scorecard
  )
}

studio_load_baselines <- function(root) {
  specs <- list(
    demo_clean = "demo_clean - Clean Baseline (0 Errors)",
    demo_qc_stress = "demo_qc_stress - 12-Fault Stress Benchmark"
  )
  bundles <- list()
  for (id in names(specs)) {
    raw_dir <- file.path(root, "data", id)
    out_dir <- file.path(root, "output", id)
    bundle <- studio_bundle_from_disk(id, specs[[id]], raw_dir, out_dir)
    if (is.null(bundle)) {
      log_msg("INFO", "STUDIO", paste0("Bootstrapping missing baseline outputs for ", id, "..."))
      if (!dir.exists(file.path(raw_dir, "csv")) && !dir.exists(file.path(raw_dir, "xlsx"))) {
        faults <- if (identical(id, "demo_qc_stress")) "ALL" else character(0)
        generate_synthetic_edc(raw_dir, n_subjects = 24L, seed = 20260101L, inject_faults = faults, root = root)
      }
      run_sdtm_pipeline(raw_dir, out_dir, root = root, double_run = TRUE, scenario_name = id)
      qc <- run_sdtm_qc(out_dir, raw_dir, root = root, run_label = id)
      export_qc_reports(qc, out_dir, root = root)
      bundle <- studio_bundle_from_disk(id, specs[[id]], raw_dir, out_dir)
    }
    if (is.null(bundle)) {
      stop("Saved outputs are missing for ", id, ".")
    }
    bundles[[id]] <- bundle
  }
  bundles
}

studio_col_label <- function(col, lang) {
  key <- paste0("col.", col)
  hit <- tr(key, lang)
  if (identical(hit, key) || !nzchar(hit)) col else hit
}

studio_colnames <- function(df, lang) {
  orig <- names(df)
  display <- vapply(orig, studio_col_label, character(1), lang = lang, USE.NAMES = FALSE)
  # DT uses the vector values as the original names and the names as headers.
  stats::setNames(orig, display)
}

studio_lookup <- function(values, prefix, lang) {
  values <- as.character(values)
  vapply(values, function(item) {
    if (length(item) != 1L || is.na(item) || !nzchar(item)) {
      return("")
    }
    key <- paste0(prefix, item)
    hit <- tr(key, lang)
    if (identical(hit, key)) item else hit
  }, character(1), USE.NAMES = FALSE)
}

studio_dt <- function(df, page_len = 12L, escape = TRUE, lang = "zh") {
  if (is.null(df) || !is.data.frame(df)) {
    df <- data.frame(Message = tr("dt.empty", lang), stringsAsFactors = FALSE)
  }
  # Character escape refers to data column names. DT matches escape against headers.
  if (is.character(escape)) {
    escape <- match(escape, names(df))
    if (anyNA(escape)) {
      stop("A table column selected for escaping is not in the data.")
    }
  }
  page_len <- as.integer(page_len)
  if (length(page_len) != 1L || is.na(page_len) || page_len < 1L) {
    page_len <- 12L
  }
  # pageLength must be one of the menu values. Otherwise the Show control renders blank.
  length_menu <- sort(unique(c(page_len, 10L, 12L, 25L, 50L, 100L)))
  DT::datatable(
    df,
    rownames = FALSE,
    escape = escape,
    selection = "none",
    colnames = studio_colnames(df, lang),
    class = "compact stripe hover row-border",
    options = list(
      pageLength = page_len,
      lengthMenu = length_menu,
      scrollX = TRUE,
      dom = "lfrtip",
      language = dt_language_options(lang)
    )
  )
}

studio_list_rel <- function(root, subdirs) {
  if (!dir.exists(root)) {
    return(character(0))
  }
  root_n <- normalizePath(root, winslash = "/", mustWork = TRUE)
  prefix <- paste0(root_n, "/")
  rel <- character(0)
  for (sub in subdirs) {
    dir_path <- file.path(root, sub)
    if (!dir.exists(dir_path)) {
      next
    }
    files <- list.files(dir_path, recursive = TRUE, full.names = TRUE, no.. = TRUE)
    if (!length(files)) {
      next
    }
    info <- file.info(files)
    files <- files[info$isdir %in% FALSE]
    if (!length(files)) {
      next
    }
    norm <- normalizePath(files, winslash = "/", mustWork = TRUE)
    keep <- startsWith(norm, prefix)
    rel <- c(rel, substring(norm[keep], nchar(prefix) + 1L))
  }
  unique(rel)
}

studio_dataset_path <- function(out_dir, name, ext) {
  bucket <- if (name %in% SDTM_SUPP_DATASETS) "supp" else "sdtm"
  file.path(out_dir, bucket, ext, paste0(tolower(name), ".", ext))
}

studio_copy_download <- function(src, dest) {
  if (!file.exists(src)) {
    stop("The requested file is not in this scenario.")
  }
  ok <- file.copy(src, dest, overwrite = TRUE)
  if (!isTRUE(ok)) {
    stop("The file could not be copied.")
  }
  invisible(dest)
}

studio_zip_download <- function(dest, root, relative_files) {
  if (!length(relative_files)) {
    stop("There is nothing to package.")
  }
  if (file.exists(dest)) {
    unlink(dest)
  }
  zip::zip(
    zipfile = dest,
    files = relative_files,
    root = root,
    mode = "mirror",
    include_directories = TRUE,
    compression_level = 6
  )
  invisible(dest)
}

studio_read_xpt <- function(path, dataset, spec) {
  df <- haven::read_xpt(path)
  ds_label <- attr(df, "label", exact = TRUE)
  if (is.null(ds_label) || !length(ds_label) || is.na(ds_label[[1L]])) {
    ds_label <- ""
  } else {
    ds_label <- as.character(ds_label[[1L]])
  }
  labels <- vapply(names(df), function(nm) {
    lab <- attr(df[[nm]], "label", exact = TRUE)
    if (is.null(lab) || !length(lab) || is.na(lab[[1L]])) "" else as.character(lab[[1L]])
  }, character(1))
  plain <- lapply(df, function(col) {
    if (inherits(col, "Date")) {
      return(format(col, "%Y-%m-%d"))
    }
    if (inherits(col, "POSIXt")) {
      return(format(col, "%Y-%m-%dT%H:%M:%S"))
    }
    if (inherits(col, "haven_labelled") || inherits(col, "haven_labelled_spss")) {
      if (typeof(col) %in% c("double", "integer")) {
        return(as.numeric(col))
      }
      return(as.character(col))
    }
    if (is.factor(col)) {
      return(as.character(col))
    }
    col
  })
  data <- as.data.frame(plain, optional = TRUE, stringsAsFactors = FALSE)
  rownames(data) <- NULL
  part <- spec[spec$Dataset == dataset, , drop = FALSE]
  rows <- lapply(seq_along(names(data)), function(i) {
    variable <- names(data)[[i]]
    spec_row <- part[part$Variable == variable, , drop = FALSE]
    label <- labels[[variable]]
    if (!nzchar(label) && nrow(spec_row)) {
      label <- as.character(spec_row$Variable_Label[[1L]])
    }
    type <- if (nrow(spec_row)) as.character(spec_row$Type[[1L]]) else {
      if (is.numeric(data[[variable]])) "Num" else "Char"
    }
    length_n <- if (nrow(spec_row)) as.integer(spec_row$Length[[1L]]) else {
      if (is.numeric(data[[variable]])) 8L else max(1L, max(nchar(as.character(data[[variable]])), na.rm = TRUE))
    }
    order_n <- if (nrow(spec_row)) as.integer(spec_row$Order[[1L]]) else i
    data.frame(
      Order = order_n,
      Variable = variable,
      Label = label,
      Type = type,
      Length = length_n,
      Label_Chars = nchar(label, type = "chars", allowNA = TRUE),
      stringsAsFactors = FALSE
    )
  })
  variables <- if (length(rows)) do.call(rbind, rows) else studio_empty_df(
    c("Order", "Variable", "Label", "Type", "Length", "Label_Chars")
  )
  if (nrow(variables)) {
    variables <- variables[order(variables$Order, variables$Variable), , drop = FALSE]
    rownames(variables) <- NULL
  }
  list(data = data, label = ds_label, variables = variables)
}

studio_qc_long <- function(summary_df, name_col) {
  if (is.null(summary_df) || !nrow(summary_df)) {
    return(data.frame(Name = character(0), Severity = character(0), N = integer(0)))
  }
  rbind(
    data.frame(Name = summary_df[[name_col]], Severity = "ERROR", N = as.integer(summary_df$Errors), stringsAsFactors = FALSE),
    data.frame(Name = summary_df[[name_col]], Severity = "WARNING", N = as.integer(summary_df$Warnings), stringsAsFactors = FALSE)
  )
}

studio_bar <- function(long_df, horizontal = FALSE, lang = "zh") {
  long_df <- long_df[long_df$N > 0, , drop = FALSE]
  long_df$Severity <- studio_lookup(long_df$Severity, "sev.", lang)
  palette <- stats::setNames(
    unname(QC_COLORS),
    studio_lookup(names(QC_COLORS), "sev.", lang)
  )
  palette <- palette[names(palette) %in% unique(long_df$Severity)]
  findings <- tr("chart.findings", lang)
  axis_name <- if (horizontal) {
    list(yaxis = list(title = ""), xaxis = list(title = findings))
  } else {
    list(
      xaxis = list(title = "", tickangle = -35),
      yaxis = list(title = findings)
    )
  }
  hover <- if (horizontal) {
    paste0("%{y}<br>", findings, ": %{x}<extra></extra>")
  } else {
    paste0("%{x}<br>", findings, ": %{y}<extra></extra>")
  }
  p <- plotly::plot_ly(
    data = long_df,
    x = if (horizontal) ~N else ~Name,
    y = if (horizontal) ~Name else ~N,
    color = ~Severity,
    colors = palette,
    type = "bar",
    orientation = if (horizontal) "h" else "v",
    hovertemplate = hover
  )
  p <- plotly::layout(
    p,
    barmode = "stack",
    legend = list(
      orientation = "h",
      y = 1.15,
      title = list(text = tr("chart.legend", lang))
    ),
    margin = list(l = if (horizontal) 148 else 48, r = 16, t = 36, b = if (horizontal) 48 else 90),
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor = "rgba(0,0,0,0)",
    xaxis = axis_name$xaxis,
    yaxis = axis_name$yaxis
  )
  plotly::config(p, displayModeBar = FALSE, displaylogo = FALSE)
}

studio_kpi_qc <- function(summary_df, lang = "zh") {
  errors <- studio_int(summary_df$Errors)
  warnings <- studio_int(summary_df$Warnings)
  if (errors == 0L && warnings == 0L) {
    return(tr("kpi.qc.zero", lang))
  }
  if (warnings == 0L) {
    return(tr("kpi.qc.errors", lang, errors))
  }
  tr("kpi.qc.both", lang, errors, warnings)
}

studio_kpi_fault <- function(summary_df, lang = "zh") {
  classes <- studio_int(summary_df$Fault_Classes)
  detected <- studio_int(summary_df$Fault_Detected)
  coverage <- studio_num(summary_df$Fault_Coverage_Pct)
  if (classes <= 0L) {
    return(tr("kpi.fault.clean", lang))
  }
  if (is.na(coverage)) {
    return(tr("kpi.fault.ratio", lang, detected, classes))
  }
  tr("kpi.fault.pct", lang, detected, classes, coverage)
}

studio_theme_for <- function(ok) {
  bslib::value_box_theme(
    bg = if (ok) "#166534" else "#b91c1c",
    fg = "#ffffff"
  )
}

studio_run_pipeline <- function(raw_dir, out_dir, scenario_id, double_run, progress, lang = "zh") {
  if (!isTRUE(double_run)) {
    compare_path <- file.path(out_dir, "logs", "double_run_compare.csv")
    if (file.exists(compare_path)) {
      unlink(compare_path)
    }
  }
  progress(0.4, tr("prog.convert", lang))
  run_sdtm_pipeline(
    raw_dir = raw_dir,
    out_dir = out_dir,
    root = STUDIO_ROOT,
    double_run = isTRUE(double_run),
    scenario_name = scenario_id
  )
  progress(0.72, tr("prog.qc", lang))
  qc <- run_sdtm_qc(out_dir, raw_dir, root = STUDIO_ROOT, run_label = scenario_id)
  progress(0.9, tr("prog.reports", lang))
  export_qc_reports(qc, out_dir, root = STUDIO_ROOT)
  qc
}

studio_cli_text <- function(scenario_id, n_subjects, seed, double_run, fault_ids, fault_total, lang = "zh") {
  n_subjects <- studio_int(n_subjects, 24L)
  seed <- studio_int(seed, 20260101L)
  double_txt <- if (isTRUE(double_run)) "true" else "false"
  n_faults <- length(fault_ids)
  scenario <- "clean"
  note <- ""
  if (identical(scenario_id, "demo_qc_stress")) {
    scenario <- "stress"
  } else if (identical(scenario_id, "custom_run") && n_faults > 0L) {
    scenario <- "stress"
    if (n_faults < fault_total) {
      note <- paste0("\n# ", tr("cli.partial", lang, fault_total))
    }
  }
  paste0(
    "Rscript scripts/run_all_cli.R --scenario ", scenario,
    " --n-subjects ", n_subjects,
    " --seed ", seed,
    " --double-run ", double_txt,
    " --audit true\n",
    "Rscript tests/verify_all.R",
    note
  )
}

META <- load_virtual_metadata(STUDIO_ROOT)
FAULTS <- get_available_faults()
PRELOAD <- studio_load_baselines(STUDIO_ROOT)

scenario_choices <- function(lang, include_custom = FALSE) {
  ids <- c("demo_clean", "demo_qc_stress")
  keys <- c("scenario.demo_clean", "scenario.demo_qc_stress")
  if (isTRUE(include_custom)) {
    ids <- c(ids, "custom_run")
    keys <- c(keys, "scenario.custom_run")
  }
  stats::setNames(ids, vapply(keys, tr, character(1), lang = lang, USE.NAMES = FALSE))
}

fault_choices <- function(lang) {
  ids <- as.character(FAULTS$Fault_ID)
  labels <- vapply(seq_along(ids), function(i) {
    id <- ids[[i]]
    paste0(
      id, " — ",
      tr(paste0("fault.", id, ".title"), lang),
      " (", FAULTS$Domain[[i]], ") ",
      tr(paste0("fault.", id, ".desc"), lang)
    )
  }, character(1), USE.NAMES = FALSE)
  stats::setNames(ids, labels)
}

raw_table_choices <- function(lang) {
  ids <- as.character(RAW_TABLES)
  labels <- vapply(ids, function(id) {
    paste0(id, " — ", tr(paste0("raw.", id), lang))
  }, character(1), USE.NAMES = FALSE)
  stats::setNames(ids, labels)
}

sdtm_dataset_choices <- function(lang) {
  out <- list()
  out[[tr("grp.td", lang)]] <- STUDIO_TD
  out[[tr("grp.main", lang)]] <- STUDIO_MAIN
  out[[tr("grp.supp", lang)]] <- STUDIO_SUPP
  out
}

choice_all <- function(values, lang) {
  values <- as.character(values)
  values <- values[nzchar(values)]
  stats::setNames(c("All", values), c(tr("opt.all", lang), values))
}

role_choices <- function(lang) {
  present <- sort(unique(as.character(META$master_spec$Role)))
  labels <- vapply(present, function(role) {
    key <- paste0("role.", role)
    hit <- tr(key, lang)
    if (identical(hit, key)) role else hit
  }, character(1), USE.NAMES = FALSE)
  stats::setNames(c("All", present), c(tr("opt.all", lang), labels))
}

severity_choices <- function(lang) {
  vals <- c("ERROR", "WARNING")
  labels <- vapply(vals, function(value) tr(paste0("sev.", value), lang), character(1), USE.NAMES = FALSE)
  stats::setNames(c("All", vals), c(tr("opt.all", lang), labels))
}

category_choices <- function(lang) {
  vals <- as.character(QC_CATEGORIES)
  labels <- vapply(vals, function(value) tr(paste0("cat.", value), lang), character(1), USE.NAMES = FALSE)
  stats::setNames(c("All", vals), c(tr("opt.all", lang), labels))
}

studio_with_chinese_label <- function(vars, dataset) {
  spec <- META$master_spec
  part <- spec[as.character(spec$Dataset) == dataset, , drop = FALSE]
  cn <- as.character(part$Chinese_Label)[match(as.character(vars$Variable), as.character(part$Variable))]
  cn[is.na(cn)] <- ""
  vars$Chinese_Label <- cn
  preferred <- c("Order", "Variable", "Label", "Chinese_Label", "Type", "Length", "Label_Chars")
  preferred <- intersect(preferred, names(vars))
  rest <- setdiff(names(vars), preferred)
  vars[, c(preferred, rest), drop = FALSE]
}

studio_theme <- bslib::bs_theme(
  version = 5,
  bg = "#f5f7fa",
  fg = "#1e293b",
  primary = "#0f3d5e",
  secondary = "#0d9488",
  success = "#15803d",
  warning = "#b45309",
  danger = "#b91c1c",
  base_font = '"PingFang SC", "Microsoft YaHei UI", "Microsoft YaHei", "Noto Sans SC", system-ui, -apple-system, "Segoe UI", sans-serif',
  heading_font = '"PingFang SC", "Microsoft YaHei UI", "Microsoft YaHei", "Noto Sans SC", system-ui, -apple-system, "Segoe UI", sans-serif',
  code_font = "Consolas, Courier New, monospace"
)

studio_copy_file <- function(from, to) {
  ensure_dir(dirname(to))
  ok <- file.copy(from, to, overwrite = TRUE)
  if (!isTRUE(ok) || !file.exists(to)) {
    stop("Could not copy a local static asset.")
  }
  invisible(to)
}

# Debian and Ubuntu builds of crosstalk and DT request filenames they do not ship.
# Higher-version html dependencies replace those requests with local files.
studio_asset_dependencies <- function() {
  deps <- list()
  strftime_src <- system.file("lib/strftime", package = "crosstalk")
  if (nzchar(strftime_src) &&
      !file.exists(file.path(strftime_src, "strftime-min.js")) &&
      file.exists(file.path(strftime_src, "strftime.min.js"))) {
    dest_dir <- file.path(tempdir(), "opensdtm-strftime")
    studio_copy_file(
      file.path(strftime_src, "strftime.min.js"),
      file.path(dest_dir, "strftime-min.js")
    )
    deps[[length(deps) + 1L]] <- htmltools::htmlDependency(
      name = "strftime",
      version = "9.9.9",
      src = c(file = dest_dir),
      script = "strftime-min.js",
      all_files = FALSE
    )
  }
  dt_src <- system.file("htmlwidgets/lib/datatables", package = "DT")
  dt_css <- file.path(dt_src, "css", "dataTables.bootstrap5.min.css")
  dt_js <- file.path(dt_src, "js", c("jquery.dataTables.min.js", "dataTables.bootstrap5.min.js"))
  if (nzchar(dt_src) && !file.exists(dt_css) && all(file.exists(dt_js))) {
    dest_dir <- file.path(tempdir(), "opensdtm-dt-bootstrap5")
    studio_copy_file(dt_js[[1L]], file.path(dest_dir, "js", basename(dt_js[[1L]])))
    studio_copy_file(dt_js[[2L]], file.path(dest_dir, "js", basename(dt_js[[2L]])))
    studio_copy_file(
      file.path(STUDIO_ROOT, "app", "www", "vendor", "dataTables.bootstrap5.css"),
      file.path(dest_dir, "css", "dataTables.bootstrap5.min.css")
    )
    deps[[length(deps) + 1L]] <- htmltools::htmlDependency(
      name = "dt-core-bootstrap5",
      version = "1.13.7",
      src = c(file = dest_dir),
      script = c("js/jquery.dataTables.min.js", "js/dataTables.bootstrap5.min.js"),
      stylesheet = "css/dataTables.bootstrap5.min.css",
      all_files = FALSE
    )
  }
  deps
}

studio_asset_header <- function() {
  hdr <- tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
    tags$script(src = "i18n.js")
  )
  deps <- studio_asset_dependencies()
  if (length(deps)) {
    hdr <- htmltools::attachDependencies(hdr, deps)
  }
  hdr
}

ui <- bslib::page_navbar(
  title = tags$span(
    class = "brand-lockup",
    tags$span(class = "brand-mark", "OS"),
    tags$span(
      class = "brand-text",
      tags$span(class = "brand-name", "OpenSDTM-R"),
      tags$span(class = "brand-sub", t_ui("brand.subtitle"))
    )
  ),
  id = "main_nav",
  selected = "Workbench Overview",
  window_title = tr("app.window_title", "zh"),
  theme = studio_theme,
  fillable = TRUE,
  gap = 0,
  padding = 0,
  navbar_options = bslib::navbar_options(
    bg = "#0f3d5e",
    theme = "dark",
    collapsible = TRUE,
    underline = TRUE
  ),
  header = studio_asset_header(),
  footer = tags$div(class = "studio-footer", t_ui("app.footer")),
  bslib::nav_panel(
    title = t_ui("nav.overview"),
    value = "Workbench Overview",
    tags$div(
      class = "studio-tab",
      tags$div(
        class = "page-intro",
        tags$div(
          tags$p(class = "eyebrow", t_ui("eye.overview")),
          tags$h1(t_ui("nav.overview")),
          tags$p(t_ui("p.overview"))
        )
      ),
      bslib::card(
        class = "control-card",
        fill = FALSE,
        bslib::card_body(
          class = "control-row",
          fill = FALSE,
          selectInput(
            "scenario", t_ui("lbl.scenario"),
            choices = scenario_choices("zh"),
            selected = "demo_clean",
            width = "360px"
          ),
          checkboxInput("double_run", t_ui("lbl.double_run"), value = TRUE),
          actionButton("run_pipeline", t_ui("btn.run_pipeline"), class = "btn-teal")
        )
      ),
      uiOutput("kpi_row"),
      tags$div(
        class = "section-grid",
        bslib::card(
          fill = FALSE,
          bslib::card_header(t_ui("card.domain_summary")),
          bslib::card_body(fill = FALSE, DT::DTOutput("domain_summary"))
        ),
        tags$div(
          class = "stack-grid",
          bslib::card(
            fill = FALSE,
            bslib::card_header(t_ui("card.highlights")),
            bslib::card_body(
              fill = FALSE,
              tags$ul(
                class = "highlight-list",
                tags$li(t_ui_html("hl.armnrs")),
                tags$li(t_ui_html("hl.rfstdtc")),
                tags$li(t_ui_html("hl.lobxfl")),
                tags$li(t_ui_html("hl.sv")),
                tags$li(t_ui_html("hl.role")),
                tags$li(t_ui_html("hl.ec")),
                tags$li(t_ui_html("hl.nd")),
                tags$li(t_ui_html("hl.clsig")),
                tags$li(t_ui_html("hl.ts"))
              )
            )
          ),
          bslib::card(
            fill = FALSE,
            bslib::card_header(t_ui("card.deliverables")),
            bslib::card_body(
              fill = FALSE,
              tags$p(class = "meta-line", t_ui("card.deliverables_help")),
              downloadButton("download_bundle", t_ui("btn.download_bundle"), class = "btn-navy")
            )
          )
        )
      )
    )
  ),
  bslib::nav_panel(
    title = t_ui("nav.edc"),
    value = "Synthetic EDC Lab",
    bslib::layout_sidebar(
      fillable = TRUE,
      sidebar = bslib::sidebar(
        width = 340,
        title = t_ui("side.generator"),
        numericInput("seed", t_ui("lbl.seed"), value = 20260101, step = 1),
        sliderInput("n_subjects", t_ui("lbl.subjects"), min = 6, max = 48, value = 24, step = 1, ticks = FALSE),
        tags$div(
          class = "quick-row",
          actionButton("faults_none", t_ui("btn.faults_none"), class = "btn-outline-secondary btn-sm"),
          actionButton("faults_all", t_ui("btn.faults_all"), class = "btn-outline-secondary btn-sm")
        ),
        tags$div(
          class = "fault-box",
          checkboxGroupInput(
            "faults", t_ui("lbl.faults"),
            choices = fault_choices("zh"),
            selected = character(0)
          )
        ),
        actionButton("generate_custom", t_ui("btn.generate"), class = "btn-teal")
      ),
      tags$div(
        class = "studio-pad",
        tags$div(
          class = "page-intro",
          tags$div(
            tags$p(class = "eyebrow", t_ui("eye.edc")),
            tags$h1(t_ui("nav.edc")),
            tags$p(t_ui("p.edc"))
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header(t_ui("card.raw_explorer")),
          bslib::card_body(
            fill = FALSE,
            tags$div(
              class = "filter-row",
              selectInput(
                "raw_table", t_ui("lbl.raw_table"),
                choices = raw_table_choices("zh"),
                selected = "DM_raw",
                width = "280px"
              ),
              downloadButton("download_raw", t_ui("btn.download_raw"))
            ),
            DT::DTOutput("raw_preview")
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header(t_ui("card.fault_manifest")),
          bslib::card_body(fill = FALSE, uiOutput("fault_manifest_panel"))
        )
      )
    )
  ),
  bslib::nav_panel(
    title = t_ui("nav.spec"),
    value = "Virtual Spec Explorer",
    tags$div(
      class = "studio-tab",
      tags$div(
        class = "page-intro",
        tags$div(
          tags$p(class = "eyebrow", t_ui("eye.spec")),
          tags$h1(t_ui("nav.spec")),
          tags$p(t_ui("p.spec"))
        ),
        tags$div(
          class = "toolbar",
          downloadButton("download_spec", t_ui("btn.download_spec"), class = "btn-navy"),
          downloadButton("download_metadata_zip", t_ui("btn.download_meta_zip"))
        )
      ),
      bslib::navset_card_underline(
        bslib::nav_panel(
          title = t_ui("tab.master"),
          value = "Master Spec",
          tags$div(
            class = "filter-row",
            selectInput(
              "spec_domain", t_ui("lbl.domain"),
              choices = choice_all(sort(unique(as.character(META$master_spec$Domain))), "zh"),
              selected = "All", width = "180px"
            ),
            selectInput(
              "spec_role", t_ui("lbl.role"),
              choices = role_choices("zh"),
              selected = "All", width = "220px"
            )
          ),
          DT::DTOutput("spec_master")
        ),
        bslib::nav_panel(
          title = t_ui("tab.datasets"),
          value = "Dataset Summary",
          DT::DTOutput("spec_datasets")
        ),
        bslib::nav_panel(
          title = t_ui("tab.codelist"),
          value = "Project Codelist",
          tags$div(
            class = "filter-row",
            selectInput(
              "code_domain", t_ui("lbl.domain"),
              choices = choice_all(sort(unique(as.character(META$codelist$Domain))), "zh"),
              selected = "All", width = "160px"
            ),
            selectInput(
              "code_list", t_ui("lbl.codelist"),
              choices = choice_all(sort(unique(as.character(META$codelist$Codelist))), "zh"),
              selected = "All", width = "220px"
            )
          ),
          DT::DTOutput("spec_codelist")
        ),
        bslib::nav_panel(
          title = t_ui("tab.tests"),
          value = "Finding Test Map",
          selectInput(
            "test_domain", t_ui("lbl.domain"),
            choices = choice_all(sort(unique(as.character(META$finding_test_map$Domain))), "zh"),
            selected = "All", width = "160px"
          ),
          DT::DTOutput("spec_tests")
        ),
        bslib::nav_panel(
          title = t_ui("tab.visits"),
          value = "Visits, Rules and SUPP",
          bslib::card(fill = FALSE, bslib::card_header(t_ui("card.visit_map")), bslib::card_body(fill = FALSE, DT::DTOutput("spec_visits"))),
          bslib::card(fill = FALSE, bslib::card_header(t_ui("card.domain_rules")), bslib::card_body(fill = FALSE, DT::DTOutput("spec_rules"))),
          bslib::card(fill = FALSE, bslib::card_header(t_ui("card.supp_def")), bslib::card_body(fill = FALSE, DT::DTOutput("spec_supp")))
        )
      )
    )
  ),
  bslib::nav_panel(
    title = t_ui("nav.xpt"),
    value = "SDTM 3.4 & XPT",
    tags$div(
      class = "studio-tab",
      tags$div(
        class = "page-intro",
        tags$div(
          tags$p(class = "eyebrow", t_ui("eye.xpt")),
          tags$h1(t_ui("nav.xpt")),
          tags$p(t_ui("p.xpt"))
        )
      ),
      bslib::card(
        fill = FALSE,
        bslib::card_body(
          fill = FALSE,
          tags$div(
            class = "filter-row",
            selectInput(
              "sdtm_dataset", t_ui("lbl.dataset"),
              choices = sdtm_dataset_choices("zh"),
              selected = "DM",
              width = "320px"
            ),
            tags$div(
              class = "toolbar",
              downloadButton("download_xpt", t_ui("btn.download_xpt"), class = "btn-navy"),
              downloadButton("download_xlsx", t_ui("btn.download_xlsx")),
              downloadButton("download_csv", t_ui("btn.download_csv"))
            )
          ),
          uiOutput("xpt_header"),
          tags$p(class = "meta-line", t_ui("xpt.label_note")),
          bslib::navset_card_underline(
            bslib::nav_panel(title = t_ui("tab.data"), value = "Data Preview", DT::DTOutput("xpt_data")),
            bslib::nav_panel(title = t_ui("tab.vars"), value = "Variable Metadata", DT::DTOutput("xpt_vars")),
            bslib::nav_panel(
              title = t_ui("tab.parity"),
              value = "Double-Run Parity",
              uiOutput("parity_note"),
              DT::DTOutput("xpt_parity")
            )
          )
        )
      )
    )
  ),
  bslib::nav_panel(
    title = t_ui("nav.qc"),
    value = "Automated QC",
    tags$div(
      class = "studio-tab",
      tags$div(
        class = "page-intro",
        tags$div(
          tags$p(class = "eyebrow", t_ui("eye.qc")),
          tags$h1(t_ui("nav.qc")),
          tags$p(t_ui("p.qc"))
        ),
        tags$div(
          class = "toolbar",
          downloadButton("dl_overall", t_ui("btn.dl_overall")),
          downloadButton("dl_domain", t_ui("btn.dl_domain")),
          downloadButton("dl_cross", t_ui("btn.dl_cross")),
          downloadButton("dl_supp", t_ui("btn.dl_supp")),
          downloadButton("dl_json", t_ui("btn.dl_json")),
          downloadButton("dl_html", t_ui("btn.dl_html"), class = "btn-navy")
        )
      ),
      uiOutput("qc_chart_panel"),
      bslib::card(
        fill = FALSE,
        bslib::card_header(t_ui("card.scorecard")),
        bslib::card_body(fill = FALSE, uiOutput("fault_score_panel"))
      ),
      bslib::card(
        fill = FALSE,
        bslib::card_header(t_ui("card.findings")),
        bslib::card_body(
          fill = FALSE,
          tags$div(
            class = "filter-row",
            selectInput(
              "qc_domain", t_ui("lbl.domain"),
              choices = choice_all(SDTM_DATASETS, "zh"),
              selected = "All", width = "160px"
            ),
            selectInput(
              "qc_severity", t_ui("lbl.severity"),
              choices = severity_choices("zh"),
              selected = "All", width = "150px"
            ),
            selectInput(
              "qc_category", t_ui("lbl.category"),
              choices = category_choices("zh"),
              selected = "All", width = "240px"
            )
          ),
          textOutput("finding_count"),
          DT::DTOutput("findings_table")
        )
      )
    )
  ),
  bslib::nav_panel(
    title = t_ui("nav.audit"),
    value = "CLI & De-ID Audit",
    tags$div(
      class = "studio-tab",
      tags$div(
        class = "page-intro",
        tags$div(
          tags$p(class = "eyebrow", t_ui("eye.audit")),
          tags$h1(t_ui("nav.audit")),
          tags$p(t_ui("p.audit"))
        )
      ),
      bslib::card(
        fill = FALSE,
        bslib::card_header(t_ui("card.deid")),
        bslib::card_body(
          fill = FALSE,
          actionButton("run_audit", t_ui("btn.audit"), class = "btn-teal"),
          uiOutput("audit_panel"),
          DT::DTOutput("audit_table")
        )
      ),
      bslib::card(
        fill = FALSE,
        bslib::card_header(t_ui("card.cli")),
        bslib::card_body(
          fill = FALSE,
          tags$div(
            class = "toolbar",
            tags$button(
              type = "button",
              class = "btn btn-outline-secondary btn-sm",
              onclick = paste0(
                "var el=document.getElementById('cli_command'); if(!el){return;} ",
                "var t=el.innerText||el.textContent||''; ",
                "if(navigator.clipboard&&navigator.clipboard.writeText){navigator.clipboard.writeText(t);} ",
                "else {var ta=document.createElement('textarea'); ta.value=t; document.body.appendChild(ta); ",
                "ta.select(); document.execCommand('copy'); document.body.removeChild(ta);}"
              ),
              t_ui("btn.copy")
            )
          ),
          tags$div(class = "cli-wrap", verbatimTextOutput("cli_command"))
        )
      ),
      bslib::card(
        fill = FALSE,
        bslib::card_header(t_ui("card.bundle")),
        bslib::card_body(
          fill = FALSE,
          tags$p(class = "meta-line", t_ui("card.bundle_help")),
          downloadButton("download_bundle_full", t_ui("btn.download_bundle_full"), class = "btn-navy")
        )
      )
    )
  ),
  bslib::nav_spacer(),
  bslib::nav_item(
    tags$div(
      class = "lang-switch",
      role = "group",
      "aria-label" = tr("lang.group", "zh"),
      tags$button(
        type = "button",
        class = "lang-btn is-active",
        "data-lang" = "zh",
        "aria-pressed" = "true",
        onclick = "Shiny.setInputValue('ui_lang','zh',{priority:'event'});",
        t_ui("lang.zh")
      ),
      tags$button(
        type = "button",
        class = "lang-btn",
        "data-lang" = "en",
        "aria-pressed" = "false",
        onclick = "Shiny.setInputValue('ui_lang','en',{priority:'event'});",
        t_ui("lang.en")
      )
    )
  )
)

server <- function(input, output, session) {
  state <- reactiveValues(bundles = PRELOAD, audit = NULL)
  lang <- reactiveVal("zh")

  active <- reactive({
    lng <- lang()
    id <- input$scenario
    req(id)
    bundles <- state$bundles
    validate(need(id %in% names(bundles), tr("val.scenario", lng)))
    bundles[[id]]
  })

  studio_keep <- function(id, allowed, fallback) {
    value <- isolate(input[[id]])
    if (is.null(value) || !length(value) || is.na(value[[1L]]) || !(as.character(value[[1L]]) %in% allowed)) {
      return(fallback)
    }
    as.character(value[[1L]])
  }

  studio_sync_choices <- function(lng) {
    bundles <- isolate(state$bundles)
    if (is.null(bundles)) {
      bundles <- PRELOAD
    }
    selected_scenario <- studio_keep("scenario", names(bundles), "demo_clean")
    updateSelectInput(
      session, "scenario",
      choices = scenario_choices(lng, "custom_run" %in% names(bundles)),
      selected = selected_scenario
    )
    faults_now <- isolate(input$faults)
    if (is.null(faults_now)) {
      faults_now <- character(0)
    }
    updateCheckboxGroupInput(
      session, "faults",
      choices = fault_choices(lng),
      selected = intersect(as.character(faults_now), as.character(FAULTS$Fault_ID))
    )
    updateSelectInput(
      session, "raw_table",
      choices = raw_table_choices(lng),
      selected = studio_keep("raw_table", RAW_TABLES, "DM_raw")
    )
    updateSelectInput(
      session, "sdtm_dataset",
      choices = sdtm_dataset_choices(lng),
      selected = studio_keep("sdtm_dataset", SDTM_DATASETS, "DM")
    )
    sync_all <- function(id, values) {
      values <- as.character(values)
      values <- values[nzchar(values)]
      updateSelectInput(
        session, id,
        choices = choice_all(values, lng),
        selected = studio_keep(id, c("All", values), "All")
      )
    }
    sync_all("spec_domain", sort(unique(as.character(META$master_spec$Domain))))
    roles <- sort(unique(as.character(META$master_spec$Role)))
    updateSelectInput(
      session, "spec_role",
      choices = role_choices(lng),
      selected = studio_keep("spec_role", c("All", roles), "All")
    )
    sync_all("code_domain", sort(unique(as.character(META$codelist$Domain))))
    codes <- sort(unique(as.character(META$codelist$Codelist)))
    updateSelectInput(
      session, "code_list",
      choices = choice_all(codes, lng),
      selected = studio_keep("code_list", c("All", codes), "All")
    )
    sync_all("test_domain", sort(unique(as.character(META$finding_test_map$Domain))))
    bundle <- bundles[[selected_scenario]]
    domains <- character(0)
    if (!is.null(bundle)) {
      domains <- sort(unique(c(
        as.character(bundle$domain_summary$Domain),
        as.character(bundle$findings$Domain)
      )))
      domains <- domains[nzchar(domains)]
    }
    sync_all("qc_domain", domains)
    updateSelectInput(
      session, "qc_severity",
      choices = severity_choices(lng),
      selected = studio_keep("qc_severity", c("All", "ERROR", "WARNING"), "All")
    )
    updateSelectInput(
      session, "qc_category",
      choices = category_choices(lng),
      selected = studio_keep("qc_category", c("All", as.character(QC_CATEGORIES)), "All")
    )
  }

  observeEvent(session$clientData$url_search, {
    search <- session$clientData$url_search
    if (is.null(search) || !nzchar(search)) {
      return()
    }
    query <- parseQueryString(search)
    requested <- query[["lang"]]
    if (length(requested) == 1L && requested %in% c("zh", "en") && !identical(requested, lang())) {
      lang(requested)
    }
  }, ignoreNULL = TRUE)

  observeEvent(input$ui_lang, {
    requested <- input$ui_lang
    if (length(requested) == 1L && requested %in% c("zh", "en") && !identical(unname(requested), lang())) {
      lang(unname(requested))
    }
  }, ignoreInit = TRUE)

  observeEvent(lang(), {
    lng <- lang()
    payload <- list(
      lang = lng,
      html_lang = if (identical(lng, "zh")) "zh-CN" else "en",
      title = tr("app.window_title", lng),
      dict = get_i18n_dict(lng)
    )
    session$sendCustomMessage("opensdtm_set_lang", payload)
    session$onFlushed(function() {
      session$sendCustomMessage("opensdtm_set_lang", payload)
    }, once = TRUE)
    studio_sync_choices(lng)
  }, ignoreInit = FALSE)

  observeEvent(input$faults_none, {
    updateCheckboxGroupInput(session, "faults", choices = fault_choices(lang()), selected = character(0))
  })

  observeEvent(input$faults_all, {
    updateCheckboxGroupInput(session, "faults", choices = fault_choices(lang()), selected = as.character(FAULTS$Fault_ID))
  })

  observeEvent(active(), {
    bundle <- active()
    lng <- lang()
    domains <- sort(unique(c(
      as.character(bundle$domain_summary$Domain),
      as.character(bundle$findings$Domain)
    )))
    domains <- domains[nzchar(domains)]
    selected <- isolate(input$qc_domain)
    if (is.null(selected) || !selected %in% c("All", domains)) {
      selected <- "All"
    }
    updateSelectInput(session, "qc_domain", choices = choice_all(domains, lng), selected = selected)
  })

  output$kpi_row <- renderUI({
    lng <- lang()
    bundle <- active()
    summary_df <- bundle$summary
    validate(need(is.data.frame(summary_df) && nrow(summary_df) >= 1L, tr("val.summary", lng)))
    datasets <- studio_int(summary_df$Datasets, length(SDTM_DATASETS))
    pass <- studio_int(summary_df$Double_Run_Pass)
    total <- studio_int(summary_df$Double_Run_Total)
    result <- studio_chr(summary_df$Double_Run_Result, "MISSING")
    parity_ok <- identical(result, "PASS") && pass == total && total == length(SDTM_DATASETS)
    errors <- studio_int(summary_df$Errors)
    warnings <- studio_int(summary_df$Warnings)
    qc_ok <- errors == 0L && warnings == 0L
    classes <- studio_int(summary_df$Fault_Classes)
    detected <- studio_int(summary_df$Fault_Detected)
    coverage <- studio_num(summary_df$Fault_Coverage_Pct)
    fault_ok <- classes == 0L || (detected == classes && !is.na(coverage) && abs(coverage - 100) < 0.05)
    bslib::layout_column_wrap(
      width = "240px",
      fill = FALSE,
      class = "kpi-row",
      bslib::value_box(
        title = tr("kpi.datasets.title", lng),
        value = datasets,
        showcase = fontawesome::fa("table", fill = "#ffffff", height = "2.1em"),
        theme = bslib::value_box_theme(bg = "#0f3d5e", fg = "#ffffff"),
        p(class = "kpi-sub", tr("kpi.datasets.caption", lng)),
        fill = FALSE
      ),
      bslib::value_box(
        title = tr("kpi.parity.title", lng),
        value = sprintf("%d/%d %s", pass, total, studio_lookup(result, "result.", lng)),
        showcase = fontawesome::fa("check-double", fill = "#ffffff", height = "2.1em"),
        theme = studio_theme_for(parity_ok),
        p(
          class = "kpi-sub",
          paste(
            tr("kpi.parity.caption", lng),
            tr(if (parity_ok) "kpi.badge.pass" else "kpi.badge.fail", lng),
            sep = " · "
          )
        ),
        fill = FALSE
      ),
      bslib::value_box(
        title = tr("kpi.qc.title", lng),
        value = studio_kpi_qc(summary_df, lng),
        showcase = fontawesome::fa("clipboard-check", fill = "#ffffff", height = "2.1em"),
        theme = studio_theme_for(qc_ok),
        p(class = "kpi-sub", tr(if (qc_ok) "kpi.badge.pass" else "kpi.badge.review", lng)),
        fill = FALSE
      ),
      bslib::value_box(
        title = tr("kpi.fault.title", lng),
        value = studio_kpi_fault(summary_df, lng),
        showcase = fontawesome::fa("list-check", fill = "#ffffff", height = "2.1em"),
        theme = if (classes == 0L) {
          bslib::value_box_theme(bg = "#0d9488", fg = "#ffffff")
        } else {
          studio_theme_for(fault_ok)
        },
        p(class = "kpi-sub", tr(if (classes == 0L || fault_ok) "kpi.badge.pass" else "kpi.badge.fail", lng)),
        fill = FALSE
      )
    )
  })

  output$domain_summary <- DT::renderDT({
    lng <- lang()
    bundle <- active()
    df <- bundle$domain_summary
    validate(need(is.data.frame(df) && nrow(df) > 0L, tr("val.domain", lng)))
    keep <- intersect(c("Domain", "Rows", "Errors", "Warnings", "Findings"), names(df))
    df <- df[, keep, drop = FALSE]
    for (col in setdiff(keep, "Domain")) {
      df[[col]] <- as.integer(df[[col]])
    }
    table <- studio_dt(df, page_len = 15L, lang = lng)
    if ("Errors" %in% names(df)) {
      table <- DT::formatStyle(
        table, studio_col_label("Errors", lng),
        color = DT::styleInterval(0, c("#166534", "#b91c1c")),
        fontWeight = "bold"
      )
    }
    table
  })

  bind_bundle_zip <- function(output_id) {
    output[[output_id]] <- downloadHandler(
      filename = function() {
        bundle <- active()
        paste0("OPEN-SDTM-001_", bundle$id, "_deliverables.zip")
      },
      content = function(file) {
        bundle <- active()
        rel <- studio_list_rel(bundle$out_dir, STUDIO_BUNDLE_DIRS)
        studio_zip_download(file, bundle$out_dir, rel)
      }
    )
  }
  bind_bundle_zip("download_bundle")
  bind_bundle_zip("download_bundle_full")

  output$raw_preview <- DT::renderDT({
    lng <- lang()
    bundle <- active()
    name <- input$raw_table
    req(name)
    csv_path <- file.path(bundle$raw_dir, "csv", paste0(name, ".csv"))
    xlsx_path <- file.path(bundle$raw_dir, "xlsx", paste0(name, ".xlsx"))
    validate(need(file.exists(csv_path) || file.exists(xlsx_path), tr("val.raw", lng)))
    df <- read_raw_table_file(if (file.exists(csv_path)) csv_path else "", xlsx_path)
    studio_dt(df, page_len = 12L, lang = lng)
  })

  output$fault_manifest_panel <- renderUI({
    lng <- lang()
    bundle <- active()
    df <- bundle$fault_manifest
    if (is.null(df) || !nrow(df)) {
      return(studio_note(tr("empty.no_faults.title", lng), tr("empty.no_faults.body", lng), "pass"))
    }
    DT::DTOutput("fault_manifest_table")
  })

  output$fault_manifest_table <- DT::renderDT({
    lng <- lang()
    bundle <- active()
    df <- bundle$fault_manifest
    req(is.data.frame(df), nrow(df) > 0L)
    studio_dt(df, page_len = 8L, lang = lng)
  })

  output$download_raw <- downloadHandler(
    filename = function() paste0(input$raw_table, ".xlsx"),
    content = function(file) {
      bundle <- active()
      src <- file.path(bundle$raw_dir, "xlsx", paste0(input$raw_table, ".xlsx"))
      studio_copy_download(src, file)
    }
  )

  filtered_spec <- reactive({
    df <- META$master_spec
    if (!is.null(input$spec_domain) && !identical(input$spec_domain, "All")) {
      df <- df[df$Domain == input$spec_domain, , drop = FALSE]
    }
    if (!is.null(input$spec_role) && !identical(input$spec_role, "All")) {
      df <- df[df$Role == input$spec_role, , drop = FALSE]
    }
    df
  })

  output$spec_master <- DT::renderDT({
    lng <- lang()
    studio_dt(filtered_spec(), page_len = 12L, lang = lng)
  })
  output$spec_datasets <- DT::renderDT({
    lng <- lang()
    studio_dt(META$dataset_summary, page_len = 29L, lang = lng)
  })

  output$spec_codelist <- DT::renderDT({
    lng <- lang()
    df <- META$codelist
    if (!is.null(input$code_domain) && !identical(input$code_domain, "All")) {
      df <- df[df$Domain == input$code_domain, , drop = FALSE]
    }
    if (!is.null(input$code_list) && !identical(input$code_list, "All")) {
      df <- df[df$Codelist == input$code_list, , drop = FALSE]
    }
    studio_dt(df, page_len = 12L, lang = lng)
  })

  output$spec_tests <- DT::renderDT({
    lng <- lang()
    df <- META$finding_test_map
    if (!is.null(input$test_domain) && !identical(input$test_domain, "All")) {
      df <- df[df$Domain == input$test_domain, , drop = FALSE]
    }
    studio_dt(df, page_len = 15L, lang = lng)
  })

  output$spec_visits <- DT::renderDT({
    lng <- lang()
    studio_dt(META$visit_epoch_map, page_len = 10L, lang = lng)
  })
  output$spec_rules <- DT::renderDT({
    lng <- lang()
    studio_dt(META$domain_rules, page_len = 12L, lang = lng)
  })
  output$spec_supp <- DT::renderDT({
    lng <- lang()
    studio_dt(META$supp_definitions, page_len = 15L, lang = lng)
  })

  output$download_spec <- downloadHandler(
    filename = function() "Virtual_SDTM_Spec.xlsx",
    content = function(file) {
      studio_copy_download(file.path(STUDIO_ROOT, "metadata", "Virtual_SDTM_Spec.xlsx"), file)
    }
  )

  output$download_metadata_zip <- downloadHandler(
    filename = function() "All_Virtual_Metadata.zip",
    content = function(file) {
      meta_dir <- file.path(STUDIO_ROOT, "metadata")
      files <- list.files(meta_dir, pattern = "\\.xlsx$", full.names = FALSE)
      studio_zip_download(file, meta_dir, files)
    }
  )

  current_xpt <- reactive({
    bundle <- active()
    name <- input$sdtm_dataset
    req(name)
    path <- studio_dataset_path(bundle$out_dir, name, "xpt")
    validate(need(file.exists(path), tr("val.xpt", lang())))
    info <- file.info(path)
    key <- paste(path, info$mtime, info$size, sep = "|")
    if (!is.null(.xpt_cache$key) && identical(.xpt_cache$key, key)) {
      return(.xpt_cache$parsed)
    }
    parsed <- studio_read_xpt(path, name, META$master_spec)
    .xpt_cache$key <- key
    .xpt_cache$parsed <- parsed
    parsed
  })

  output$xpt_header <- renderUI({
    lng <- lang()
    parsed <- current_xpt()
    name <- input$sdtm_dataset
    label <- parsed$label
    if (!nzchar(label)) {
      label <- tr("xpt.no_label", lng)
    }
    tags$div(
      class = "dataset-head",
      tags$h2(name),
      tags$span(class = "pill", label),
      tags$span(class = "meta-line", tr("xpt.shape", lng, nrow(parsed$data), ncol(parsed$data)))
    )
  })

  output$xpt_data <- DT::renderDT({
    lng <- lang()
    studio_dt(current_xpt()$data, page_len = 12L, lang = lng)
  })

  output$xpt_vars <- DT::renderDT({
    lng <- lang()
    vars <- studio_with_chinese_label(current_xpt()$variables, input$sdtm_dataset)
    if (!"Chinese_Label" %in% names(vars)) {
      stop("Chinese_Label is missing from the variable table.")
    }
    studio_dt(vars, page_len = 20L, lang = lng)
  })

  output$parity_note <- renderUI({
    lng <- lang()
    bundle <- active()
    compare <- bundle$double_run
    name <- input$sdtm_dataset
    if (is.null(compare) || !nrow(compare)) {
      return(studio_note(
        tr("empty.parity_missing.title", lng),
        tr("empty.parity_missing.body", lng),
        "neutral"
      ))
    }
    row <- compare[compare$Dataset == name, , drop = FALSE]
    if (!nrow(row)) {
      return(studio_note(
        tr("empty.parity_row.title", lng),
        tr("empty.parity_row.body", lng),
        "neutral"
      ))
    }
    tone <- if (identical(row$Result[[1L]], "PASS")) "ok" else "bad"
    tags$p(
      class = "meta-line",
      tags$span(class = paste("pill", tone), paste(name, studio_lookup(row$Result[[1L]], "result.", lng))),
      tr(
        "parity.line", lng,
        row$Run1_Rows[[1L]], row$Run1_Cols[[1L]],
        row$Run2_Rows[[1L]], row$Run2_Cols[[1L]],
        studio_lookup(row$Labels_Match[[1L]], "flag.", lng),
        studio_lookup(row$Values_Match[[1L]], "flag.", lng),
        studio_lookup(row$XPT_Roundtrip_OK[[1L]], "flag.", lng)
      )
    )
  })

  output$xpt_parity <- DT::renderDT({
    lng <- lang()
    bundle <- active()
    compare <- bundle$double_run
    validate(need(is.data.frame(compare) && nrow(compare) > 0L, tr("val.parity_empty", lng)))
    view <- compare
    for (col in c("Labels_Match", "Values_Match", "XPT_Roundtrip_OK")) {
      view[[col]] <- studio_lookup(view[[col]], "flag.", lng)
    }
    view$Result <- studio_lookup(view$Result, "result.", lng)
    studio_dt(view, page_len = 29L, lang = lng)
  })

  bind_dataset_download <- function(output_id, ext) {
    output[[output_id]] <- downloadHandler(
      filename = function() paste0(tolower(input$sdtm_dataset), ".", ext),
      content = function(file) {
        bundle <- active()
        src <- studio_dataset_path(bundle$out_dir, input$sdtm_dataset, ext)
        studio_copy_download(src, file)
      }
    )
  }
  bind_dataset_download("download_xpt", "xpt")
  bind_dataset_download("download_xlsx", "xlsx")
  bind_dataset_download("download_csv", "csv")

  output$qc_chart_panel <- renderUI({
    lng <- lang()
    bundle <- active()
    n <- nrow(bundle$findings)
    errors <- studio_int(bundle$summary$Errors)
    warnings <- studio_int(bundle$summary$Warnings)
    if (n == 0L) {
      return(studio_note(tr("empty.qc_pass.title", lng), tr("empty.qc_pass.body", lng), "pass"))
    }
    if (errors == 0L && warnings == 0L) {
      return(studio_note(
        tr("empty.qc_pass_rows.title", lng, errors, warnings),
        tr("empty.qc_pass_rows.body", lng),
        "pass"
      ))
    }
    bslib::layout_column_wrap(
      width = "460px",
      fill = FALSE,
      bslib::card(
        fill = FALSE,
        bslib::card_header(tr("card.findings_domain", lng)),
        bslib::card_body(fill = FALSE, plotly::plotlyOutput("qc_by_domain", height = "360px"))
      ),
      bslib::card(
        fill = FALSE,
        bslib::card_header(tr("card.findings_category", lng)),
        bslib::card_body(fill = FALSE, plotly::plotlyOutput("qc_by_category", height = "360px"))
      )
    )
  })

  output$qc_by_domain <- plotly::renderPlotly({
    lng <- lang()
    bundle <- active()
    req(nrow(bundle$findings) > 0L)
    long_df <- studio_qc_long(bundle$domain_summary, "Domain")
    names(long_df)[1] <- "Name"
    validate(need(any(long_df$N > 0), tr("val.domain_chart", lng)))
    studio_bar(long_df, horizontal = FALSE, lang = lng)
  })

  output$qc_by_category <- plotly::renderPlotly({
    lng <- lang()
    bundle <- active()
    req(nrow(bundle$findings) > 0L)
    long_df <- studio_qc_long(bundle$category_summary, "Category")
    names(long_df)[1] <- "Name"
    long_df$Name <- studio_lookup(long_df$Name, "cat.", lng)
    validate(need(any(long_df$N > 0), tr("val.category_chart", lng)))
    studio_bar(long_df, horizontal = TRUE, lang = lng)
  })

  output$fault_score_panel <- renderUI({
    lng <- lang()
    bundle <- active()
    card <- bundle$fault_scorecard
    if (is.null(card) || !is.data.frame(card) || !nrow(card)) {
      return(studio_note(tr("empty.score_clean.title", lng), tr("empty.score_clean.body", lng), "pass"))
    }
    DT::DTOutput("fault_scorecard")
  })

  output$fault_scorecard <- DT::renderDT({
    lng <- lang()
    bundle <- active()
    card <- bundle$fault_scorecard
    req(is.data.frame(card), nrow(card) > 0L)
    view <- card
    detected <- toupper(as.character(view$Detected)) == "Y"
    view$Detected <- ifelse(
      detected,
      paste0("<span class='badge-detect'>", tr("badge.detected", lng), "</span>"),
      paste0("<span class='badge-miss'>", tr("badge.miss", lng), "</span>")
    )
    studio_dt(view, page_len = 12L, escape = setdiff(names(view), "Detected"), lang = lng)
  })

  filtered_findings <- reactive({
    bundle <- active()
    df <- bundle$findings
    if (!is.null(input$qc_domain) && !identical(input$qc_domain, "All")) {
      df <- df[df$Domain == input$qc_domain, , drop = FALSE]
    }
    if (!is.null(input$qc_severity) && !identical(input$qc_severity, "All")) {
      df <- df[df$Severity == input$qc_severity, , drop = FALSE]
    }
    if (!is.null(input$qc_category) && !identical(input$qc_category, "All")) {
      df <- df[df$Category == input$qc_category, , drop = FALSE]
    }
    df
  })

  output$finding_count <- renderText({
    lng <- lang()
    bundle <- active()
    tr("findings.count", lng, nrow(filtered_findings()), nrow(bundle$findings))
  })

  output$findings_table <- DT::renderDT({
    lng <- lang()
    df <- filtered_findings()
    view <- df
    if (nrow(view)) {
      view$Severity <- studio_lookup(view$Severity, "sev.", lng)
      view$Status <- studio_lookup(view$Status, "status.", lng)
      view$Category <- studio_lookup(view$Category, "cat.", lng)
    }
    table <- studio_dt(if (nrow(view)) view else studio_prepare_findings(df), page_len = if (nrow(view)) 10L else 8L, lang = lng)
    if (!nrow(view) || !"Severity" %in% names(view)) {
      return(table)
    }
    DT::formatStyle(
      table, studio_col_label("Severity", lng),
      color = DT::styleEqual(
        c(tr("sev.ERROR", lng), tr("sev.WARNING", lng)),
        c("#b91c1c", "#b45309")
      ),
      fontWeight = "bold"
    )
  })

  bind_report <- function(output_id, file_name) {
    output[[output_id]] <- downloadHandler(
      filename = function() file_name,
      content = function(file) {
        bundle <- active()
        studio_copy_download(file.path(bundle$out_dir, "qc_reports", file_name), file)
      }
    )
  }
  bind_report("dl_overall", "Overall_QC_Summary.xlsx")
  bind_report("dl_domain", "Domain_QC_Detail.xlsx")
  bind_report("dl_cross", "Cross_Domain_QC.xlsx")
  bind_report("dl_supp", "SUPP_Validation_Report.xlsx")
  bind_report("dl_json", "qc_summary.json")
  bind_report("dl_html", "Overall_QC_Summary.html")

  output$cli_command <- renderText({
    lng <- lang()
    studio_cli_text(
      scenario_id = input$scenario,
      n_subjects = input$n_subjects,
      seed = input$seed,
      double_run = input$double_run,
      fault_ids = input$faults,
      fault_total = nrow(FAULTS),
      lang = lng
    )
  })

  output$audit_panel <- renderUI({
    lng <- lang()
    res <- state$audit
    if (is.null(res)) {
      return(studio_note(tr("empty.audit_idle.title", lng), tr("empty.audit_idle.body", lng), "neutral"))
    }
    status <- tr(if (isTRUE(res$passed)) "audit.PASS" else "audit.FAIL", lng)
    tone <- if (isTRUE(res$passed)) "pass" else "danger"
    tags$div(
      class = paste("state-card", tone),
      style = "margin-top:12px;",
      tags$h3(tr("audit.heading", lng, status)),
      tags$div(
        class = "audit-grid",
        tags$div(class = "audit-stat", tags$span(tr("audit.status", lng)), tags$strong(status)),
        tags$div(class = "audit-stat", tags$span(tr("audit.files", lng)), tags$strong(res$files_scanned)),
        tags$div(class = "audit-stat", tags$span(tr("audit.xlsx", lng)), tags$strong(res$xlsx_scanned)),
        tags$div(class = "audit-stat", tags$span(tr("audit.findings", lng)), tags$strong(nrow(res$findings))),
        tags$div(class = "audit-stat", tags$span(tr("audit.seconds", lng)), tags$strong(res$elapsed_sec))
      )
    )
  })

  output$audit_table <- DT::renderDT({
    lng <- lang()
    res <- state$audit
    req(!is.null(res), nrow(res$findings) > 0L)
    studio_dt(res$findings, page_len = 10L, lang = lng)
  })

  observeEvent(input$run_audit, {
    lng <- lang()
    shiny::withProgress(message = tr("prog.audit", lng), value = 0.2, {
      tryCatch({
        shiny::setProgress(0.35, detail = tr("prog.scanning", lng))
        started <- proc.time()
        res <- run_deid_audit(STUDIO_ROOT)
        res$elapsed_sec <- round(unname((proc.time() - started)[["elapsed"]]), 2)
        state$audit <- res
        shiny::setProgress(1, detail = tr(if (isTRUE(res$passed)) "audit.PASS" else "audit.FAIL", lng))
      }, error = function(e) {
        showNotification(studio_safe_error(e), type = "error", duration = 10)
      })
    })
  })

  observeEvent(input$run_pipeline, {
    bundle <- isolate(active())
    double_run <- isTRUE(input$double_run)
    lng <- isolate(lang())
    shiny::withProgress(message = tr("prog.pipeline", lng), value = 0.05, {
      tryCatch({
        qc <- studio_run_pipeline(
          raw_dir = bundle$raw_dir,
          out_dir = bundle$out_dir,
          scenario_id = bundle$id,
          double_run = double_run,
          lang = lng,
          progress = function(value, detail) shiny::setProgress(value, detail = detail)
        )
        updated <- state$bundles
        updated[[bundle$id]] <- studio_bundle_from_qc(
          bundle$id, bundle$label, bundle$raw_dir, bundle$out_dir, qc
        )
        state$bundles <- updated
        .xpt_cache$key <- NULL
        shiny::setProgress(1, detail = tr("prog.complete", lng))
        showNotification(
          tr("toast.pipeline", lng, bundle$id, studio_kpi_qc(qc$summary, lng)),
          type = "message",
          duration = 6
        )
      }, error = function(e) {
        showNotification(studio_safe_error(e), type = "error", duration = 12)
      })
    })
  })

  observeEvent(input$generate_custom, {
    n_subjects <- suppressWarnings(as.integer(input$n_subjects))
    seed <- suppressWarnings(as.integer(input$seed))
    lng <- lang()
    if (length(n_subjects) != 1L || is.na(n_subjects) || n_subjects < 6L || n_subjects > 48L) {
      showNotification(tr("toast.bad_n", lng), type = "error", duration = 8)
      return()
    }
    if (length(seed) != 1L || is.na(seed)) {
      showNotification(tr("toast.bad_seed", lng), type = "error", duration = 8)
      return()
    }
    fault_ids <- input$faults
    if (is.null(fault_ids)) {
      fault_ids <- character(0)
    }
    double_run <- isTRUE(input$double_run)
    shiny::withProgress(message = tr("prog.custom", lng), value = 0.05, {
      tryCatch({
        workspace <- file.path(tempdir(), "custom_run")
        if (dir.exists(workspace)) {
          unlink(workspace, recursive = TRUE, force = TRUE)
        }
        raw_dir <- file.path(workspace, "raw")
        out_dir <- file.path(workspace, "output")
        shiny::setProgress(0.12, detail = tr("prog.generating", lng))
        generate_synthetic_edc(
          output_dir = raw_dir,
          n_subjects = n_subjects,
          seed = seed,
          inject_faults = fault_ids,
          root = STUDIO_ROOT
        )
        qc <- studio_run_pipeline(
          raw_dir = raw_dir,
          out_dir = out_dir,
          scenario_id = "custom_run",
          double_run = double_run,
          lang = lng,
          progress = function(value, detail) shiny::setProgress(value, detail = detail)
        )
        updated <- state$bundles
        updated[["custom_run"]] <- studio_bundle_from_qc(
          "custom_run",
          tr("scenario.custom_run", lng),
          raw_dir,
          out_dir,
          qc
        )
        state$bundles <- updated
        .xpt_cache$key <- NULL
        updateSelectInput(
          session, "scenario",
          choices = scenario_choices(lng, include_custom = TRUE),
          selected = "custom_run"
        )
        shiny::setProgress(1, detail = tr("prog.complete", lng))
        showNotification(
          tr("toast.custom", lng, n_subjects, length(fault_ids), studio_kpi_qc(qc$summary, lng)),
          type = "message",
          duration = 8
        )
      }, error = function(e) {
        showNotification(studio_safe_error(e), type = "error", duration = 12)
      })
    })
  })
}

shiny::shinyApp(ui = ui, server = server)
