# End-to-end acceptance checks for the SDTMIG 3.4 / SDTM 2.0 studio.

.find_test_root <- function() {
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
      if (file.exists(file.path(cur, "scripts", "run_all_cli.R"))) {
        return(cur)
      }
      parent <- dirname(cur)
      if (identical(parent, cur)) {
        break
      }
      cur <- parent
    }
  }
  stop("Cannot locate scripts/run_all_cli.R.")
}

.test_root <- .find_test_root()
source(file.path(.test_root, "scripts", "run_all_cli.R"), encoding = "UTF-8")

.report_files <- c(
  "Overall_QC_Summary.xlsx",
  "Domain_QC_Detail.xlsx",
  "Cross_Domain_QC.xlsx",
  "SUPP_Validation_Report.xlsx",
  "ALL_findings.csv",
  "qc_summary.json",
  "Overall_QC_Summary.html"
)

.assert_xpt_v5 <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  hdr <- rawToChar(readBin(con, "raw", 80L))
  grepl("LIBRARY HEADER RECORD", hdr, fixed = TRUE)
}

.verify_metadata <- function(root, failures) {
  meta <- load_virtual_metadata(root)
  spec <- meta$master_spec
  datasets <- unique(spec$Dataset)
  if (length(datasets) != 29L) {
    failures <- c(failures, paste("Metadata has", length(datasets), "datasets; expected 29."))
  }
  if (nrow(spec) < 440L) {
    failures <- c(failures, paste("Metadata has", nrow(spec), "variables; expected at least 440."))
  }
  overview <- meta$study_overview
  value_of <- function(parameter) {
    overview$Value[overview$Parameter == parameter][[1L]]
  }
  if (!identical(value_of("SDTM Version"), "2.0") || !identical(value_of("SDTMIG Version"), "3.4")) {
    failures <- c(failures, "Study overview is not SDTM 2.0 / SDTMIG 3.4.")
  }
  if (!grepl("3\\.4", value_of("Standard Version")) || !grepl("2\\.0", value_of("Standard Version"))) {
    failures <- c(failures, "Standard Version is not SDTMIG 3.4 / SDTM 2.0.")
  }
  labels <- c(spec$Variable_Label, unique(spec$Dataset_Label))
  label_bytes <- nchar(labels, type = "bytes", allowNA = TRUE)
  if (any(is.na(label_bytes) | label_bytes > 40L)) {
    failures <- c(failures, "A metadata label exceeds the XPT v5 40-character limit.")
  }
  failures
}

.verify_transport <- function(root, failures) {
  for (name in c("demo_clean", "demo_qc_stress")) {
    files <- c(
      list.files(file.path(root, "output", name, "sdtm", "xpt"), pattern = "\\.xpt$", full.names = TRUE),
      list.files(file.path(root, "output", name, "supp", "xpt"), pattern = "\\.xpt$", full.names = TRUE)
    )
    if (length(files) != length(SDTM_DATASETS)) {
      failures <- c(failures, paste(name, "has", length(files), "XPT files; expected 29."))
      next
    }
    bad <- files[!vapply(files, .assert_xpt_v5, logical(1))]
    if (length(bad)) {
      failures <- c(failures, paste(name, "has an XPT file that is not version 5."))
    }
  }
  failures
}

.verify_reports <- function(root, failures) {
  for (name in c("demo_clean", "demo_qc_stress")) {
    report_dir <- file.path(root, "output", name, "qc_reports")
    for (file_name in .report_files) {
      path <- file.path(report_dir, file_name)
      info <- file.info(path)
      if (!isTRUE(info$size > 0)) {
        failures <- c(failures, paste(name, "is missing a non-empty", file_name))
      }
    }
    html_path <- file.path(report_dir, "Overall_QC_Summary.html")
    if (file.exists(html_path)) {
      html <- paste(readLines(html_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      if (grepl("https?://", html)) {
        failures <- c(failures, paste(name, "HTML dashboard references an external URL."))
      }
    }
    json_path <- file.path(report_dir, "qc_summary.json")
    if (!file.exists(json_path)) {
      next
    }
    js <- jsonlite::fromJSON(json_path)
    if (identical(name, "demo_clean")) {
      if (!identical(as.integer(js$errors), 0L) || !identical(as.integer(js$warnings), 0L)) {
        failures <- c(failures, "demo_clean qc_summary.json is not 0 errors and 0 warnings.")
      }
    }
    if (!identical(as.character(js$double_run_result), "PASS") ||
        !identical(as.integer(js$double_run_pass), 29L) ||
        !identical(as.integer(js$double_run_total), 29L)) {
      failures <- c(failures, paste(name, "double-run in qc_summary.json is not 29/29 PASS."))
    }
    if (identical(name, "demo_qc_stress")) {
      card <- as.data.frame(js$fault_scorecard, stringsAsFactors = FALSE)
      coverage <- suppressWarnings(as.numeric(card$Coverage_Pct))
      if (nrow(card) != 12L || !all(card$Detected == "Y") || !all(coverage == 100)) {
        failures <- c(failures, "demo_qc_stress fault scorecard is not 12/12 at 100% coverage.")
      }
    }
  }
  failures
}

.verify_deid <- function(root, failures) {
  audit <- run_deid_audit(root)
  if (!isTRUE(audit$passed) || nrow(audit$findings) != 0L) {
    failures <- c(failures, paste("De-identification audit failed with", nrow(audit$findings), "finding(s)."))
  }
  failures
}

.xpt_ascii_problem <- function(df) {
  problems <- character(0)
  for (nm in names(df)) {
    col <- df[[nm]]
    if (is.character(col) && contains_non_ascii(col)) {
      problems <- c(problems, nm)
    }
  }
  if (contains_non_ascii(names(df))) {
    problems <- c(problems, "column name")
  }
  labels <- labelled::var_label(df)
  if (length(labels)) {
    lab <- vapply(labels, function(z) {
      if (is.null(z) || length(z) != 1L || is.na(z)) "" else as.character(z)
    }, character(1))
    if (contains_non_ascii(lab)) {
      problems <- c(problems, "variable label")
    }
  }
  ds <- attr(df, "label", exact = TRUE)
  if (is.character(ds) && contains_non_ascii(ds)) {
    problems <- c(problems, "dataset label")
  }
  unique(problems)
}

.verify_xpt_ascii <- function(root, failures) {
  for (name in c("demo_clean", "demo_qc_stress")) {
    files <- c(
      list.files(file.path(root, "output", name, "sdtm", "xpt"), pattern = "\\.xpt$", full.names = TRUE),
      list.files(file.path(root, "output", name, "supp", "xpt"), pattern = "\\.xpt$", full.names = TRUE)
    )
    for (path in files) {
      df <- tryCatch(haven::read_xpt(path), error = function(e) NULL)
      if (is.null(df)) {
        failures <- c(failures, paste(name, "could not be read:", basename(path)))
        next
      }
      problems <- .xpt_ascii_problem(df)
      if (length(problems)) {
        failures <- c(failures, paste(
          name, basename(path), "is not ASCII in:", paste(problems, collapse = ", ")
        ))
      }
    }
  }
  failures
}

.verify_screen_failure <- function(root, failures) {
  path <- file.path(root, "output", "demo_clean", "sdtm", "xpt", "dm.xpt")
  dm <- tryCatch(haven::read_xpt(path), error = function(e) NULL)
  if (is.null(dm) || !all(c("ARMNRS", "RFSTDTC", "RFXSTDTC") %in% names(dm))) {
    return(c(failures, "demo_clean DM could not be checked for screen-failure reference dates."))
  }
  arm <- toupper(trimws(as.character(dm$ARMNRS)))
  arm[is.na(arm)] <- ""
  sf <- arm == "SCREEN FAILURE"
  if (sum(sf) != 3L) {
    failures <- c(failures, paste("demo_clean DM has", sum(sf), "screen-failure rows; expected 3."))
  }
  blankish <- function(x) {
    y <- as.character(x)
    y[is.na(y)] <- ""
    trimws(y)
  }
  if (any(nzchar(blankish(dm$RFSTDTC)[sf]))) {
    failures <- c(failures, "A screen-failure subject has DM.RFSTDTC populated.")
  }
  if (any(nzchar(blankish(dm$RFXSTDTC)[sf]))) {
    failures <- c(failures, "A screen-failure subject has DM.RFXSTDTC populated.")
  }
  failures
}

.work_rel <- function(path, work) {
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  work <- normalizePath(work, winslash = "/", mustWork = TRUE)
  prefix <- if (endsWith(work, "/")) work else paste0(work, "/")
  substring(path, nchar(prefix) + 1L)
}

.workbook_sheets <- function(path) {
  sheets <- openxlsx::getSheetNames(path)
  out <- lapply(sheets, function(sheet) read_metadata_sheet(path, sheet))
  names(out) <- sheets
  out
}

.sheet_same <- function(a, b) {
  if (!identical(names(a), names(b)) || !identical(nrow(a), nrow(b))) {
    return(FALSE)
  }
  for (nm in names(a)) {
    if (!identical(blank_chr(a[[nm]]), blank_chr(b[[nm]]))) {
      return(FALSE)
    }
  }
  TRUE
}

.verify_saved_baselines <- function(repo, work, failures) {
  refresh <- paste(
    "Refresh saved scenarios with: Rscript scripts/run_all_cli.R",
    "--scenario both --n-subjects 24 --seed 20260101 --double-run true --audit true.",
    "verify_all.R does not modify data/ or metadata/."
  )
  for (rel_root in c("metadata", "data")) {
    fresh_dir <- file.path(work, rel_root)
    if (!dir.exists(fresh_dir)) {
      failures <- c(failures, paste("Fresh generation is missing", rel_root))
      next
    }
    csv_files <- list.files(fresh_dir, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    for (path in csv_files) {
      rel <- .work_rel(path, work)
      committed <- file.path(repo, rel)
      if (!file.exists(committed)) {
        failures <- c(failures, paste("Committed baseline is missing", rel, refresh))
        next
      }
      left <- readBin(path, "raw", file.info(path)$size)
      right <- readBin(committed, "raw", file.info(committed)$size)
      if (!identical(left, right)) {
        failures <- c(failures, paste("Committed", rel, "differs from a fresh generation.", refresh))
      }
    }
    xlsx_files <- list.files(fresh_dir, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    for (path in xlsx_files) {
      rel <- .work_rel(path, work)
      committed <- file.path(repo, rel)
      if (!file.exists(committed)) {
        failures <- c(failures, paste("Committed workbook is missing", rel, refresh))
        next
      }
      left <- tryCatch(.workbook_sheets(path), error = function(e) NULL)
      right <- tryCatch(.workbook_sheets(committed), error = function(e) NULL)
      same <- !is.null(left) && !is.null(right) && identical(names(left), names(right))
      if (same) {
        for (sheet in names(left)) {
          if (!.sheet_same(left[[sheet]], right[[sheet]])) {
            same <- FALSE
          }
        }
      }
      if (!same) {
        failures <- c(failures, paste("Committed workbook", rel, "differs from a fresh generation.", refresh))
      }
    }
  }
  failures
}

.verify_deid_bypass <- function(failures) {
  src <- file.path(get_project_root(), "R", "08_deid_audit.R")
  lines <- readLines(src, warn = FALSE, encoding = "UTF-8")
  if (any(grepl("deid-pattern", lines, fixed = TRUE))) {
    failures <- c(failures, "The de-identification audit still exempts tagged lines.")
  }
  probe <- tempfile(pattern = "opensdtm_deid_probe_")
  dir.create(file.path(probe, "R"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(probe, recursive = TRUE, force = TRUE), add = TRUE)
  probe_line <- paste0("path <- \"", "Z:", "/", "not-real", "\" # deid-pattern")
  writeLines(probe_line, file.path(probe, "R", "08_deid_audit.R"))
  # Addresses are assembled so this source file does not contain a full email.
  emails <- c(
    paste0("audit", ".probe@", "mail", ".test"),
    paste0("qc", ".gate@", "example", ".invalid"),
    paste0("studio", ".notice@", "opensdtm", ".test"),
    paste0("deid", ".check@", "sub.example", ".test")
  )
  writeLines(emails, file.path(probe, "positive.md"))
  writeLines(
    c(
      "See https://example.invalid/assets/app.js for a URL.",
      "resolved left-pad@1.2.3",
      "git+https://example.test/pkg.git",
      "registry.example.test/pkg/-/pkg-1.0.0.tgz"
    ),
    file.path(probe, "negative.md")
  )
  audit <- NULL
  invisible(capture.output(audit <- run_deid_audit(probe)))
  if (is.null(audit) || isTRUE(audit$passed) || nrow(audit$findings) < 1L) {
    failures <- c(failures, "The de-identification audit ignored a drive path on a tagged line.")
  } else {
    drive <- audit$findings[audit$findings$Rule == "DRIVE-PATH", , drop = FALSE]
    if (!nrow(drive)) {
      failures <- c(failures, "The de-identification audit ignored a drive path on a tagged line.")
    }
    email_hits <- audit$findings[audit$findings$Rule == "EMAIL", , drop = FALSE]
    caught <- email_hits[email_hits$File == "positive.md", , drop = FALSE]
    if (nrow(caught) < length(emails)) {
      failures <- c(failures, paste(
        "The de-identification audit caught", nrow(caught),
        "of", length(emails), "probe email addresses."
      ))
    }
    missed_guard <- email_hits[email_hits$File == "negative.md", , drop = FALSE]
    if (nrow(missed_guard)) {
      failures <- c(failures, "The de-identification audit flagged URL or package-version text as an email.")
    }
  }
  failures
}

run_verify_all <- function(root = get_project_root()) {
  failures <- character(0)
  warns <- character(0)
  work <- file.path(root, "output", "verify-work")
  if (dir.exists(work)) {
    unlink(work, recursive = TRUE, force = TRUE)
  }
  result <- withCallingHandlers(
    tryCatch(
      run_opensdtm(
        scenario = "both",
        n_subjects = 24L,
        seed = 20260101L,
        skip_spec = FALSE,
        skip_gen = FALSE,
        double_run = TRUE,
        audit = FALSE,
        root = root,
        artifact_root = work
      ),
      error = function(e) {
        failures <<- c(failures, paste("Pipeline error:", conditionMessage(e)))
        NULL
      }
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (length(warns)) {
    failures <- c(failures, paste("Unhandled warning:", warns[[1L]]))
  }
  if (is.null(result) || !isTRUE(result$ok)) {
    failures <- c(failures, "run_opensdtm did not return ok=TRUE.")
  }
  failures <- .verify_metadata(work, failures)
  failures <- .verify_transport(work, failures)
  failures <- .verify_reports(work, failures)
  failures <- .verify_xpt_ascii(work, failures)
  failures <- .verify_screen_failure(work, failures)
  failures <- .verify_saved_baselines(root, work, failures)
  failures <- .verify_deid(root, failures)
  failures <- .verify_deid_bypass(failures)
  failures <- unique(failures)
  if (length(failures)) {
    for (msg in failures) {
      log_msg("ERROR", "VERIFY", msg)
    }
    return(list(ok = FALSE, failures = failures))
  }
  log_msg("INFO", "VERIFY", "All acceptance gates passed.")
  list(ok = TRUE, failures = character(0))
}

.is_direct_verify <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (!length(file_args)) {
    return(FALSE)
  }
  grepl("verify_all\\.R$", sub("^--file=", "", file_args[[1L]]))
}

if (.is_direct_verify()) {
  options(warn = 1)
  verified <- run_verify_all()
  quit(save = "no", status = if (isTRUE(verified$ok)) 0L else 1L)
}
