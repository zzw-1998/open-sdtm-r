# One-command OpenSDTM-R runner: metadata, synthetic EDC, SDTM conversion, QC, and de-identification.

.find_cli_root <- function() {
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
      if (file.exists(file.path(cur, "R", "00_utils.R"))) {
        return(cur)
      }
      parent <- dirname(cur)
      if (identical(parent, cur)) {
        break
      }
      cur <- parent
    }
  }
  stop("Cannot locate the project root.")
}

.cli_root <- .find_cli_root()
source(file.path(.cli_root, "R", "01_build_virtual_spec.R"), encoding = "UTF-8")
source(file.path(.cli_root, "R", "02_generate_synthetic_edc.R"), encoding = "UTF-8")
source(file.path(.cli_root, "R", "05_run_sdtm_pipeline.R"), encoding = "UTF-8")
source(file.path(.cli_root, "R", "06_qc_engine.R"), encoding = "UTF-8")
source(file.path(.cli_root, "R", "07_export_qc_reports.R"), encoding = "UTF-8")
source(file.path(.cli_root, "R", "08_deid_audit.R"), encoding = "UTF-8")

.parse_cli_bool <- function(value, flag) {
  token <- tolower(trimws(as.character(value)))
  if (token %in% c("true", "t", "yes", "y", "1")) {
    return(TRUE)
  }
  if (token %in% c("false", "f", "no", "n", "0")) {
    return(FALSE)
  }
  stop(flag, " expects true or false.")
}

parse_cli_args <- function(args) {
  out <- list(
    scenario = "both",
    n_subjects = 24L,
    seed = 20260101L,
    skip_spec = FALSE,
    skip_gen = FALSE,
    double_run = TRUE,
    audit = TRUE
  )
  if (!length(args)) {
    return(out)
  }
  flags <- c(
    "--scenario", "--n-subjects", "--seed", "--skip-spec", "--skip-gen",
    "--double-run", "--audit"
  )
  i <- 1L
  while (i <= length(args)) {
    key <- args[[i]]
    if (!key %in% flags) {
      stop("Unknown argument: ", key)
    }
    if (key %in% c("--skip-spec", "--skip-gen")) {
      field <- if (key == "--skip-spec") "skip_spec" else "skip_gen"
      out[[field]] <- TRUE
      i <- i + 1L
      next
    }
    if (i == length(args)) {
      stop("Missing value for ", key)
    }
    value <- args[[i + 1L]]
    if (startsWith(value, "--")) {
      stop("Missing value for ", key)
    }
    if (key == "--scenario") {
      scenario <- tolower(value)
      if (!scenario %in% c("clean", "stress", "both")) {
        stop("--scenario expects clean, stress, or both.")
      }
      out$scenario <- scenario
    } else if (key == "--n-subjects") {
      n <- suppressWarnings(as.integer(value))
      if (length(n) != 1L || is.na(n) || n < 1L) {
        stop("--n-subjects expects a positive integer.")
      }
      out$n_subjects <- n
    } else if (key == "--seed") {
      seed <- suppressWarnings(as.integer(value))
      if (length(seed) != 1L || is.na(seed)) {
        stop("--seed expects an integer.")
      }
      out$seed <- seed
    } else if (key == "--double-run") {
      out$double_run <- .parse_cli_bool(value, "--double-run")
    } else if (key == "--audit") {
      out$audit <- .parse_cli_bool(value, "--audit")
    }
    i <- i + 2L
  }
  out
}

.cli_scenarios <- function(scenario) {
  if (identical(scenario, "clean")) {
    return("demo_clean")
  }
  if (identical(scenario, "stress")) {
    return("demo_qc_stress")
  }
  c("demo_clean", "demo_qc_stress")
}

run_opensdtm <- function(scenario = "both", n_subjects = 24L, seed = 20260101L,
                         skip_spec = FALSE, skip_gen = FALSE,
                         double_run = TRUE, audit = TRUE,
                         root = get_project_root(),
                         artifact_root = NULL) {
  scenario <- tolower(as.character(scenario))
  if (!scenario %in% c("clean", "stress", "both")) {
    stop("scenario expects clean, stress, or both.")
  }
  n_subjects <- as.integer(n_subjects)
  seed <- as.integer(seed)
  if (length(n_subjects) != 1L || is.na(n_subjects) || n_subjects < 1L) {
    stop("n_subjects expects a positive integer.")
  }
  if (length(seed) != 1L || is.na(seed)) {
    stop("seed expects an integer.")
  }
  failures <- character(0)
  scenario_results <- list()
  write_root <- root
  if (!is.null(artifact_root)) {
    if (length(artifact_root) != 1L || is.na(artifact_root) || !nzchar(as.character(artifact_root))) {
      stop("artifact_root must be a single path.")
    }
    write_root <- ensure_dir(as.character(artifact_root))
    norm_repo <- tryCatch(normalizePath(root, winslash = "/", mustWork = TRUE), error = function(e) "")
    norm_write <- tryCatch(normalizePath(write_root, winslash = "/", mustWork = TRUE), error = function(e) "")
    if (nzchar(norm_repo) && identical(norm_write, norm_repo)) {
      stop("artifact_root must not be the project root.")
    }
  }
  if (!isTRUE(skip_spec)) {
    build_all_virtual_metadata(write_root)
  }
  for (name in .cli_scenarios(scenario)) {
    raw_dir <- file.path(write_root, "data", name)
    out_dir <- file.path(write_root, "output", name)
    if (!isTRUE(skip_gen)) {
      faults <- if (identical(name, "demo_qc_stress")) "ALL" else character(0)
      generate_synthetic_edc(
        output_dir = raw_dir,
        n_subjects = n_subjects,
        seed = seed,
        inject_faults = faults,
        root = write_root
      )
    }
    run_sdtm_pipeline(
      raw_dir = raw_dir,
      out_dir = out_dir,
      root = write_root,
      double_run = isTRUE(double_run),
      scenario_name = name
    )
    qc <- run_sdtm_qc(out_dir, raw_dir, root = write_root, run_label = name)
    export_qc_reports(qc, out_dir, root = write_root)
    scenario_results[[name]] <- qc
    summary_df <- qc$summary
    log_msg(
      "INFO", "CLI",
      paste(
        name,
        "errors", summary_df$Errors,
        "warnings", summary_df$Warnings,
        "double-run", summary_df$Double_Run_Pass, "/", summary_df$Double_Run_Total,
        summary_df$Double_Run_Result
      )
    )
    if (isTRUE(double_run)) {
      if (!identical(summary_df$Double_Run_Result, "PASS") ||
          !identical(as.integer(summary_df$Double_Run_Pass), length(SDTM_DATASETS)) ||
          !identical(as.integer(summary_df$Double_Run_Total), length(SDTM_DATASETS))) {
        failures <- c(failures, paste(name, "double-run did not pass for all datasets."))
      }
    }
    if (identical(name, "demo_clean")) {
      if (as.integer(summary_df$Errors) != 0L || as.integer(summary_df$Warnings) != 0L) {
        failures <- c(
          failures,
          paste0(
            "demo_clean QC expected 0 errors and 0 warnings, got ",
            summary_df$Errors, " errors and ", summary_df$Warnings, " warnings."
          )
        )
      }
    }
    if (identical(name, "demo_qc_stress")) {
      expected_n <- nrow(get_available_faults())
      card <- qc$fault_scorecard
      detected <- if (is.null(card)) 0L else sum(card$Detected == "Y")
      coverage <- if (is.null(card) || !nrow(card)) NA_real_ else {
        round(100 * sum(card$Matched_Rows) / sum(card$Injected_Rows), 1)
      }
      log_msg(
        "INFO", "CLI",
        paste("demo_qc_stress faults", detected, "/", expected_n, "coverage", coverage)
      )
      if (is.null(card) || nrow(card) != expected_n || detected != expected_n ||
          is.na(coverage) || abs(coverage - 100) > 0.05) {
        failures <- c(
          failures,
          paste0(
            "demo_qc_stress fault scorecard expected ", expected_n,
            "/", expected_n, " at 100% coverage."
          )
        )
      }
    }
  }
  audit_res <- NULL
  if (isTRUE(audit)) {
    audit_res <- run_deid_audit(root)
    if (!isTRUE(audit_res$passed) || nrow(audit_res$findings) != 0L) {
      failures <- c(failures, "De-identification audit did not pass.")
    }
  }
  if (length(failures)) {
    for (msg in failures) {
      log_msg("ERROR", "CLI", msg)
    }
  } else {
    log_msg("INFO", "CLI", "All requested checks passed.")
  }
  list(
    ok = length(failures) == 0L,
    failures = failures,
    scenarios = scenario_results,
    audit = audit_res
  )
}

.is_direct_cli <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (!length(file_args)) {
    return(FALSE)
  }
  grepl("run_all_cli\\.R$", sub("^--file=", "", file_args[[1L]]))
}

if (.is_direct_cli()) {
  options(warn = 1)
  status <- 1L
  warns <- character(0)
  tryCatch(
    withCallingHandlers(
      {
        opts <- parse_cli_args(commandArgs(trailingOnly = TRUE))
        result <- do.call(run_opensdtm, opts)
        status <- if (isTRUE(result$ok) && !length(warns)) 0L else 1L
      },
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        log_msg("ERROR", "CLI", paste("Unhandled warning:", conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      log_msg("ERROR", "CLI", conditionMessage(e))
      status <<- 1L
    }
  )
  quit(save = "no", status = status)
}
