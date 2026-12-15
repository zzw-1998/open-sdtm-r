# Unified SDTMIG 3.4 / SDTM 2.0 QC engine.
# Findings are produced only for failures. A clean study returns zero rows.

if (!exists("load_virtual_metadata", mode = "function")) {
  .qc_source_framework <- function() {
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
  .qc_source_framework()
  rm(.qc_source_framework)
}

QC_MODULE <- "R/06_qc_engine.R"
QC_COLUMNS <- c(
  "Check_ID", "Domain", "Severity", "Category", "USUBJID", "Record_Key",
  "Variable", "Source_Value", "Target_Value", "Expected_Rule", "Message",
  "Suggested_Action", "Program_Module", "Status"
)
QC_CATEGORIES <- c(
  "STRUCTURE", "KEY", "PLACEHOLDER", "DATETIME", "CONTROLLED_TERMINOLOGY",
  "LOGIC", "EC_EX", "SUPP", "CROSS_DOMAIN"
)
QC_DOUBLE_RUN_COLUMNS <- c(
  "Dataset", "Run1_Rows", "Run2_Rows", "Run1_Cols", "Run2_Cols",
  "Labels_Match", "Values_Match", "XPT_Roundtrip_OK", "Result"
)
QC_SCORECARD_COLUMNS <- c(
  "Fault_ID", "Expected_Check_ID", "Injected_Rows", "Matched_Rows",
  "Finding_Count", "Detected", "Coverage_Pct"
)

qc_ensure_packages <- function() {
  needed <- c("haven", "labelled")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Required packages are not installed: ", paste(missing, collapse = ", "), ".")
  }
  suppressPackageStartupMessages(suppressWarnings({
    loadNamespace("haven")
    loadNamespace("labelled")
  }))
  invisible(TRUE)
}

qc_empty <- function() {
  stats::setNames(
    data.frame(
      matrix(character(0), nrow = 0L, ncol = length(QC_COLUMNS)),
      stringsAsFactors = FALSE
    ),
    QC_COLUMNS
  )
}

qc_category_for <- function(check_id) {
  prefix <- sub("-.*$", "", blank_chr(check_id))
  vapply(prefix, function(id) {
    switch(id,
      STR = "STRUCTURE",
      DBL = "STRUCTURE",
      KEY = "KEY",
      PLC = "PLACEHOLDER",
      DTC = "DATETIME",
      CT = "CONTROLLED_TERMINOLOGY",
      LOGIC = "LOGIC",
      TIME = "LOGIC",
      MAP = "LOGIC",
      ECEX = "EC_EX",
      SUPP = "SUPP",
      XDOM = "CROSS_DOMAIN",
      "GENERAL"
    )
  }, character(1), USE.NAMES = FALSE)
}

qc_action_for <- function(check_id) {
  actions <- c(
    `PLC-ORDINAL-001` = "Replace the numeric placeholder with the collected verbatim text.",
    `DTC-TIMEONLY-001` = "Supply a calendar date. Do not store a time without a date.",
    `DTC-ISO-001` = "Store the value as a valid ISO 8601 date or datetime.",
    `DTC-DURATION-001` = "Store the duration as an ISO 8601 duration beginning with P.",
    `DTC-ORDER-001` = "Correct the start and end so the start is not after the end.",
    `CT-UNMAPPED-001` = "Map the source code to an active submission value or correct the raw value.",
    `CT-VALUE-001` = "Replace the value with an active submission value from Project_Codelist.xlsx.",
    `LOGIC-ND-RESULT-001` = "Remove the result or clear NOT DONE so the two do not coexist.",
    `LOGIC-ND-REASON-001` = "Populate the reason when status is NOT DONE, and clear the reason otherwise.",
    `LOGIC-GROUP-ND-001` = "Set EGALL or PEALL completion status to NOT DONE.",
    `LOGIC-GROUP-ND-002` = "Collapse a fully not-done page to one EGALL or PEALL row.",
    `LOGIC-DOSE-001` = "Populate either the numeric dose or the dose text, not both.",
    `LOGIC-FORM-ROUTE-001` = "Correct the dose form or the route. TABLET is not given intravenously.",
    `LOGIC-NORMAL-SIG-001` = "Do not mark a NORMAL result as clinically significant.",
    `TIME-ONGO-END-001` = "Clear the end date or clear the ONGOING relative time point.",
    `TIME-ANCHOR-001` = "Populate the anchor time point whenever the relative time point is populated.",
    `LOGIC-VISITDY-001` = "Set SV.VISITDY to the planned day in Visit_Epoch_Map.xlsx.",
    `MAP-FINDING-001` = "Use an ACTIVE test code and test name from Finding_Test_Map.xlsx.",
    `ECEX-COUNT-001` = "Make the EX row count equal the EC rows with ECOCCUR Y.",
    `ECEX-TRACE-001` = "Trace each EX row back to one administered EC row with the same treatment and timing.",
    `ECEX-REAS-001` = "Link the not-administered reason in SUPPEC with QNAM ECREASND.",
    `SUPP-ORPHAN-001` = "Point IDVAR and IDVARVAL at an existing parent record, or remove the supplemental row.",
    `XDOM-SF-EX-001` = "Remove study treatment from the screen-failure subject.",
    `XDOM-SV-AE-001` = "Move an onset before informed consent to medical history, or correct the date.",
    `XDOM-DM-RFX-001` = "Align DM treatment reference dates with the first and last EX dates.",
    `XDOM-DM-SUBJ-001` = "Add the subject to DM or remove the orphan clinical record.",
    `XDOM-LOBXFL-001` = "Keep a single last-observation-before-exposure flag on or before RFXSTDTC."
  )
  out <- unname(actions[blank_chr(check_id)])
  out[is.na(out)] <- "Review the record against the SDTMIG 3.4 rule and correct the source or the derivation."
  out
}

qc_rule_for <- function(check_id) {
  rules <- c(
    `PLC-ORDINAL-001` = "Verbatim, status, reason, evaluator, epoch, and date fields are not numeric ordinal placeholders.",
    `DTC-TIMEONLY-001` = "A time without a calendar date is rejected and is never stored as a time-only value.",
    `DTC-ISO-001` = "A non-blank --DTC value is a valid ISO 8601 date, partial date, or datetime.",
    `DTC-DURATION-001` = "A non-blank --DUR value is a valid ISO 8601 duration.",
    `DTC-ORDER-001` = "When both dates are complete, --STDTC is not after --ENDTC.",
    `CT-UNMAPPED-001` = "A source value must be a known code or submission value in the project codelist.",
    `CT-VALUE-001` = "A codelist-governed value is blank or an active submission value.",
    `LOGIC-ND-RESULT-001` = "NOT DONE does not coexist with a result.",
    `LOGIC-ND-REASON-001` = "NOT DONE requires a reason, and a reason requires NOT DONE.",
    `LOGIC-GROUP-ND-001` = "EGALL and PEALL rows use completion status NOT DONE.",
    `LOGIC-GROUP-ND-002` = "A page that is entirely not done is one EGALL or PEALL row.",
    `LOGIC-DOSE-001` = "Numeric dose and dose text are mutually exclusive.",
    `LOGIC-FORM-ROUTE-001` = "Dose form TABLET is incompatible with route INTRAVENOUS.",
    `LOGIC-NORMAL-SIG-001` = "A NORMAL standardized result is not paired with clinical significance Y.",
    `TIME-ONGO-END-001` = "ONGOING does not coexist with an end date.",
    `TIME-ANCHOR-001` = "A populated end relative time point has an anchor time point.",
    `LOGIC-VISITDY-001` = "SV.VISITDY equals the planned day for SV.VISITNUM.",
    `MAP-FINDING-001` = "A non-ALL finding test is an ACTIVE pair in Finding_Test_Map.xlsx.",
    `ECEX-COUNT-001` = "EX has one row for every EC row with ECOCCUR Y.",
    `ECEX-TRACE-001` = "Each administered EC row and each EX row share subject, treatment, dose, dates, and visit.",
    `ECEX-REAS-001` = "ECOCCUR N has SUPPEC QNAM ECREASND for the same subject and ECSEQ.",
    `SUPP-STRUCT-001` = "A supplemental qualifier dataset has the ten SUPPQUAL variables in model order.",
    `SUPP-KEY-001` = "STUDYID, RDOMAIN, USUBJID, IDVAR, IDVARVAL, and QNAM are unique.",
    `SUPP-QVAL-001` = "QVAL is never blank or a single dot.",
    `SUPP-QNAM-001` = "QNAM is defined for the parent and is not a standard parent variable.",
    `SUPP-ORPHAN-001` = "Each supplemental row returns to a parent subject and, when IDVAR is set, to that parent key.",
    `XDOM-SF-EX-001` = "A screen-failure subject has no EX row and no EC row with ECOCCUR Y.",
    `XDOM-SV-AE-001` = "A complete adverse-event onset is not earlier than informed consent.",
    `XDOM-DM-RFX-001` = "DM.RFXSTDTC and DM.RFXENDTC match the first and last EX dates, or are blank when EX is absent.",
    `XDOM-DM-SUBJ-001` = "Every clinical USUBJID exists in DM.",
    `XDOM-LOBXFL-001` = "Each --LOBXFL Y is on or before DM.RFXSTDTC and is unique within subject and test."
  )
  out <- unname(rules[blank_chr(check_id)])
  out[is.na(out)] <- "The value follows the SDTMIG 3.4 / SDTM 2.0 study contract."
  out
}

qc_make <- function(check_id, domain, severity, usubjid, record_key, variable,
                    source_value, target_value, message,
                    expected_rule = NULL, action = NULL, category = NULL,
                    status = "OPEN") {
  lengths <- c(
    length(check_id), length(domain), length(severity), length(usubjid),
    length(record_key), length(variable), length(source_value),
    length(target_value), length(message)
  )
  n <- max(lengths)
  if (!is.finite(n) || n < 1L) {
    return(qc_empty())
  }
  rec <- function(x, label) {
    if (is.null(x)) {
      return(rep("", n))
    }
    if (length(x) == n) {
      return(blank_chr(x))
    }
    if (length(x) == 1L) {
      return(rep(blank_chr(x), n))
    }
    stop("QC field ", label, " must have length 1 or ", n, ".")
  }
  check_id <- rec(check_id, "check_id")
  if (is.null(category)) {
    category <- qc_category_for(check_id)
  }
  if (is.null(expected_rule)) {
    expected_rule <- qc_rule_for(check_id)
  }
  if (is.null(action)) {
    action <- qc_action_for(check_id)
  }
  data.frame(
    Check_ID = check_id,
    Domain = rec(domain, "domain"),
    Severity = rec(severity, "severity"),
    Category = rec(category, "category"),
    USUBJID = rec(usubjid, "usubjid"),
    Record_Key = rec(record_key, "record_key"),
    Variable = rec(variable, "variable"),
    Source_Value = rec(source_value, "source_value"),
    Target_Value = rec(target_value, "target_value"),
    Expected_Rule = rec(expected_rule, "expected_rule"),
    Message = rec(message, "message"),
    Suggested_Action = rec(action, "action"),
    Program_Module = rep(QC_MODULE, n),
    Status = rec(status, "status"),
    stringsAsFactors = FALSE
  )
}

qc_stack <- function(parts) {
  parts <- parts[vapply(parts, function(x) is.data.frame(x) && nrow(x) > 0L, logical(1))]
  if (!length(parts)) {
    return(qc_empty())
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out <- out[, QC_COLUMNS, drop = FALSE]
  for (col in QC_COLUMNS) {
    out[[col]] <- blank_chr(out[[col]])
  }
  key <- paste(
    out$Check_ID, out$Domain, out$USUBJID, out$Record_Key, out$Variable,
    out$Source_Value, out$Target_Value, out$Message,
    sep = "\r"
  )
  out <- out[!duplicated(key), , drop = FALSE]
  sev <- ifelse(out$Severity == "ERROR", 1L, ifelse(out$Severity == "WARNING", 2L, 3L))
  ord <- order(sev, out$Check_ID, out$Domain, out$USUBJID, out$Record_Key, out$Variable, method = "radix")
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

qc_drop_overlap <- function(base, extra) {
  if (!nrow(extra)) {
    return(extra)
  }
  if (!nrow(base)) {
    return(extra)
  }
  overlap <- function(df) {
    paste(df$Check_ID, df$Domain, df$USUBJID, df$Variable, df$Source_Value, sep = "\r")
  }
  extra[!overlap(extra) %in% overlap(base), , drop = FALSE]
}

qc_read_csv <- function(path) {
  if (length(path) != 1L || is.na(path) || !nzchar(path) || !file.exists(path)) {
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
  df <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  for (col in names(df)) {
    if (is.character(df[[col]])) {
      df[[col]] <- blank_chr(df[[col]])
    }
  }
  rownames(df) <- NULL
  df
}

qc_col_type <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    return("Date")
  }
  if (is.character(x)) {
    return("Char")
  }
  if (is.numeric(x)) {
    return("Num")
  }
  "Other"
}

qc_var_label <- function(x) {
  lab <- attr(x, "label", exact = TRUE)
  if (is.null(lab) || !length(lab) || is.na(lab[[1L]])) {
    return("")
  }
  blank_chr(lab[[1L]])
}

qc_dataset_label <- function(df) {
  lab <- attr(df, "label", exact = TRUE)
  if (is.null(lab) || !length(lab) || is.na(lab[[1L]])) {
    return("")
  }
  blank_chr(lab[[1L]])
}

qc_read_xpt <- function(path) {
  df <- haven::read_xpt(path)
  df <- as.data.frame(df, optional = TRUE, stringsAsFactors = FALSE)
  rownames(df) <- NULL
  df
}

qc_record_keys <- function(df) {
  n <- nrow(df)
  if (!n) {
    return(character(0))
  }
  seqs <- grep("SEQ$", names(df), value = TRUE)
  if ("USUBJID" %in% names(df) && length(seqs)) {
    return(paste0(blank_chr(df$USUBJID), "|", seqs[[1L]], "=", blank_chr(df[[seqs[[1L]]]])))
  }
  if ("USUBJID" %in% names(df)) {
    return(blank_chr(df$USUBJID))
  }
  prefs <- intersect(
    c("TSPARMCD", "TSSEQ", "ARMCD", "ETCD", "ELEMENT", "IETESTCD", "VISITNUM", "TAETORD"),
    names(df)
  )
  if (!length(prefs)) {
    return(paste0("ROW=", seq_len(n)))
  }
  cols <- lapply(prefs, function(k) paste0(k, "=", blank_chr(df[[k]])))
  do.call(paste, c(cols, list(sep = "|")))
}

qc_usubjid <- function(df, idx = NULL) {
  if (!"USUBJID" %in% names(df)) {
    n <- if (is.null(idx)) nrow(df) else length(idx)
    return(rep("", n))
  }
  vals <- blank_chr(df$USUBJID)
  if (is.null(idx)) vals else vals[idx]
}

qc_norm_id <- function(x) {
  x <- blank_chr(x)
  num <- suppressWarnings(as.numeric(x))
  ok <- !is.na(num) & abs(num - round(num)) < 1e-6
  x[ok] <- sprintf("%.0f", num[ok])
  x
}

qc_num_text <- function(x) {
  if (is.numeric(x)) {
    out <- rep("", length(x))
    ok <- !is.na(x) & is.finite(x)
    whole <- ok & abs(x - round(x)) < 1e-6
    out[whole] <- sprintf("%.0f", x[whole])
    rest <- ok & !whole
    if (any(rest)) {
      out[rest] <- format(x[rest], scientific = FALSE, trim = TRUE)
    }
    return(out)
  }
  blank_chr(x)
}

qc_placeholder_var <- function(variable) {
  grepl("(TERM|TRT|REASND|STAT|EVAL|DTC)$", variable) | variable == "EPOCH"
}

qc_load_datasets <- function(out_dir) {
  datasets <- vector("list", length(SDTM_DATASETS))
  names(datasets) <- SDTM_DATASETS
  problems <- list()
  for (name in SDTM_DATASETS) {
    bucket <- if (name %in% SDTM_SUPP_DATASETS) "supp" else "sdtm"
    path <- file.path(out_dir, bucket, "xpt", paste0(tolower(name), ".xpt"))
    if (!file.exists(path)) {
      problems[[length(problems) + 1L]] <- qc_make(
        check_id = "STR-MISSING-DS-001",
        domain = name,
        severity = "ERROR",
        usubjid = "",
        record_key = "",
        variable = "DATASET",
        source_value = paste0(bucket, "/xpt/", tolower(name), ".xpt"),
        target_value = "present",
        message = paste0(name, " transport file is missing."),
        expected_rule = "All 29 SDTM datasets are written as SAS transport v5 files.",
        action = "Run the conversion pipeline so every dataset is exported to .xpt."
      )
      next
    }
    loaded <- tryCatch(
      qc_read_xpt(path),
      error = function(e) {
        problems[[length(problems) + 1L]] <<- qc_make(
          check_id = "STR-LOAD-001",
          domain = name,
          severity = "ERROR",
          usubjid = "",
          record_key = "",
          variable = "DATASET",
          source_value = conditionMessage(e),
          target_value = "haven::read_xpt()",
          message = paste0(name, " could not be read with haven::read_xpt().")
        )
        NULL
      }
    )
    datasets[[name]] <- loaded
  }
  list(datasets = datasets, findings = qc_stack(problems))
}

qc_check_structure <- function(datasets, meta) {
  parts <- list()
  spec <- meta$master_spec
  for (name in SDTM_DATASETS) {
    df <- datasets[[name]]
    if (is.null(df)) {
      next
    }
    part <- spec[spec$Dataset == name, , drop = FALSE]
    part <- part[order(part$Order), , drop = FALSE]
    expected <- part$Variable
    actual <- names(df)
    missing <- setdiff(expected, actual)
    extra <- setdiff(actual, expected)
    if (length(missing) || length(extra)) {
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "STR-VAR-001",
        domain = name,
        severity = "ERROR",
        usubjid = "",
        record_key = "",
        variable = "VARIABLE",
        source_value = paste0(
          "missing=", paste(missing, collapse = ","),
          "; extra=", paste(extra, collapse = ",")
        ),
        target_value = paste(expected, collapse = ","),
        message = paste0(name, " variable set does not match Virtual_SDTM_Spec.xlsx."),
        expected_rule = "Variable presence matches the master specification exactly.",
        action = "Add missing variables and remove variables that are not in the specification."
      )
    } else if (!identical(actual, expected)) {
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "STR-ORDER-001",
        domain = name,
        severity = "ERROR",
        usubjid = "",
        record_key = "",
        variable = "VARIABLE",
        source_value = paste(actual, collapse = ","),
        target_value = paste(expected, collapse = ","),
        message = paste0(name, " variable order does not match Virtual_SDTM_Spec.xlsx.")
      )
    }
    if (identical(actual, expected) || (!length(missing) && !length(extra))) {
      common <- intersect(expected, actual)
      for (var in common) {
        spec_row <- part[part$Variable == var, , drop = FALSE][1L, , drop = FALSE]
        got_type <- qc_col_type(df[[var]])
        if (!identical(got_type, spec_row$Type[[1L]])) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "STR-TYPE-001",
            domain = name,
            severity = "ERROR",
            usubjid = "",
            record_key = "",
            variable = var,
            source_value = got_type,
            target_value = spec_row$Type[[1L]],
            message = paste0(name, ".", var, " type does not match the specification.")
          )
        }
        got_lab <- qc_var_label(df[[var]])
        exp_lab <- blank_chr(spec_row$Variable_Label[[1L]])
        lab_bytes <- nchar(got_lab, type = "bytes", allowNA = TRUE)
        if (!identical(got_lab, exp_lab) || is.na(lab_bytes) || lab_bytes > 40L) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "STR-VLABEL-001",
            domain = name,
            severity = "ERROR",
            usubjid = "",
            record_key = "",
            variable = var,
            source_value = got_lab,
            target_value = exp_lab,
            message = paste0(name, ".", var, " label does not match the specification or exceeds 40 characters."),
            expected_rule = "Variable labels match the specification and are at most 40 characters."
          )
        }
      }
    }
    got_ds <- qc_dataset_label(df)
    exp_ds <- if (nrow(part)) unique(blank_chr(part$Dataset_Label))[[1L]] else ""
    ds_bytes <- nchar(got_ds, type = "bytes", allowNA = TRUE)
    if (!identical(got_ds, exp_ds) || is.na(ds_bytes) || ds_bytes > 40L) {
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "STR-DSLABEL-001",
        domain = name,
        severity = "ERROR",
        usubjid = "",
        record_key = "",
        variable = "DATASET",
        source_value = got_ds,
        target_value = exp_ds,
        message = paste0(name, " dataset label does not match the specification or exceeds 40 characters."),
        expected_rule = "Dataset labels match the specification and are at most 40 characters."
      )
    }
    if (name == "TS" && all(c("TSPARMCD", "TSVAL") %in% names(df))) {
      sdtm <- blank_chr(df$TSVAL[blank_chr(df$TSPARMCD) == "SDTMVER"])
      ig <- blank_chr(df$TSVAL[blank_chr(df$TSPARMCD) == "SDTIGVER"])
      if (!any(sdtm == "2.0") || !any(ig == "3.4")) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "STR-TSVER-001",
          domain = "TS",
          severity = "ERROR",
          usubjid = "",
          record_key = "TSPARMCD=SDTMVER|SDTIGVER",
          variable = "TSVAL",
          source_value = paste0("SDTMVER=", paste(sdtm, collapse = ","), "; SDTIGVER=", paste(ig, collapse = ",")),
          target_value = "SDTMVER=2.0; SDTIGVER=3.4",
          message = "TS does not contain SDTMVER 2.0 and SDTIGVER 3.4.",
          expected_rule = "TS.TSPARMCD SDTMVER is 2.0 and SDTIGVER is 3.4."
        )
      }
    }
    if (name == "DM" && !"ARMNRS" %in% names(df)) {
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "STR-IG-DM-001",
        domain = "DM",
        severity = "ERROR",
        usubjid = "",
        record_key = "",
        variable = "ARMNRS",
        source_value = "",
        target_value = "ARMNRS",
        message = "DM is missing SDTMIG 3.4 variable ARMNRS."
      )
    }
    if (name == "SV") {
      need <- c("SVPRESP", "SVOCCUR", "SVREASOC", "SVCNTMOD")
      miss <- setdiff(need, names(df))
      if (length(miss)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "STR-IG-SV-001",
          domain = "SV",
          severity = "ERROR",
          usubjid = "",
          record_key = "",
          variable = paste(miss, collapse = ","),
          source_value = paste(names(df), collapse = ","),
          target_value = paste(need, collapse = ","),
          message = "SV is missing an SDTMIG 3.4 operational variable."
        )
      }
    }
    if (name %in% c("VS", "EG", "LB", "PE")) {
      lobx <- paste0(name, "LOBXFL")
      blfl <- paste0(name, "BLFL")
      clsig <- paste0(name, "CLSIG")
      if (!lobx %in% names(df)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "STR-IG-LOBX-001",
          domain = name,
          severity = "ERROR",
          usubjid = "",
          record_key = "",
          variable = lobx,
          source_value = "",
          target_value = lobx,
          message = paste0(name, " is missing ", lobx, ".")
        )
      }
      if (blfl %in% names(df)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "STR-IG-BLFL-001",
          domain = name,
          severity = "ERROR",
          usubjid = "",
          record_key = "",
          variable = blfl,
          source_value = blfl,
          target_value = "absent",
          message = paste0(name, " still contains legacy ", blfl, ".")
        )
      }
      if (clsig %in% names(df)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "STR-IG-CLSIG-001",
          domain = name,
          severity = "ERROR",
          usubjid = "",
          record_key = "",
          variable = clsig,
          source_value = clsig,
          target_value = paste0("SUPP", name),
          message = paste0(name, " contains ", clsig, ", which belongs in the supplemental qualifier.")
        )
      }
    }
  }
  qc_stack(parts)
}

qc_check_keys <- function(datasets, meta) {
  parts <- list()
  spec <- meta$master_spec
  for (name in SDTM_DATASETS) {
    df <- datasets[[name]]
    if (is.null(df) || !nrow(df)) {
      next
    }
    part <- spec[spec$Dataset == name & spec$Key_Flag == "Y", , drop = FALSE]
    keys <- intersect(part$Variable, names(df))
    if (length(keys)) {
      # Subject-level SUPPQUAL leaves IDVAR and IDVARVAL null together.
      # A value in only one of the pair is still a broken key.
      missing_col <- rep(FALSE, nrow(df))
      missing_vars <- rep("", nrow(df))
      for (var in keys) {
        vals <- df[[var]]
        blank <- if (is.numeric(vals)) is.na(vals) | !is.finite(vals) else !nzchar(blank_chr(vals))
        if (name %in% SDTM_SUPP_DATASETS && var %in% c("IDVAR", "IDVARVAL")) {
          next
        }
        if (any(blank)) {
          missing_col[blank] <- TRUE
          missing_vars[blank] <- ifelse(nzchar(missing_vars[blank]), paste0(missing_vars[blank], ",", var), var)
        }
      }
      if (all(c("IDVAR", "IDVARVAL") %in% names(df)) && name %in% SDTM_SUPP_DATASETS) {
        id_blank <- !nzchar(blank_chr(df$IDVAR))
        val_blank <- !nzchar(blank_chr(df$IDVARVAL))
        half <- id_blank != val_blank
        if (any(half)) {
          missing_col[half] <- TRUE
          missing_vars[half] <- ifelse(
            nzchar(missing_vars[half]),
            paste0(missing_vars[half], ",IDVAR/IDVARVAL"),
            "IDVAR/IDVARVAL"
          )
        }
      }
      if (any(missing_col)) {
        keys_all <- qc_record_keys(df)
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "KEY-MISSING-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(missing_col)),
          record_key = keys_all[missing_col],
          variable = missing_vars[missing_col],
          source_value = "missing",
          target_value = "non-missing key",
          message = paste0(name, " primary-key component is missing."),
          expected_rule = "Key_Flag Y variables are non-missing, except a subject-level supplemental pair that is entirely blank."
        )
      }
      key_text <- do.call(paste, c(lapply(keys, function(var) qc_num_text(df[[var]])), list(sep = "\r")))
      dup <- duplicated(key_text) | duplicated(key_text, fromLast = TRUE)
      if (any(dup)) {
        keys_all <- qc_record_keys(df)
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "KEY-DUP-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(dup)),
          record_key = keys_all[dup],
          variable = paste(keys, collapse = ","),
          source_value = gsub("\r", "|", key_text[dup], fixed = TRUE),
          target_value = "unique",
          message = paste0(name, " primary key is duplicated."),
          expected_rule = "The configured primary key is unique within the dataset."
        )
      }
    }
    if (!"USUBJID" %in% names(df)) {
      next
    }
    seq_vars <- grep("SEQ$", names(df), value = TRUE)
    seq_vars <- intersect(seq_vars, names(df))
    if (!length(seq_vars)) {
      next
    }
    keys_all <- qc_record_keys(df)
    subjects <- blank_chr(df$USUBJID)
    for (seq_var in seq_vars) {
      vals <- suppressWarnings(as.numeric(df[[seq_var]]))
      bad_idx <- integer(0)
      bad_msg <- character(0)
      for (subj in unique(subjects)) {
        idx <- which(subjects == subj)
        got <- vals[idx]
        if (any(is.na(got) | !is.finite(got) | abs(got - round(got)) > 1e-6)) {
          bad_idx <- c(bad_idx, idx)
          bad_msg <- c(bad_msg, rep("Sequence is missing or not an integer.", length(idx)))
          next
        }
        actual <- sort(as.integer(round(got)))
        expected <- seq_len(length(idx))
        if (!identical(actual, expected)) {
          bad_idx <- c(bad_idx, idx)
          bad_msg <- c(bad_msg, rep(
            paste0("Sequence is not unique and contiguous from 1 to ", length(idx), " within USUBJID."),
            length(idx)
          ))
        }
      }
      if (length(bad_idx)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "KEY-SEQ-001",
          domain = name,
          severity = "ERROR",
          usubjid = subjects[bad_idx],
          record_key = keys_all[bad_idx],
          variable = seq_var,
          source_value = qc_num_text(df[[seq_var]])[bad_idx],
          target_value = "1..N within USUBJID",
          message = bad_msg,
          expected_rule = "--SEQ is non-missing, unique, and contiguous from 1 to N within USUBJID."
        )
      }
    }
  }
  qc_stack(parts)
}

qc_check_placeholder <- function(datasets) {
  parts <- list()
  for (name in names(datasets)) {
    df <- datasets[[name]]
    if (is.null(df) || !nrow(df)) {
      next
    }
    vars <- names(df)[qc_placeholder_var(names(df))]
    if (!length(vars)) {
      next
    }
    keys <- qc_record_keys(df)
    for (var in vars) {
      if (qc_col_type(df[[var]]) == "Num") {
        next
      }
      vals <- blank_chr(df[[var]])
      hit <- nzchar(vals) & grepl("^[0-9]+$", vals)
      if (grepl("DTC$", var) && any(hit)) {
        hit[hit] <- !is_valid_iso_dtc(vals[hit])
      }
      if (!any(hit)) {
        next
      }
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "PLC-ORDINAL-001",
        domain = name,
        severity = "ERROR",
        usubjid = qc_usubjid(df, which(hit)),
        record_key = keys[hit],
        variable = var,
        source_value = vals[hit],
        target_value = "",
        message = paste0(name, ".", var, " contains a numeric ordinal placeholder.")
      )
    }
  }
  qc_stack(parts)
}

qc_check_datetime <- function(datasets) {
  parts <- list()
  for (name in names(datasets)) {
    df <- datasets[[name]]
    if (is.null(df) || !nrow(df)) {
      next
    }
    keys <- qc_record_keys(df)
    dtc_vars <- grep("DTC$", names(df), value = TRUE)
    for (var in dtc_vars) {
      if (qc_col_type(df[[var]]) == "Num") {
        next
      }
      vals <- blank_chr(df[[var]])
      present <- nzchar(vals)
      if (!any(present)) {
        next
      }
      time_only <- present & (grepl("^T", vals) | grepl("^([01][0-9]|2[0-3]):[0-5][0-9]", vals))
      if (any(time_only)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "DTC-TIMEONLY-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(time_only)),
          record_key = keys[time_only],
          variable = var,
          source_value = vals[time_only],
          target_value = "",
          message = paste0(name, ".", var, " contains a time without a calendar date.")
        )
      }
      check <- present & !time_only
      if (any(check)) {
        ok <- is_valid_iso_dtc(vals)
        bad <- check & !ok
        if (any(bad)) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "DTC-ISO-001",
            domain = name,
            severity = "ERROR",
            usubjid = qc_usubjid(df, which(bad)),
            record_key = keys[bad],
            variable = var,
            source_value = vals[bad],
            target_value = "",
            message = paste0(name, ".", var, " is not a valid ISO 8601 date or datetime.")
          )
        }
      }
    }
    dur_vars <- grep("DUR$", names(df), value = TRUE)
    for (var in dur_vars) {
      vals <- blank_chr(df[[var]])
      present <- nzchar(vals)
      if (!any(present)) {
        next
      }
      bad <- present & !is_valid_iso_duration(vals)
      if (any(bad)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "DTC-DURATION-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(bad)),
          record_key = keys[bad],
          variable = var,
          source_value = vals[bad],
          target_value = "",
          message = paste0(name, ".", var, " is not a valid ISO 8601 duration.")
        )
      }
    }
    std_vars <- grep("STDTC$", names(df), value = TRUE)
    for (std in std_vars) {
      end <- sub("STDTC$", "ENDTC", std)
      if (!end %in% names(df)) {
        next
      }
      start_d <- .full_iso_date(df[[std]])
      end_d <- .full_iso_date(df[[end]])
      bad <- !is.na(start_d) & !is.na(end_d) & start_d > end_d
      if (!any(bad)) {
        next
      }
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "DTC-ORDER-001",
        domain = name,
        severity = "ERROR",
        usubjid = qc_usubjid(df, which(bad)),
        record_key = keys[bad],
        variable = end,
        source_value = paste0(blank_chr(df[[std]])[bad], " -> ", blank_chr(df[[end]])[bad]),
        target_value = "start <= end",
        message = paste0(name, " end date is earlier than the start date.")
      )
    }
  }
  qc_stack(parts)
}

qc_allowed_values <- function(meta) {
  cl <- meta$codelist
  if ("Status" %in% names(cl)) {
    cl <- cl[!nzchar(cl$Status) | cl$Status == "ACTIVE", , drop = FALSE]
  }
  keys <- paste(cl$Domain, cl$Variable, sep = "|")
  split(blank_chr(cl$Submission_Value), keys)
}

qc_check_ct <- function(datasets, meta) {
  parts <- list()
  allowed <- qc_allowed_values(meta)
  spec <- meta$master_spec
  for (name in names(datasets)) {
    df <- datasets[[name]]
    if (is.null(df) || !nrow(df)) {
      next
    }
    part <- spec[spec$Dataset == name & nzchar(spec$Codelist), , drop = FALSE]
    if (!nrow(part)) {
      next
    }
    keys <- qc_record_keys(df)
    for (i in seq_len(nrow(part))) {
      var <- part$Variable[[i]]
      if (!var %in% names(df)) {
        next
      }
      key <- paste(name, var, sep = "|")
      values <- unique(blank_chr(allowed[[key]]))
      values <- values[nzchar(values)]
      if (!length(values)) {
        cl_name <- part$Codelist[[i]]
        pool <- meta$codelist
        if ("Status" %in% names(pool)) {
          pool <- pool[!nzchar(pool$Status) | pool$Status == "ACTIVE", , drop = FALSE]
        }
        values <- unique(blank_chr(pool$Submission_Value[pool$Codelist == cl_name]))
        values <- values[nzchar(values)]
      }
      if (!length(values)) {
        next
      }
      got <- blank_chr(df[[var]])
      bad <- nzchar(got) & !got %in% values
      if (!any(bad)) {
        next
      }
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "CT-VALUE-001",
        domain = name,
        severity = "ERROR",
        usubjid = qc_usubjid(df, which(bad)),
        record_key = keys[bad],
        variable = var,
        source_value = got[bad],
        target_value = part$Codelist[[i]],
        message = paste0(name, ".", var, " is not an active submission value in ", part$Codelist[[i]], ".")
      )
    }
  }
  qc_stack(parts)
}

qc_ingest_conversion <- function(issues, existing) {
  if (is.null(issues) || !nrow(issues)) {
    return(qc_empty())
  }
  need <- c("Check_ID", "Domain", "Variable", "USUBJID", "Record_Key", "Source_Value", "Target_Value", "Message")
  if (!all(need %in% names(issues))) {
    return(qc_empty())
  }
  # Data-visible contradictions are detected again from the transport files.
  # Keep the conversion log for values that were blanked before export.
  data_visible <- c("LOGIC-DOSE-001", "TIME-ONGO-END-001")
  keep <- !blank_chr(issues$Check_ID) %in% data_visible
  issues <- issues[keep, , drop = FALSE]
  if (!nrow(issues)) {
    return(qc_empty())
  }
  made <- qc_make(
    check_id = issues$Check_ID,
    domain = issues$Domain,
    severity = "ERROR",
    usubjid = issues$USUBJID,
    record_key = issues$Record_Key,
    variable = issues$Variable,
    source_value = issues$Source_Value,
    target_value = issues$Target_Value,
    message = issues$Message
  )
  qc_drop_overlap(existing, made)
}

qc_result_present <- function(df, prefix, idx = seq_len(nrow(df))) {
  orres <- paste0(prefix, "ORRES")
  stresc <- paste0(prefix, "STRESC")
  stresn <- paste0(prefix, "STRESN")
  has <- rep(FALSE, nrow(df))
  if (orres %in% names(df)) {
    has <- has | nzchar(blank_chr(df[[orres]]))
  }
  if (stresc %in% names(df)) {
    has <- has | nzchar(blank_chr(df[[stresc]]))
  }
  if (stresn %in% names(df)) {
    num <- suppressWarnings(as.numeric(df[[stresn]]))
    has <- has | (!is.na(num) & is.finite(num))
  }
  has[idx]
}

qc_check_logic <- function(datasets, meta) {
  parts <- list()
  for (name in names(datasets)) {
    df <- datasets[[name]]
    if (is.null(df) || !nrow(df)) {
      next
    }
    keys <- qc_record_keys(df)
    stat_vars <- grep("STAT$", names(df), value = TRUE)
    for (stat_var in stat_vars) {
      prefix <- sub("STAT$", "", stat_var)
      reas <- paste0(prefix, "REASND")
      stat <- toupper(blank_chr(df[[stat_var]]))
      nd <- stat == "NOT DONE"
      has_res <- qc_result_present(df, prefix)
      if (any(nd & has_res)) {
        hit <- nd & has_res
        orres <- if (paste0(prefix, "ORRES") %in% names(df)) blank_chr(df[[paste0(prefix, "ORRES")]]) else rep("", nrow(df))
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "LOGIC-ND-RESULT-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(hit)),
          record_key = keys[hit],
          variable = stat_var,
          source_value = paste0("NOT DONE|", orres[hit]),
          target_value = "NOT DONE with blank result",
          message = paste0(name, " has NOT DONE together with a populated result.")
        )
      }
      if (reas %in% names(df)) {
        reason <- blank_chr(df[[reas]])
        warn <- nd & !nzchar(reason)
        if (any(warn)) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "LOGIC-ND-REASON-001",
            domain = name,
            severity = "WARNING",
            usubjid = qc_usubjid(df, which(warn)),
            record_key = keys[warn],
            variable = reas,
            source_value = "",
            target_value = "reason populated",
            message = paste0(name, " has NOT DONE without ", reas, ".")
          )
        }
        stray <- !nzchar(stat) & nzchar(reason)
        if (any(stray)) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "LOGIC-ND-REASON-001",
            domain = name,
            severity = "ERROR",
            usubjid = qc_usubjid(df, which(stray)),
            record_key = keys[stray],
            variable = reas,
            source_value = reason[stray],
            target_value = "blank reason when status is blank",
            message = paste0(name, " has ", reas, " while completion status is blank.")
          )
        }
      }
    }
    dose_vars <- grep("DOSE$", names(df), value = TRUE)
    for (dose_var in dose_vars) {
      text_var <- sub("DOSE$", "DOSTXT", dose_var)
      if (!text_var %in% names(df)) {
        next
      }
      dose_num <- suppressWarnings(as.numeric(df[[dose_var]]))
      text <- blank_chr(df[[text_var]])
      both <- !is.na(dose_num) & is.finite(dose_num) & nzchar(text)
      if (!any(both)) {
        next
      }
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "LOGIC-DOSE-001",
        domain = name,
        severity = "ERROR",
        usubjid = qc_usubjid(df, which(both)),
        record_key = keys[both],
        variable = dose_var,
        source_value = paste0(qc_num_text(df[[dose_var]])[both], "|", text[both]),
        target_value = "one of dose or dose text",
        message = paste0(name, " populates both ", dose_var, " and ", text_var, ".")
      )
    }
    form_vars <- grep("DOSFRM$", names(df), value = TRUE)
    for (form_var in form_vars) {
      route_var <- sub("DOSFRM$", "ROUTE", form_var)
      if (!route_var %in% names(df)) {
        next
      }
      bad <- toupper(blank_chr(df[[form_var]])) == "TABLET" &
        toupper(blank_chr(df[[route_var]])) == "INTRAVENOUS"
      if (!any(bad)) {
        next
      }
      # EX repeats an EC conflict. Report EC once when the same exposure is already flagged.
      if (name == "EX" && !is.null(datasets$EC)) {
        ec <- datasets$EC
        ec_bad <- toupper(blank_chr(ec$ECDOSFRM)) == "TABLET" &
          toupper(blank_chr(ec$ECROUTE)) == "INTRAVENOUS"
        if (any(ec_bad)) {
          ec_key <- paste(blank_chr(ec$USUBJID), blank_chr(ec$ECTRT), blank_chr(ec$ECSTDTC), qc_num_text(ec$VISITNUM), sep = "\r")
          ex_key <- paste(blank_chr(df$USUBJID), blank_chr(df$EXTRT), blank_chr(df$EXSTDTC), qc_num_text(df$VISITNUM), sep = "\r")
          bad <- bad & !ex_key %in% ec_key[ec_bad]
        }
      }
      if (!any(bad)) {
        next
      }
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "LOGIC-FORM-ROUTE-001",
        domain = name,
        severity = "ERROR",
        usubjid = qc_usubjid(df, which(bad)),
        record_key = keys[bad],
        variable = paste0(form_var, "|", route_var),
        source_value = "TABLET|INTRAVENOUS",
        target_value = "compatible form and route",
        message = paste0(name, " combines dose form TABLET with route INTRAVENOUS.")
      )
    }
    enr_vars <- grep("ENRTPT$", names(df), value = TRUE)
    for (enr in enr_vars) {
      end <- sub("ENRTPT$", "ENDTC", enr)
      anchor <- sub("ENRTPT$", "ENTPT", enr)
      enr_val <- toupper(blank_chr(df[[enr]]))
      if (end %in% names(df)) {
        hit <- enr_val == "ONGOING" & nzchar(blank_chr(df[[end]]))
        if (any(hit)) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "TIME-ONGO-END-001",
            domain = name,
            severity = "ERROR",
            usubjid = qc_usubjid(df, which(hit)),
            record_key = keys[hit],
            variable = end,
            source_value = blank_chr(df[[end]])[hit],
            target_value = "blank end date when ONGOING",
            message = paste0(name, " has ONGOING together with ", end, ".")
          )
        }
      }
      if (anchor %in% names(df)) {
        hit <- nzchar(enr_val) & !nzchar(blank_chr(df[[anchor]]))
        if (any(hit)) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "TIME-ANCHOR-001",
            domain = name,
            severity = "ERROR",
            usubjid = qc_usubjid(df, which(hit)),
            record_key = keys[hit],
            variable = anchor,
            source_value = blank_chr(df[[enr]])[hit],
            target_value = "anchor populated",
            message = paste0(name, " populates ", enr, " while ", anchor, " is blank.")
          )
        }
      }
    }
  }
  parts[[length(parts) + 1L]] <- qc_check_group_nd(datasets)
  parts[[length(parts) + 1L]] <- qc_check_visitdy(datasets, meta)
  parts[[length(parts) + 1L]] <- qc_check_finding_map(datasets, meta)
  parts[[length(parts) + 1L]] <- qc_check_normal_sig(datasets)
  qc_stack(parts)
}

qc_check_group_nd <- function(datasets) {
  parts <- list()
  for (name in c("EG", "PE")) {
    df <- datasets[[name]]
    if (is.null(df) || !nrow(df)) {
      next
    }
    prefix <- name
    testcd <- blank_chr(df[[paste0(prefix, "TESTCD")]])
    stat <- toupper(blank_chr(df[[paste0(prefix, "STAT")]]))
    all_code <- paste0(prefix, "ALL")
    keys <- qc_record_keys(df)
    is_all <- testcd == all_code
    bad_all <- is_all & stat != "NOT DONE"
    if (any(bad_all)) {
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "LOGIC-GROUP-ND-001",
        domain = name,
        severity = "ERROR",
        usubjid = qc_usubjid(df, which(bad_all)),
        record_key = keys[bad_all],
        variable = paste0(prefix, "STAT"),
        source_value = stat[bad_all],
        target_value = "NOT DONE",
        message = paste0(all_code, " must have completion status NOT DONE.")
      )
    }
    nd_empty <- stat == "NOT DONE" & !qc_result_present(df, prefix)
    page <- paste(blank_chr(df$USUBJID), qc_num_text(df$VISITNUM), sep = "\r")
    if (length(page)) {
      page_all_empty <- tapply(nd_empty, page, all)
      full_pages <- names(page_all_empty)[!is.na(page_all_empty) & page_all_empty]
      if (length(full_pages)) {
        in_full <- page %in% full_pages & !is_all & nzchar(testcd)
        if (any(in_full)) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "LOGIC-GROUP-ND-002",
            domain = name,
            severity = "ERROR",
            usubjid = qc_usubjid(df, which(in_full)),
            record_key = keys[in_full],
            variable = paste0(prefix, "TESTCD"),
            source_value = testcd[in_full],
            target_value = all_code,
            message = paste0("A fully not-done ", name, " page must be a single ", all_code, " row.")
          )
        }
      }
    }
  }
  qc_stack(parts)
}

qc_check_visitdy <- function(datasets, meta) {
  df <- datasets$SV
  if (is.null(df) || !nrow(df) || !"VISITDY" %in% names(df) || !"VISITNUM" %in% names(df)) {
    return(qc_empty())
  }
  vm <- meta$visit_epoch_map
  visitnum <- suppressWarnings(as.numeric(df$VISITNUM))
  visitdy <- suppressWarnings(as.numeric(df$VISITDY))
  planned <- suppressWarnings(as.numeric(vm$VISITDY[match(visitnum, vm$VISITNUM)]))
  known <- !is.na(match(visitnum, vm$VISITNUM))
  bad <- is.na(visitnum) | !known | is.na(visitdy) | abs(visitdy - planned) > 1e-6
  bad[is.na(bad)] <- TRUE
  if (!any(bad)) {
    return(qc_empty())
  }
  keys <- qc_record_keys(df)
  qc_make(
    check_id = "LOGIC-VISITDY-001",
    domain = "SV",
    severity = "ERROR",
    usubjid = qc_usubjid(df, which(bad)),
    record_key = keys[bad],
    variable = "VISITDY",
    source_value = paste0("VISITNUM=", qc_num_text(df$VISITNUM)[bad], "; VISITDY=", qc_num_text(df$VISITDY)[bad]),
    target_value = ifelse(known[bad], qc_num_text(planned)[bad], "planned day"),
    message = "SV.VISITDY does not match the planned day in Visit_Epoch_Map."
  )
}

qc_check_finding_map <- function(datasets, meta) {
  parts <- list()
  tests <- meta$finding_test_map
  if ("Status" %in% names(tests)) {
    tests <- tests[!nzchar(tests$Status) | tests$Status == "ACTIVE", , drop = FALSE]
  }
  for (name in c("VS", "EG", "LB", "PE")) {
    df <- datasets[[name]]
    testcd_var <- paste0(name, "TESTCD")
    test_var <- paste0(name, "TEST")
    if (is.null(df) || !nrow(df) || !all(c(testcd_var, test_var) %in% names(df))) {
      next
    }
    testcd <- blank_chr(df[[testcd_var]])
    test <- blank_chr(df[[test_var]])
    keep <- nzchar(testcd) & !grepl("ALL$", testcd)
    if (!any(keep)) {
      next
    }
    active <- paste(tests$Domain, tests$TESTCD, tests$TEST, sep = "\r")
    got <- paste(name, testcd, test, sep = "\r")
    bad <- keep & !got %in% active
    if (!any(bad)) {
      next
    }
    keys <- qc_record_keys(df)
    parts[[length(parts) + 1L]] <- qc_make(
      check_id = "MAP-FINDING-001",
      domain = name,
      severity = "ERROR",
      usubjid = qc_usubjid(df, which(bad)),
      record_key = keys[bad],
      variable = paste0(testcd_var, "|", test_var),
      source_value = paste0(testcd[bad], "|", test[bad]),
      target_value = "ACTIVE Finding_Test_Map pair",
      message = paste0(name, " test is not an ACTIVE pair in Finding_Test_Map.xlsx.")
    )
  }
  qc_stack(parts)
}

qc_check_normal_sig <- function(datasets) {
  parts <- list()
  specs <- list(
    list(parent = "PE", supp = "SUPPPE", qnam = "PECLSIG", stresc = "PESTRESC", seq = "PESEQ"),
    list(parent = "EG", supp = "SUPPEG", qnam = "EGCLSIG", stresc = "EGSTRESC", seq = "EGSEQ"),
    list(parent = "LB", supp = "SUPPLB", qnam = "LBCLSIG", stresc = "LBSTRESC", seq = "LBSEQ")
  )
  for (spec in specs) {
    parent <- datasets[[spec$parent]]
    supp <- datasets[[spec$supp]]
    if (is.null(parent) || is.null(supp) || !nrow(parent) || !nrow(supp)) {
      next
    }
    if (!all(c("USUBJID", spec$stresc, spec$seq) %in% names(parent))) {
      next
    }
    if (!all(c("USUBJID", "QNAM", "QVAL", "IDVARVAL") %in% names(supp))) {
      next
    }
    sig <- supp[toupper(blank_chr(supp$QNAM)) == spec$qnam & toupper(blank_chr(supp$QVAL)) == "Y", , drop = FALSE]
    if (!nrow(sig)) {
      next
    }
    parent_key <- paste(blank_chr(parent$USUBJID), qc_norm_id(parent[[spec$seq]]), sep = "\r")
    sig_key <- paste(blank_chr(sig$USUBJID), qc_norm_id(sig$IDVARVAL), sep = "\r")
    normal <- toupper(blank_chr(parent[[spec$stresc]])) == "NORMAL"
    bad <- normal & parent_key %in% sig_key
    if (!any(bad)) {
      next
    }
    keys <- qc_record_keys(parent)
    parts[[length(parts) + 1L]] <- qc_make(
      check_id = "LOGIC-NORMAL-SIG-001",
      domain = spec$parent,
      severity = "ERROR",
      usubjid = qc_usubjid(parent, which(bad)),
      record_key = keys[bad],
      variable = spec$stresc,
      source_value = paste0("NORMAL|", spec$qnam, "=Y"),
      target_value = "NORMAL without clinical significance Y",
      message = paste0(spec$parent, " result NORMAL is linked to ", spec$qnam, " Y.")
    )
  }
  qc_stack(parts)
}

qc_exposure_key <- function(df, prefix) {
  paste(
    blank_chr(df$USUBJID),
    blank_chr(df[[paste0(prefix, "TRT")]]),
    qc_num_text(df[[paste0(prefix, "DOSE")]]),
    blank_chr(df[[paste0(prefix, "DOSTXT")]]),
    blank_chr(df[[paste0(prefix, "STDTC")]]),
    blank_chr(df[[paste0(prefix, "ENDTC")]]),
    qc_num_text(df$VISITNUM),
    sep = "\r"
  )
}

qc_check_ec_ex <- function(datasets) {
  parts <- list()
  ec <- datasets$EC
  ex <- datasets$EX
  supp <- datasets$SUPPEC
  if (is.null(ec) || is.null(ex)) {
    return(qc_empty())
  }
  given <- if (nrow(ec) && "ECOCCUR" %in% names(ec)) toupper(blank_chr(ec$ECOCCUR)) == "Y" else rep(FALSE, nrow(ec))
  if (sum(given) != nrow(ex)) {
    parts[[length(parts) + 1L]] <- qc_make(
      check_id = "ECEX-COUNT-001",
      domain = "EX",
      severity = "ERROR",
      usubjid = "",
      record_key = "",
      variable = "EXSEQ",
      source_value = paste0("EX=", nrow(ex), "; EC Y=", sum(given)),
      target_value = "equal counts",
      message = "EX row count does not equal the number of EC rows with ECOCCUR Y."
    )
  }
  if (any(given) || nrow(ex)) {
    ec_key <- if (any(given)) qc_exposure_key(ec[given, , drop = FALSE], "EC") else character(0)
    ex_key <- if (nrow(ex)) qc_exposure_key(ex, "EX") else character(0)
    ec_tab <- table(ec_key)
    ex_tab <- table(ex_key)
    all_keys <- union(names(ec_tab), names(ex_tab))
    for (key in all_keys) {
      ec_n <- if (key %in% names(ec_tab)) as.integer(ec_tab[[key]]) else 0L
      ex_n <- if (key %in% names(ex_tab)) as.integer(ex_tab[[key]]) else 0L
      if (ec_n == ex_n) {
        next
      }
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "ECEX-TRACE-001",
        domain = if (ex_n > ec_n) "EX" else "EC",
        severity = "ERROR",
        usubjid = strsplit(key, "\r", fixed = TRUE)[[1L]][[1L]],
        record_key = gsub("\r", "|", key, fixed = TRUE),
        variable = "EXTRT",
        source_value = paste0("EC=", ec_n, "; EX=", ex_n),
        target_value = "one EX row per administered EC row",
        message = "EC and EX do not trace to the same subject, treatment, dose, dates, and visit."
      )
    }
  }
  if (!is.null(ec) && nrow(ec) && "ECOCCUR" %in% names(ec)) {
    not_given <- toupper(blank_chr(ec$ECOCCUR)) == "N"
    if (any(not_given)) {
      ec_keys <- qc_record_keys(ec)
      seq_txt <- qc_norm_id(ec$ECSEQ)
      linked <- rep(FALSE, nrow(ec))
      if (!is.null(supp) && nrow(supp) && all(c("USUBJID", "QNAM", "IDVARVAL") %in% names(supp))) {
        supp_key <- paste(
          blank_chr(supp$USUBJID),
          qc_norm_id(supp$IDVARVAL),
          sep = "\r"
        )
        supp_key <- supp_key[toupper(blank_chr(supp$QNAM)) == "ECREASND"]
        linked <- paste(blank_chr(ec$USUBJID), seq_txt, sep = "\r") %in% supp_key
      }
      bad <- not_given & !linked
      if (any(bad)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "ECEX-REAS-001",
          domain = "EC",
          severity = "ERROR",
          usubjid = qc_usubjid(ec, which(bad)),
          record_key = ec_keys[bad],
          variable = "ECOCCUR",
          source_value = "N",
          target_value = "SUPPEC QNAM ECREASND",
          message = "EC with ECOCCUR N has no not-administered reason in SUPPEC."
        )
      }
    }
  }
  qc_stack(parts)
}

qc_check_supp <- function(datasets, meta) {
  parts <- list()
  defs <- meta$supp_definitions
  if ("Status" %in% names(defs)) {
    defs <- defs[!nzchar(defs$Status) | defs$Status == "ACTIVE", , drop = FALSE]
  }
  spec <- meta$master_spec
  for (name in SDTM_SUPP_DATASETS) {
    df <- datasets[[name]]
    if (is.null(df)) {
      next
    }
    parent_name <- sub("^SUPP", "", name)
    if (!identical(names(df), SUPP_COLUMNS)) {
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "SUPP-STRUCT-001",
        domain = name,
        severity = "ERROR",
        usubjid = "",
        record_key = "",
        variable = "VARIABLE",
        source_value = paste(names(df), collapse = ","),
        target_value = paste(SUPP_COLUMNS, collapse = ","),
        message = paste0(name, " does not have the ten SUPPQUAL variables in model order.")
      )
    }
    if (!nrow(df)) {
      next
    }
    if ("RDOMAIN" %in% names(df)) {
      bad_dom <- blank_chr(df$RDOMAIN) != parent_name
      if (any(bad_dom)) {
        keys <- qc_record_keys(df)
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "SUPP-STRUCT-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(bad_dom)),
          record_key = keys[bad_dom],
          variable = "RDOMAIN",
          source_value = blank_chr(df$RDOMAIN)[bad_dom],
          target_value = parent_name,
          message = paste0(name, " RDOMAIN does not equal ", parent_name, ".")
        )
      }
    }
    if (all(c("STUDYID", "RDOMAIN", "USUBJID", "IDVAR", "IDVARVAL", "QNAM") %in% names(df))) {
      key <- paste(
        blank_chr(df$STUDYID), blank_chr(df$RDOMAIN), blank_chr(df$USUBJID),
        blank_chr(df$IDVAR), qc_norm_id(df$IDVARVAL), blank_chr(df$QNAM),
        sep = "\r"
      )
      dup <- duplicated(key) | duplicated(key, fromLast = TRUE)
      if (any(dup)) {
        keys <- qc_record_keys(df)
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "SUPP-KEY-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(dup)),
          record_key = keys[dup],
          variable = "QNAM",
          source_value = gsub("\r", "|", key[dup], fixed = TRUE),
          target_value = "unique supplemental key",
          message = paste0(name, " supplemental key is duplicated.")
        )
      }
    }
    if ("QVAL" %in% names(df)) {
      qval <- blank_chr(df$QVAL)
      bad <- !nzchar(qval) | qval == "."
      if (any(bad)) {
        keys <- qc_record_keys(df)
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "SUPP-QVAL-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(bad)),
          record_key = keys[bad],
          variable = "QVAL",
          source_value = qval[bad],
          target_value = "non-blank QVAL",
          message = paste0(name, " has a blank or dot QVAL.")
        )
      }
    }
    if ("QNAM" %in% names(df)) {
      qnam <- blank_chr(df$QNAM)
      allowed <- unique(blank_chr(defs$QNAM[defs$RDOMAIN == parent_name]))
      parent_vars <- unique(blank_chr(spec$Variable[spec$Dataset == parent_name]))
      bad <- !nzchar(qnam) | !qnam %in% allowed | qnam %in% parent_vars
      if (any(bad)) {
        keys <- qc_record_keys(df)
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "SUPP-QNAM-001",
          domain = name,
          severity = "ERROR",
          usubjid = qc_usubjid(df, which(bad)),
          record_key = keys[bad],
          variable = "QNAM",
          source_value = qnam[bad],
          target_value = paste(allowed, collapse = ","),
          message = paste0(name, " QNAM is not an authorized supplemental qualifier.")
        )
      }
    }
    parent <- datasets[[parent_name]]
    if (is.null(parent)) {
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "SUPP-ORPHAN-001",
        domain = name,
        severity = "ERROR",
        usubjid = "",
        record_key = "",
        variable = "RDOMAIN",
        source_value = parent_name,
        target_value = "parent dataset",
        message = paste0(name, " parent dataset ", parent_name, " is not available.")
      )
      next
    }
    if (!all(c("USUBJID", "IDVAR", "IDVARVAL") %in% names(df)) || !"USUBJID" %in% names(parent)) {
      next
    }
    parent_subj <- unique(blank_chr(parent$USUBJID))
    subj_bad <- !blank_chr(df$USUBJID) %in% parent_subj
    idvar <- blank_chr(df$IDVAR)
    idval <- qc_norm_id(df$IDVARVAL)
    key_bad <- nzchar(idvar)
    if (any(key_bad)) {
      for (var in unique(idvar[key_bad])) {
        rows <- key_bad & idvar == var
        if (!var %in% names(parent)) {
          next
        }
        parent_key <- paste(blank_chr(parent$USUBJID), qc_norm_id(parent[[var]]), sep = "\r")
        got_key <- paste(blank_chr(df$USUBJID), idval, sep = "\r")
        key_bad[rows] <- !got_key[rows] %in% parent_key
      }
      unknown_var <- key_bad & !idvar %in% names(parent) & nzchar(idvar)
      key_bad <- key_bad | unknown_var
    }
    bad <- subj_bad | key_bad
    if (any(bad)) {
      keys <- qc_record_keys(df)
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "SUPP-ORPHAN-001",
        domain = name,
        severity = "ERROR",
        usubjid = qc_usubjid(df, which(bad)),
        record_key = keys[bad],
        variable = "IDVARVAL",
        source_value = paste0(idvar[bad], "=", idval[bad]),
        target_value = paste0(parent_name, " key"),
        message = paste0(name, " supplemental row does not match a parent record.")
      )
    }
  }
  qc_stack(parts)
}

qc_screen_failures <- function(datasets) {
  ids <- character(0)
  dm <- datasets$DM
  if (!is.null(dm) && nrow(dm) && "ARMNRS" %in% names(dm)) {
    ids <- c(ids, blank_chr(dm$USUBJID[toupper(blank_chr(dm$ARMNRS)) == "SCREEN FAILURE"]))
  }
  ds <- datasets$DS
  if (!is.null(ds) && nrow(ds) && "DSDECOD" %in% names(ds)) {
    ids <- c(ids, blank_chr(ds$USUBJID[toupper(blank_chr(ds$DSDECOD)) == "SCREEN FAILURE"]))
  }
  ie <- datasets$IE
  if (!is.null(ie) && nrow(ie) && "USUBJID" %in% names(ie)) {
    ids <- c(ids, blank_chr(ie$USUBJID))
  }
  unique(ids[nzchar(ids)])
}

qc_check_cross <- function(datasets) {
  parts <- list()
  dm <- datasets$DM
  sf <- qc_screen_failures(datasets)
  ec <- datasets$EC
  ex <- datasets$EX
  exposed <- character(0)
  if (!is.null(ex) && nrow(ex) && "USUBJID" %in% names(ex)) {
    exposed <- c(exposed, blank_chr(ex$USUBJID))
  }
  if (!is.null(ec) && nrow(ec) && all(c("USUBJID", "ECOCCUR") %in% names(ec))) {
    exposed <- c(exposed, blank_chr(ec$USUBJID[toupper(blank_chr(ec$ECOCCUR)) == "Y"]))
  }
  exposed <- unique(exposed[nzchar(exposed)])
  bad_sf <- intersect(sf, exposed)
  if (length(bad_sf)) {
    parts[[length(parts) + 1L]] <- qc_make(
      check_id = "XDOM-SF-EX-001",
      domain = "EC",
      severity = "ERROR",
      usubjid = bad_sf,
      record_key = bad_sf,
      variable = "ECOCCUR",
      source_value = "Y",
      target_value = "no administered treatment",
      message = "A screen-failure subject has administered study treatment in EC or EX."
    )
  }
  ae <- datasets$AE
  if (!is.null(dm) && !is.null(ae) && nrow(dm) && nrow(ae) &&
      all(c("USUBJID", "RFICDTC") %in% names(dm)) &&
      all(c("USUBJID", "AESTDTC") %in% names(ae))) {
    consent <- .full_iso_date(dm$RFICDTC[match(ae$USUBJID, dm$USUBJID)])
    onset <- .full_iso_date(ae$AESTDTC)
    bad <- !is.na(onset) & !is.na(consent) & onset < consent
    if (any(bad)) {
      keys <- qc_record_keys(ae)
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "XDOM-SV-AE-001",
        domain = "AE",
        severity = "ERROR",
        usubjid = qc_usubjid(ae, which(bad)),
        record_key = keys[bad],
        variable = "AESTDTC",
        source_value = blank_chr(ae$AESTDTC)[bad],
        target_value = blank_chr(dm$RFICDTC[match(ae$USUBJID, dm$USUBJID)])[bad],
        message = "Adverse-event onset is earlier than DM.RFICDTC."
      )
    }
  }
  if (!is.null(dm) && nrow(dm) && !is.null(ex) &&
      all(c("USUBJID", "RFXSTDTC", "RFXENDTC") %in% names(dm))) {
    keys <- qc_record_keys(dm)
    for (i in seq_len(nrow(dm))) {
      id <- blank_chr(dm$USUBJID[[i]])
      rows <- if (nrow(ex) && "USUBJID" %in% names(ex)) which(blank_chr(ex$USUBJID) == id) else integer(0)
      rfxst <- blank_chr(dm$RFXSTDTC[[i]])
      rfxen <- blank_chr(dm$RFXENDTC[[i]])
      if (!length(rows)) {
        if (nzchar(rfxst) || nzchar(rfxen)) {
          parts[[length(parts) + 1L]] <- qc_make(
            check_id = "XDOM-DM-RFX-001",
            domain = "DM",
            severity = "ERROR",
            usubjid = id,
            record_key = keys[[i]],
            variable = "RFXSTDTC",
            source_value = paste0(rfxst, " -> ", rfxen),
            target_value = "blank when the subject has no EX",
            message = "DM treatment reference dates are populated for a subject with no EX."
          )
        }
        next
      }
      start <- min_dtc(ex$EXSTDTC[rows])
      end_src <- blank_chr(ex$EXENDTC[rows])
      start_src <- blank_chr(ex$EXSTDTC[rows])
      end_src[!nzchar(end_src)] <- start_src[!nzchar(end_src)]
      end <- max_dtc(end_src)
      if (!identical(rfxst, start) || !identical(rfxen, end)) {
        parts[[length(parts) + 1L]] <- qc_make(
          check_id = "XDOM-DM-RFX-001",
          domain = "DM",
          severity = "ERROR",
          usubjid = id,
          record_key = keys[[i]],
          variable = "RFXSTDTC",
          source_value = paste0(rfxst, " -> ", rfxen),
          target_value = paste0(start, " -> ", end),
          message = "DM.RFXSTDTC or DM.RFXENDTC does not match EX treatment dates."
        )
      }
    }
  }
  if (!is.null(dm) && "USUBJID" %in% names(dm)) {
    dm_ids <- unique(blank_chr(dm$USUBJID))
    dm_ids <- dm_ids[nzchar(dm_ids)]
    for (name in SDTM_DATASETS) {
      if (name == "DM") {
        next
      }
      df <- datasets[[name]]
      if (is.null(df) || !nrow(df) || !"USUBJID" %in% names(df)) {
        next
      }
      ids <- blank_chr(df$USUBJID)
      bad <- nzchar(ids) & !ids %in% dm_ids
      if (!any(bad)) {
        next
      }
      keys <- qc_record_keys(df)
      parts[[length(parts) + 1L]] <- qc_make(
        check_id = "XDOM-DM-SUBJ-001",
        domain = name,
        severity = "ERROR",
        usubjid = ids[bad],
        record_key = keys[bad],
        variable = "USUBJID",
        source_value = ids[bad],
        target_value = "USUBJID in DM",
        message = paste0(name, " contains a USUBJID that is not in DM.")
      )
    }
  }
  for (name in c("VS", "EG", "LB", "PE")) {
    df <- datasets[[name]]
    flag <- paste0(name, "LOBXFL")
    dtc <- paste0(name, "DTC")
    testcd <- paste0(name, "TESTCD")
    if (is.null(df) || !nrow(df) || is.null(dm) || !all(c(flag, dtc, testcd, "USUBJID") %in% names(df))) {
      next
    }
    if (!all(c("USUBJID", "RFXSTDTC") %in% names(dm))) {
      next
    }
    marked <- toupper(blank_chr(df[[flag]])) == "Y"
    if (!any(marked)) {
      next
    }
    ref <- blank_chr(dm$RFXSTDTC[match(df$USUBJID, dm$USUBJID)])
    on_or_before <- dtc_on_or_before(blank_chr(df[[dtc]]), ref)
    late <- marked & !on_or_before
    group <- paste(blank_chr(df$USUBJID), blank_chr(df[[testcd]]), sep = "\r")
    y_group <- group[marked]
    dup_group <- unique(y_group[duplicated(y_group)])
    multi <- marked & group %in% dup_group
    bad <- late | multi
    if (!any(bad)) {
      next
    }
    keys <- qc_record_keys(df)
    parts[[length(parts) + 1L]] <- qc_make(
      check_id = "XDOM-LOBXFL-001",
      domain = name,
      severity = "ERROR",
      usubjid = qc_usubjid(df, which(bad)),
      record_key = keys[bad],
      variable = flag,
      source_value = paste0(blank_chr(df[[dtc]])[bad], "|", blank_chr(df[[testcd]])[bad]),
      target_value = "one Y on or before RFXSTDTC",
      message = paste0(name, " ", flag, " is after first exposure or is duplicated within subject and test.")
    )
  }
  qc_stack(parts)
}

qc_check_double_run <- function(compare) {
  if (is.null(compare)) {
    return(qc_make(
      check_id = "DBL-RUN-001",
      domain = "ALL",
      severity = "ERROR",
      usubjid = "",
      record_key = "",
      variable = "DATASET",
      source_value = "missing",
      target_value = "double_run_compare.csv",
      message = "Double-run comparison file is missing.",
      expected_rule = "RUN1 and RUN2 are identical for all 29 datasets.",
      action = "Rerun the pipeline with the double-run comparison enabled."
    ))
  }
  if (!nrow(compare) || !"Result" %in% names(compare)) {
    return(qc_make(
      check_id = "DBL-RUN-001",
      domain = "ALL",
      severity = "ERROR",
      usubjid = "",
      record_key = "",
      variable = "DATASET",
      source_value = "empty",
      target_value = "29 PASS rows",
      message = "Double-run comparison has no dataset results."
    ))
  }
  result <- toupper(blank_chr(compare$Result))
  bad <- result != "PASS"
  if (!any(bad) && nrow(compare) == length(SDTM_DATASETS)) {
    return(qc_empty())
  }
  domain <- if ("Dataset" %in% names(compare)) blank_chr(compare$Dataset) else rep("ALL", nrow(compare))
  if (any(bad)) {
    return(qc_make(
      check_id = "DBL-RUN-001",
      domain = domain[bad],
      severity = "ERROR",
      usubjid = "",
      record_key = "",
      variable = "DATASET",
      source_value = result[bad],
      target_value = "PASS",
      message = "Double-run comparison did not pass.",
      expected_rule = "RUN1 and RUN2 match on rows, columns, labels, and values."
    ))
  }
  qc_make(
    check_id = "DBL-RUN-001",
    domain = "ALL",
    severity = "ERROR",
    usubjid = "",
    record_key = "",
    variable = "DATASET",
    source_value = paste0("rows=", nrow(compare)),
    target_value = paste0("rows=", length(SDTM_DATASETS)),
    message = "Double-run comparison does not cover all 29 datasets."
  )
}

qc_manifest_subject <- function(row) {
  ref <- blank_chr(row$Record_Ref)
  subj <- blank_chr(row$SUBJID)
  if (grepl("SITE=", ref) && grepl("SUBJ=", ref)) {
    site <- sub(".*SITE=([0-9]+).*", "\\1", ref)
    who <- sub(".*SUBJ=([0-9]+).*", "\\1", ref)
    return(paste0("-", site, "-", who))
  }
  if (nzchar(subj)) {
    return(paste0("-", subj))
  }
  ""
}

qc_row_detected <- function(manifest_row, findings) {
  if (!nrow(findings)) {
    return(FALSE)
  }
  check_id <- blank_chr(manifest_row$Expected_Check_ID)
  domain <- blank_chr(manifest_row$Domain)
  hits <- findings[findings$Check_ID == check_id, , drop = FALSE]
  if (!nrow(hits)) {
    return(FALSE)
  }
  if (any(hits$Domain == domain)) {
    hits <- hits[hits$Domain == domain, , drop = FALSE]
  }
  needle <- qc_manifest_subject(manifest_row)
  if (!nzchar(needle)) {
    return(nrow(hits) > 0L)
  }
  any(grepl(needle, hits$USUBJID, fixed = TRUE))
}

qc_fault_scorecard <- function(manifest, findings) {
  if (is.null(manifest)) {
    return(NULL)
  }
  empty <- stats::setNames(
    data.frame(
      matrix(character(0), nrow = 0L, ncol = length(QC_SCORECARD_COLUMNS)),
      stringsAsFactors = FALSE
    ),
    QC_SCORECARD_COLUMNS
  )
  empty$Injected_Rows <- integer(0)
  empty$Matched_Rows <- integer(0)
  empty$Finding_Count <- integer(0)
  empty$Coverage_Pct <- numeric(0)
  if (!nrow(manifest) || !"Fault_ID" %in% names(manifest)) {
    return(empty)
  }
  ids <- unique(blank_chr(manifest$Fault_ID))
  ids <- ids[nzchar(ids)]
  rows <- lapply(ids, function(id) {
    part <- manifest[blank_chr(manifest$Fault_ID) == id, , drop = FALSE]
    expected <- unique(blank_chr(part$Expected_Check_ID))
    expected <- expected[nzchar(expected)]
    if (!length(expected)) {
      expected <- id
    }
    matched <- 0L
    for (i in seq_len(nrow(part))) {
      if (isTRUE(qc_row_detected(part[i, , drop = FALSE], findings))) {
        matched <- matched + 1L
      }
    }
    finding_n <- sum(findings$Check_ID %in% expected)
    injected <- nrow(part)
    detected <- matched == injected && injected > 0L
    data.frame(
      Fault_ID = id,
      Expected_Check_ID = paste(expected, collapse = ","),
      Injected_Rows = injected,
      Matched_Rows = matched,
      Finding_Count = as.integer(finding_n),
      Detected = if (detected) "Y" else "N",
      Coverage_Pct = if (injected) round(100 * matched / injected, 1) else 0,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

qc_summarize <- function(run_label, timestamp, datasets, findings, compare, scorecard) {
  n_err <- sum(findings$Severity == "ERROR")
  n_warn <- sum(findings$Severity == "WARNING")
  pass_n <- 0L
  total_n <- 0L
  result <- "MISSING"
  if (!is.null(compare) && nrow(compare) && "Result" %in% names(compare)) {
    total_n <- nrow(compare)
    pass_n <- sum(toupper(blank_chr(compare$Result)) == "PASS")
    result <- if (pass_n == total_n && total_n == length(SDTM_DATASETS)) "PASS" else "FAIL"
  }
  classes <- if (is.null(scorecard)) 0L else nrow(scorecard)
  detected <- if (is.null(scorecard) || !nrow(scorecard)) 0L else sum(scorecard$Detected == "Y")
  coverage <- NA_real_
  if (!is.null(scorecard) && nrow(scorecard) && sum(scorecard$Injected_Rows) > 0) {
    coverage <- round(100 * sum(scorecard$Matched_Rows) / sum(scorecard$Injected_Rows), 1)
  }
  summary <- data.frame(
    Run_Label = run_label,
    Timestamp = timestamp,
    Datasets = sum(vapply(datasets, function(df) is.data.frame(df), logical(1))),
    Findings = nrow(findings),
    Errors = n_err,
    Warnings = n_warn,
    Double_Run_Result = result,
    Double_Run_Pass = pass_n,
    Double_Run_Total = total_n,
    Fault_Classes = classes,
    Fault_Detected = detected,
    Fault_Coverage_Pct = coverage,
    stringsAsFactors = FALSE
  )
  domain_rows <- lapply(SDTM_DATASETS, function(name) {
    df <- datasets[[name]]
    part <- findings[findings$Domain == name, , drop = FALSE]
    data.frame(
      Domain = name,
      Rows = if (is.data.frame(df)) nrow(df) else NA_integer_,
      Errors = sum(part$Severity == "ERROR"),
      Warnings = sum(part$Severity == "WARNING"),
      Findings = nrow(part),
      stringsAsFactors = FALSE
    )
  })
  domain_summary <- do.call(rbind, domain_rows)
  rownames(domain_summary) <- NULL
  category_rows <- lapply(QC_CATEGORIES, function(cat) {
    part <- findings[findings$Category == cat, , drop = FALSE]
    data.frame(
      Category = cat,
      Errors = sum(part$Severity == "ERROR"),
      Warnings = sum(part$Severity == "WARNING"),
      Findings = nrow(part),
      stringsAsFactors = FALSE
    )
  })
  category_summary <- do.call(rbind, category_rows)
  rownames(category_summary) <- NULL
  list(summary = summary, domain_summary = domain_summary, category_summary = category_summary)
}

qc_split_findings <- function(findings) {
  if (!nrow(findings)) {
    return(list(
      domain_findings = qc_empty(),
      cross_findings = qc_empty(),
      supp_findings = qc_empty()
    ))
  }
  cross <- findings$Category %in% c("CROSS_DOMAIN", "EC_EX")
  supp <- !cross & (findings$Category == "SUPP" | startsWith(findings$Domain, "SUPP"))
  list(
    domain_findings = findings[!cross & !supp, , drop = FALSE],
    cross_findings = findings[cross, , drop = FALSE],
    supp_findings = findings[supp, , drop = FALSE]
  )
}

run_sdtm_qc <- function(out_dir, raw_dir = NULL, root = get_project_root(),
                        run_label = basename(out_dir)) {
  qc_ensure_packages()
  if (length(out_dir) != 1L || is.na(out_dir) || !nzchar(out_dir) || !dir.exists(out_dir)) {
    stop("out_dir must be an existing directory.")
  }
  if (length(run_label) != 1L || is.na(run_label) || !nzchar(run_label)) {
    stop("run_label must be a single non-empty string.")
  }
  timestamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
  meta <- load_virtual_metadata(root)
  loaded <- qc_load_datasets(out_dir)
  datasets <- loaded$datasets
  log_msg("INFO", "QC", paste("Checking", run_label))
  data_findings <- list(
    loaded$findings,
    qc_check_structure(datasets, meta),
    qc_check_keys(datasets, meta),
    qc_check_placeholder(datasets),
    qc_check_datetime(datasets),
    qc_check_ct(datasets, meta),
    qc_check_logic(datasets, meta),
    qc_check_ec_ex(datasets),
    qc_check_supp(datasets, meta),
    qc_check_cross(datasets)
  )
  issues <- qc_read_csv(file.path(out_dir, "logs", "conversion_issues.csv"))
  compare <- qc_read_csv(file.path(out_dir, "logs", "double_run_compare.csv"))
  if (is.null(compare)) {
    compare <- stats::setNames(
      data.frame(
        matrix(character(0), nrow = 0L, ncol = length(QC_DOUBLE_RUN_COLUMNS)),
        stringsAsFactors = FALSE
      ),
      QC_DOUBLE_RUN_COLUMNS
    )
    compare <- NULL
  }
  manifest <- NULL
  if (!is.null(raw_dir) && length(raw_dir) == 1L && !is.na(raw_dir) && nzchar(raw_dir)) {
    manifest_path <- file.path(raw_dir, "fault_manifest.csv")
    if (file.exists(manifest_path)) {
      manifest <- qc_read_csv(manifest_path)
    }
  }
  base <- qc_stack(data_findings)
  extra <- qc_ingest_conversion(issues, base)
  findings <- qc_stack(list(base, extra, qc_check_double_run(compare)))
  split <- qc_split_findings(findings)
  scorecard <- qc_fault_scorecard(manifest, findings)
  sums <- qc_summarize(run_label, timestamp, datasets, findings, compare, scorecard)
  log_msg(
    "INFO", "QC",
    paste(
      run_label,
      "errors", sums$summary$Errors,
      "warnings", sums$summary$Warnings,
      "findings", sums$summary$Findings
    )
  )
  list(
    run_label = run_label,
    timestamp = timestamp,
    summary = sums$summary,
    domain_summary = sums$domain_summary,
    category_summary = sums$category_summary,
    findings = findings,
    domain_findings = split$domain_findings,
    cross_findings = split$cross_findings,
    supp_findings = split$supp_findings,
    double_run = compare,
    fault_scorecard = scorecard
  )
}
