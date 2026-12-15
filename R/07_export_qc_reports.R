# QC report exporter for SDTMIG 3.4 / SDTM 2.0.
# Excel workbooks go through write_clean_xlsx. The HTML dashboard is self-contained.

if (!exists("write_clean_xlsx", mode = "function")) {
  .qc_export_source_framework <- function() {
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
  .qc_export_source_framework()
  rm(.qc_export_source_framework)
}

QC_EXPORT_FINDING_COLUMNS <- c(
  "Check_ID", "Domain", "Severity", "Category", "USUBJID", "Record_Key",
  "Variable", "Source_Value", "Target_Value", "Expected_Rule", "Message",
  "Suggested_Action", "Program_Module", "Status"
)
QC_EXPORT_DOUBLE_RUN_COLUMNS <- c(
  "Dataset", "Run1_Rows", "Run2_Rows", "Run1_Cols", "Run2_Cols",
  "Labels_Match", "Values_Match", "XPT_Roundtrip_OK", "Result"
)

qc_export_packages <- function() {
  needed <- c("jsonlite", "htmltools")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Required packages are not installed: ", paste(missing, collapse = ", "), ".")
  }
  invisible(TRUE)
}

qc_export_empty <- function(columns) {
  stats::setNames(
    data.frame(
      matrix(character(0), nrow = 0L, ncol = length(columns)),
      stringsAsFactors = FALSE
    ),
    columns
  )
}

qc_export_sheet <- function(df, columns = NULL) {
  if (is.null(df)) {
    return(qc_export_empty(if (is.null(columns)) character(0) else columns))
  }
  out <- as.data.frame(df, stringsAsFactors = FALSE, optional = TRUE)
  rownames(out) <- NULL
  if (!is.null(columns) && !ncol(out)) {
    return(qc_export_empty(columns))
  }
  out
}

qc_export_findings <- function(df) {
  out <- qc_export_sheet(df, QC_EXPORT_FINDING_COLUMNS)
  if (!nrow(out) && !ncol(out)) {
    return(qc_export_empty(QC_EXPORT_FINDING_COLUMNS))
  }
  missing <- setdiff(QC_EXPORT_FINDING_COLUMNS, names(out))
  if (length(missing)) {
    stop("Findings are missing columns: ", paste(missing, collapse = ", "))
  }
  out <- out[, QC_EXPORT_FINDING_COLUMNS, drop = FALSE]
  for (col in names(out)) {
    out[[col]] <- as.character(out[[col]])
    out[[col]][is.na(out[[col]])] <- ""
  }
  rownames(out) <- NULL
  out
}

qc_export_write_csv <- function(df, path) {
  ensure_dir(dirname(path))
  utils::write.table(
    df,
    path,
    sep = ",",
    row.names = FALSE,
    col.names = TRUE,
    na = "",
    quote = TRUE,
    qmethod = "double",
    fileEncoding = "UTF-8"
  )
  invisible(path)
}

qc_export_write_text <- function(text, path) {
  ensure_dir(dirname(path))
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(text)), con)
  invisible(path)
}

qc_export_supp_summary <- function(findings) {
  domains <- if (exists("SDTM_SUPP_DATASETS", inherits = TRUE)) {
    get("SDTM_SUPP_DATASETS", inherits = TRUE)
  } else {
    unique(findings$Domain)
  }
  if (!length(domains)) {
    domains <- character(0)
  }
  rows <- lapply(domains, function(name) {
    part <- findings[findings$Domain == name, , drop = FALSE]
    data.frame(
      Domain = name,
      Findings = nrow(part),
      Errors = sum(part$Severity == "ERROR"),
      Warnings = sum(part$Severity == "WARNING"),
      stringsAsFactors = FALSE
    )
  })
  if (!length(rows)) {
    return(data.frame(
      Domain = character(0),
      Findings = integer(0),
      Errors = integer(0),
      Warnings = integer(0),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

qc_export_json_payload <- function(qc_res, compare) {
  summary_df <- qc_export_sheet(qc_res$summary)
  cov <- summary_df$Fault_Coverage_Pct
  cov_json <- if (length(cov) == 1L && !is.na(cov)) as.numeric(cov) else NULL
  scorecard <- qc_res$fault_scorecard
  if (is.null(scorecard)) {
    scorecard <- qc_export_empty(c(
      "Fault_ID", "Expected_Check_ID", "Injected_Rows", "Matched_Rows",
      "Finding_Count", "Detected", "Coverage_Pct"
    ))
  }
  list(
    run_label = as.character(qc_res$run_label),
    timestamp = as.character(qc_res$timestamp),
    standard = "SDTMIG 3.4 / SDTM 2.0",
    errors = as.integer(summary_df$Errors[[1L]]),
    warnings = as.integer(summary_df$Warnings[[1L]]),
    findings = as.integer(summary_df$Findings[[1L]]),
    datasets = as.integer(summary_df$Datasets[[1L]]),
    double_run_result = as.character(summary_df$Double_Run_Result[[1L]]),
    double_run_pass = as.integer(summary_df$Double_Run_Pass[[1L]]),
    double_run_total = as.integer(summary_df$Double_Run_Total[[1L]]),
    fault_classes = as.integer(summary_df$Fault_Classes[[1L]]),
    fault_detected = as.integer(summary_df$Fault_Detected[[1L]]),
    fault_coverage_pct = cov_json,
    executive_summary = summary_df,
    domain_summary = qc_export_sheet(qc_res$domain_summary),
    category_summary = qc_export_sheet(qc_res$category_summary),
    double_run = compare,
    fault_scorecard = qc_export_sheet(scorecard)
  )
}

qc_export_html_table <- function(df, table_id = NULL) {
  df <- qc_export_sheet(df)
  head_cells <- lapply(names(df), function(col) htmltools::tags$th(col))
  body <- if (!nrow(df)) {
    list(htmltools::tags$tr(
      htmltools::tags$td(colspan = max(1L, ncol(df)), class = "empty", "No rows")
    ))
  } else {
    lapply(seq_len(nrow(df)), function(i) {
      cells <- lapply(names(df), function(col) {
        value <- df[[col]][[i]]
        if (is.na(value)) {
          value <- ""
        }
        htmltools::tags$td(as.character(value))
      })
      htmltools::tags$tr(cells)
    })
  }
  htmltools::tags$table(
    id = table_id,
    htmltools::tags$thead(htmltools::tags$tr(head_cells)),
    htmltools::tags$tbody(body)
  )
}

qc_export_kpi <- function(label, value, tone) {
  htmltools::tags$div(
    class = paste("card", tone),
    htmltools::tags$div(class = "label", label),
    htmltools::tags$div(class = "num", value)
  )
}

qc_export_html <- function(qc_res, compare, scorecard) {
  summary_df <- qc_export_sheet(qc_res$summary)
  findings <- qc_export_findings(qc_res$findings)
  errors <- as.integer(summary_df$Errors[[1L]])
  warnings <- as.integer(summary_df$Warnings[[1L]])
  cov <- summary_df$Fault_Coverage_Pct[[1L]]
  cov_text <- if (length(cov) == 1L && !is.na(cov)) paste0(format(cov, trim = TRUE, scientific = FALSE), "%") else "n/a"
  fault_text <- paste0(
    as.integer(summary_df$Fault_Detected[[1L]]),
    "/",
    as.integer(summary_df$Fault_Classes[[1L]])
  )
  double_text <- paste0(
    as.integer(summary_df$Double_Run_Pass[[1L]]),
    "/",
    as.integer(summary_df$Double_Run_Total[[1L]]),
    " ",
    summary_df$Double_Run_Result[[1L]]
  )
  tone_err <- if (errors == 0L) "ok" else "bad"
  tone_warn <- if (warnings == 0L) "ok" else "warn"
  tone_double <- if (identical(summary_df$Double_Run_Result[[1L]], "PASS")) "ok" else "bad"

  finding_rows <- if (!nrow(findings)) {
    list(htmltools::tags$tr(
      htmltools::tags$td(colspan = length(QC_EXPORT_FINDING_COLUMNS), class = "empty", "No findings")
    ))
  } else {
    lapply(seq_len(nrow(findings)), function(i) {
      blob <- paste(as.character(unlist(findings[i, , drop = TRUE])), collapse = " ")
      blob <- tolower(gsub("[[:space:]]+", " ", blob))
      cells <- lapply(QC_EXPORT_FINDING_COLUMNS, function(col) {
        value <- findings[[col]][[i]]
        if (identical(col, "Severity")) {
          htmltools::tags$td(htmltools::tags$span(class = paste("pill", value), value))
        } else {
          htmltools::tags$td(value)
        }
      })
      htmltools::tags$tr(
        class = "finding",
        `data-severity` = findings$Severity[[i]],
        `data-text` = blob,
        cells
      )
    })
  }

  score_block <- if (is.null(scorecard) || !nrow(scorecard)) {
    htmltools::tags$p(class = "note", "No injected faults were declared for this run.")
  } else {
    qc_export_html_table(scorecard, "scorecard")
  }

  filter_script <- paste0(
    "document.addEventListener('DOMContentLoaded',function(){",
    "var q=document.getElementById('q');",
    "var sev=document.getElementById('sev');",
    "var rows=document.querySelectorAll('#findings tbody tr.finding');",
    "var count=document.getElementById('shown');",
    "function apply(){",
    "var query=(q.value||'').toLowerCase();",
    "var want=sev.value;",
    "var shown=0;",
    "for(var i=0;i<rows.length;i++){",
    "var row=rows[i];",
    "var text=row.getAttribute('data-text')||'';",
    "var okSev=want==='ALL'||row.getAttribute('data-severity')===want;",
    "var okText=!query||text.indexOf(query)>=0;",
    "var show=okSev&&okText;",
    "row.style.display=show?'':'none';",
    "if(show){shown++;}",
    "}",
    "count.textContent=shown+' of '+rows.length;",
    "}",
    "q.addEventListener('input',apply);",
    "sev.addEventListener('change',apply);",
    "apply();",
    "});"
  )

  page <- htmltools::tags$html(
    lang = "en",
    htmltools::tags$head(
      htmltools::tags$meta(charset = "utf-8"),
      htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      htmltools::tags$title(paste("OpenSDTM-R QC", qc_res$run_label)),
      htmltools::tags$style(htmltools::HTML(qc_export_css()))
    ),
    htmltools::tags$body(
      htmltools::tags$header(
        htmltools::tags$p(class = "eyebrow", "OpenSDTM-R"),
        htmltools::tags$h1(paste("QC summary:", qc_res$run_label)),
        htmltools::tags$p(class = "sub", paste("SDTMIG 3.4 / SDTM 2.0", qc_res$timestamp))
      ),
      htmltools::tags$section(
        class = "kpis",
        qc_export_kpi("Errors", as.character(errors), tone_err),
        qc_export_kpi("Warnings", as.character(warnings), tone_warn),
        qc_export_kpi("Findings", as.character(nrow(findings)), "neutral"),
        qc_export_kpi("Datasets", as.character(summary_df$Datasets[[1L]]), "neutral"),
        qc_export_kpi("Double-run", double_text, tone_double),
        qc_export_kpi("Fault coverage", paste(fault_text, cov_text), "neutral")
      ),
      htmltools::tags$section(
        htmltools::tags$h2("Domain breakdown"),
        htmltools::tags$div(class = "scroll", qc_export_html_table(qc_res$domain_summary, "domains"))
      ),
      htmltools::tags$section(
        htmltools::tags$h2("Category breakdown"),
        htmltools::tags$div(class = "scroll", qc_export_html_table(qc_res$category_summary, "categories"))
      ),
      htmltools::tags$section(
        htmltools::tags$h2("Double-run comparison"),
        htmltools::tags$div(class = "scroll", qc_export_html_table(compare, "double-run"))
      ),
      htmltools::tags$section(
        htmltools::tags$h2("Fault-detection scorecard"),
        htmltools::tags$div(class = "scroll", score_block)
      ),
      htmltools::tags$section(
        htmltools::tags$h2("Findings"),
        htmltools::tags$div(
          class = "toolbar",
          htmltools::tags$label("Search", `for` = "q", htmltools::tags$input(id = "q", type = "search", placeholder = "Filter findings")),
          htmltools::tags$label(
            "Severity",
            `for` = "sev",
            htmltools::tags$select(
              id = "sev",
              htmltools::tags$option(value = "ALL", "All"),
              htmltools::tags$option(value = "ERROR", "ERROR"),
              htmltools::tags$option(value = "WARNING", "WARNING")
            )
          ),
          htmltools::tags$span(id = "shown", class = "shown", "")
        ),
        htmltools::tags$div(
          class = "scroll",
          htmltools::tags$table(
            id = "findings",
            htmltools::tags$thead(htmltools::tags$tr(lapply(QC_EXPORT_FINDING_COLUMNS, htmltools::tags$th))),
            htmltools::tags$tbody(finding_rows)
          )
        )
      ),
      htmltools::tags$script(htmltools::HTML(filter_script))
    )
  )
  paste0("<!DOCTYPE html>\n", as.character(page))
}

qc_export_css <- function() {
  paste(
    "body{margin:0;background:#f4f7fb;color:#1f2933;font:14px/1.45 'Segoe UI',Helvetica,Arial,sans-serif;}",
    "header,section{max-width:1180px;margin:0 auto;padding:8px 20px;}",
    "header{padding-top:28px;}",
    ".eyebrow{margin:0;letter-spacing:.08em;text-transform:uppercase;color:#1F4E79;font-weight:700;font-size:12px;}",
    "h1{margin:4px 0;font-size:28px;}",
    "h2{margin:18px 0 8px;font-size:18px;color:#1F4E79;}",
    ".sub{margin:0 0 8px;color:#52606d;}",
    ".kpis{display:grid;grid-template-columns:repeat(auto-fit,minmax(160px,1fr));gap:12px;max-width:1180px;}",
    ".card{background:#fff;border:1px solid #d9e2ec;border-radius:10px;padding:12px 14px;box-shadow:0 1px 2px rgba(15,23,42,.04);}",
    ".card .label{color:#52606d;font-size:12px;text-transform:uppercase;letter-spacing:.04em;}",
    ".card .num{font-size:22px;font-weight:700;margin-top:4px;word-break:break-word;}",
    ".card.ok .num{color:#166534;}",
    ".card.bad .num{color:#991b1b;}",
    ".card.warn .num{color:#92400e;}",
    ".scroll{overflow:auto;background:#fff;border:1px solid #d9e2ec;border-radius:10px;}",
    "table{border-collapse:collapse;width:100%;min-width:640px;}",
    "th,td{padding:7px 9px;text-align:left;vertical-align:top;border-bottom:1px solid #e5e7eb;}",
    "th{background:#1F4E79;color:#fff;position:sticky;top:0;font-weight:650;}",
    "tr:hover td{background:#f8fafc;}",
    ".empty{color:#52606d;text-align:center;}",
    ".note{margin:0;padding:12px 14px;color:#52606d;}",
    ".toolbar{display:flex;gap:16px;align-items:end;flex-wrap:wrap;margin-bottom:8px;}",
    "label{display:flex;flex-direction:column;gap:4px;font-size:12px;color:#52606d;}",
    "input,select{font:inherit;padding:6px 8px;border:1px solid #bcccdc;border-radius:6px;background:#fff;color:#1f2933;min-width:180px;}",
    ".shown{color:#52606d;padding-bottom:6px;}",
    ".pill{display:inline-block;padding:1px 8px;border-radius:999px;font-size:12px;font-weight:700;}",
    ".pill.ERROR{background:#fee2e2;color:#991b1b;}",
    ".pill.WARNING{background:#fef3c7;color:#92400e;}",
    sep = "\n"
  )
}

export_qc_reports <- function(qc_res, out_dir, root = get_project_root()) {
  qc_export_packages()
  if (length(out_dir) != 1L || is.na(out_dir) || !nzchar(out_dir) || !dir.exists(out_dir)) {
    stop("out_dir must be an existing directory.")
  }
  if (!is.list(qc_res) || is.null(qc_res$summary) || is.null(qc_res$findings)) {
    stop("qc_res must be the list returned by run_sdtm_qc().")
  }
  root <- root
  report_dir <- ensure_dir(file.path(out_dir, "qc_reports"))
  findings <- qc_export_findings(qc_res$findings)
  domain_findings <- qc_export_findings(qc_res$domain_findings)
  cross_findings <- qc_export_findings(qc_res$cross_findings)
  supp_findings <- qc_export_findings(qc_res$supp_findings)
  compare <- qc_export_sheet(qc_res$double_run, QC_EXPORT_DOUBLE_RUN_COLUMNS)
  if (!ncol(compare)) {
    compare <- qc_export_empty(QC_EXPORT_DOUBLE_RUN_COLUMNS)
  }
  scorecard <- qc_res$fault_scorecard
  overall <- list(
    Executive_Summary = qc_export_sheet(qc_res$summary),
    Domain_Summary = qc_export_sheet(qc_res$domain_summary),
    Category_Summary = qc_export_sheet(qc_res$category_summary),
    Double_Run_Compare = compare
  )
  if (is.data.frame(scorecard) && nrow(scorecard) > 0L) {
    overall$Fault_Scorecard <- qc_export_sheet(scorecard)
  }

  write_clean_xlsx(overall, file.path(report_dir, "Overall_QC_Summary.xlsx"))
  write_clean_xlsx(
    list(Domain_Findings = domain_findings),
    file.path(report_dir, "Domain_QC_Detail.xlsx")
  )
  write_clean_xlsx(
    list(Cross_Findings = cross_findings),
    file.path(report_dir, "Cross_Domain_QC.xlsx")
  )
  write_clean_xlsx(
    list(
      SUPP_Summary = qc_export_supp_summary(supp_findings),
      SUPP_Findings = supp_findings
    ),
    file.path(report_dir, "SUPP_Validation_Report.xlsx")
  )
  qc_export_write_csv(findings, file.path(report_dir, "ALL_findings.csv"))
  payload <- qc_export_json_payload(qc_res, compare)
  jsonlite::write_json(
    payload,
    file.path(report_dir, "qc_summary.json"),
    auto_unbox = TRUE,
    pretty = TRUE,
    na = "null",
    null = "null"
  )
  qc_export_write_text(
    qc_export_html(qc_res, compare, if (is.data.frame(scorecard)) scorecard else NULL),
    file.path(report_dir, "Overall_QC_Summary.html")
  )
  log_msg("INFO", "QC-EXPORT", paste(qc_res$run_label, "reports written to qc_reports"))
  invisible(report_dir)
}
