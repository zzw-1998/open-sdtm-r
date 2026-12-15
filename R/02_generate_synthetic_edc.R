# OpenSDTM-R synthetic EDC generator (Milestone 2).
# Raw tables use the source names in metadata/*.xlsx. Coded fields store
# Project_Codelist Source_Code values. Findings use Finding_Test_Map codes.

.source_project_utils <- function() {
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
  for (start in unique(starts)) {
    cur <- normalizePath(start, winslash = "/", mustWork = FALSE)
    for (step in seq_len(12L)) {
      cand <- file.path(cur, "R", "00_utils.R")
      if (file.exists(cand)) {
        source(cand, encoding = "UTF-8")
        return(invisible(cand))
      }
      parent <- dirname(cur)
      if (identical(parent, cur)) {
        break
      }
      cur <- parent
    }
  }
  stop("Cannot source R/00_utils.R.")
}

.source_project_utils()

STUDY_ID <- "OPEN-SDTM-001"
SITE_IDS <- c("101", "102", "103")
SITE_NAMES <- c(
  "101" = "Synthetic General Hospital A",
  "102" = "Synthetic Clinical Center B",
  "103" = "Synthetic Medical Institute C"
)
ARM_IDS <- c("OS101-LD", "OS101-HD", "PBO")
ARM_TEXT <- c(
  "OS101-LD" = "OS-101 50 mg Oral Tablet QD",
  "OS101-HD" = "OS-101 100 mg Oral Tablet QD",
  "PBO" = "Matching Placebo Oral Tablet QD"
)
ARM_DOSE <- c("OS101-LD" = "50", "OS101-HD" = "100", "PBO" = "0")
ARM_TRT <- c("OS101-LD" = "OS-101", "OS101-HD" = "OS-101", "PBO" = "Matching Placebo")
ARM_LOT <- c("OS101-LD" = "SYNLOT-OS101-01", "OS101-HD" = "SYNLOT-OS101-01", "PBO" = "SYNLOT-PBO-01")

SYS_COLS <- c(
  "SITENM", "SITEID", "PSTUDYID", "STUDYID", "SUBJID", "SUBJSTA",
  "VISIT", "VISITNUM", "FORMNM", "FORMOID", "RECREP"
)

RAW_TABLES <- c(
  "DM_raw", "SV_raw", "SE_raw", "DS_raw", "IE_raw", "EC_raw",
  "AE_raw", "CM_raw", "MH_raw", "SU_raw", "VS_raw", "EG_raw", "LB_raw", "PE_raw"
)

MANIFEST_COLS <- c(
  "Fault_ID", "Domain", "SUBJID", "Record_Ref", "Variable",
  "Injected_Value", "Expected_Check_ID", "Description"
)

# Finding display precision. Reference limits still come from Finding_Test_Map.
TEST_DIGITS <- c(
  RBC = 2, WBC = 2, HGB = 0, ALT = 0, AST = 0, GLUC = 1, CREAT = 0, PH = 1, SPGRAV = 3,
  HR = 0, PR = 0, QRS = 0, QT = 0, QTCF = 0, RR = 0,
  SYSBP = 0, DIABP = 0, PULSE = 0, TEMP = 1, HEIGHT = 1, WEIGHT = 1, BMI = 1
)

# Mild essential hypertension anchors, then a small post-baseline decline on active arms.
PHYS_CENTER <- c(
  RBC = 4.7, WBC = 6.4, HGB = 140, ALT = 22, AST = 21, GLUC = 5.1, CREAT = 74,
  PH = 6.2, SPGRAV = 1.015, HR = 72, PR = 160, QRS = 88, QT = 400, QTCF = 410, RR = 830,
  SYSBP = 146, DIABP = 90, PULSE = 74, TEMP = 36.6
)

AE_TERMS <- list(
  list(en = "Headache", cn = "\u5934\u75db"),
  list(en = "Dizziness", cn = "\u5934\u6655"),
  list(en = "Nausea", cn = "\u6076\u5fc3"),
  list(en = "Fatigue", cn = "\u75b2\u52b3"),
  list(en = "Dry mouth", cn = "\u53e3\u5e72"),
  list(en = "Peripheral edema", cn = "\u5916\u5468\u6c34\u80bf"),
  list(en = "Cough", cn = "\u54b3\u55fd"),
  list(en = "Back pain", cn = "\u80cc\u75db")
)

CM_DRUGS <- c("SYNPRESSIN", "HYDROSYN", "CALMEX", "VITASIN", "GASTRONIL")

IE_LIBRARY <- data.frame(
  IETESTCD = c("INCL01", "INCL02", "EXCL01", "EXCL03"),
  IECAT = c("1", "1", "2", "2"),
  fail_result = c("N", "N", "Y", "Y"),
  stringsAsFactors = FALSE
)

get_available_faults <- function() {
  data.frame(
    Fault_ID = c(
      "DTC-TIMEONLY-001",
      "DTC-ORDER-001",
      "LOGIC-FORM-ROUTE-001",
      "XDOM-SF-EX-001",
      "LOGIC-NORMAL-SIG-001",
      "CT-UNMAPPED-001",
      "PLC-ORDINAL-001",
      "LOGIC-ND-RESULT-001",
      "LOGIC-DOSE-001",
      "TIME-ONGO-END-001",
      "SUPP-ORPHAN-001",
      "XDOM-SV-AE-001"
    ),
    Domain = c(
      "LB/SV", "AE/CM", "EC", "EC", "PE", "AE/EC", "AE/DS", "LB/EG", "CM", "CM/AE", "SUPPAE", "AE"
    ),
    Severity = rep("ERROR", 12L),
    Title = c(
      "Time without a date",
      "End date before start date",
      "Tablet with intravenous route",
      "Screen failure receives study treatment",
      "Normal exam flagged clinically significant",
      "Unmapped controlled-terminology code",
      "Ordinal placeholder in a text field",
      "Not done with a populated result",
      "Numeric dose and dose text together",
      "Ongoing flag with an end date",
      "Orphan supplemental qualifier",
      "Adverse event before informed consent"
    ),
    Description = c(
      "Time is populated and the calendar date is blank in LB_raw and SV_raw.",
      "End date is earlier than start date in AE_raw and CM_raw.",
      "EC_raw pairs dose form TABLET with route INTRAVENOUS.",
      "A screen-failure subject has an EC_raw row with ECOCCUR 1 (Yes).",
      "PE_raw has interpretation NORMAL and PECLSIG 1, which maps to Y in SUPPPE.",
      "AE_raw severity uses unmapped code 99 and EC_raw dose adjustment uses unmapped code 88.",
      "Character verbatim or reason fields contain ordinal placeholders 19 and 53.",
      "LB_raw and EG_raw mark NOT DONE while a measurement result is also populated.",
      "CM_raw populates numeric CMDOSE and free-text CMDOSTXT on the same row.",
      "CM_raw and AE_raw are marked ongoing (1) and also have an end date.",
      "SUPPAE_orphan_stress.csv contains an unlinked supplemental row with IDVARVAL 9999.",
      "AE_raw onset is earlier than the subject informed consent date RFICDTC."
    ),
    stringsAsFactors = FALSE
  )
}

chr <- function(x) {
  if (length(x) == 0L || is.null(x)) {
    return("")
  }
  if (length(x) != 1L) {
    stop("Expected a scalar value.")
  }
  if (is.na(x)) {
    return("")
  }
  as.character(x)
}

iso_date <- function(x) {
  if (length(x) != 1L || is.na(x)) {
    return("")
  }
  format(as.Date(x), "%Y-%m-%d")
}

iso_dt <- function(date, time = "") {
  d <- iso_date(date)
  if (!nzchar(d)) {
    return("")
  }
  time <- chr(time)
  if (!nzchar(time)) d else paste0(d, "T", time)
}

add_days <- function(date, n) {
  as.Date(date) + as.integer(n)
}

fmt_num <- function(x, digits) {
  formatC(round(as.numeric(x), digits), format = "f", digits = as.integer(digits))
}

clamp <- function(x, low, high) {
  min(high, max(low, x))
}

bind_named <- function(rows, columns) {
  n <- length(rows)
  out <- as.data.frame(
    matrix("", n, length(columns), dimnames = list(NULL, columns)),
    stringsAsFactors = FALSE
  )
  if (!n) {
    return(out)
  }
  for (j in seq_along(columns)) {
    col <- columns[[j]]
    out[[j]] <- vapply(rows, function(r) chr(r[[col]]), character(1))
  }
  out
}

new_builder <- function(columns) {
  env <- new.env(parent = emptyenv())
  env$columns <- columns
  env$rows <- list()
  env$add <- function(...) {
    parts <- list(...)
    fields <- list()
    for (part in parts) {
      if (!is.list(part)) {
        stop("Row fields must be lists.")
      }
      for (nm in names(part)) {
        fields[[nm]] <- part[[nm]]
      }
    }
    unknown <- setdiff(names(fields), env$columns)
    if (length(unknown)) {
      stop("Unknown column: ", paste(unknown, collapse = ", "))
    }
    vals <- setNames(rep("", length(env$columns)), env$columns)
    for (nm in names(fields)) {
      vals[[nm]] <- chr(fields[[nm]])
    }
    env$rows[[length(env$rows) + 1L]] <- vals
    invisible(NULL)
  }
  env$data <- function() {
    bind_named(env$rows, env$columns)
  }
  env
}

sys_vals <- function(subj, visit, visitnum, form_nm, form_oid, recrep) {
  list(
    SITENM = subj$SITENM,
    SITEID = subj$SITEID,
    PSTUDYID = STUDY_ID,
    STUDYID = STUDY_ID,
    SUBJID = subj$SUBJID,
    SUBJSTA = subj$SUBJSTA,
    VISIT = visit,
    VISITNUM = visitnum,
    FORMNM = form_nm,
    FORMOID = form_oid,
    RECREP = recrep
  )
}

as_text_col <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  trimws(x)
}

require_codes <- function(codelist, name, values) {
  have <- unique(codelist$Source_Code[codelist$Codelist == name])
  miss <- setdiff(values, have)
  if (length(miss)) {
    stop("Codelist ", name, " is missing source code: ", paste(miss, collapse = ", "))
  }
  invisible(TRUE)
}

load_study_metadata <- function(root) {
  meta <- file.path(root, "metadata")
  visits <- openxlsx::read.xlsx(file.path(meta, "Visit_Epoch_Map.xlsx"), sheet = "Visit_Epoch_Map")
  tests <- openxlsx::read.xlsx(file.path(meta, "Finding_Test_Map.xlsx"), sheet = "Finding_Test_Map")
  codes <- openxlsx::read.xlsx(file.path(meta, "Project_Codelist.xlsx"), sheet = "Codelist")
  supp <- openxlsx::read.xlsx(file.path(meta, "Domain_Rules.xlsx"), sheet = "SUPP_Definitions")
  visits$VISITNUM <- as.integer(visits$VISITNUM)
  visits$VISITDY <- as.integer(visits$VISITDY)
  visits$VISIT <- as_text_col(visits$VISIT)
  visits$EPOCH <- as_text_col(visits$EPOCH)
  tests$Domain <- as_text_col(tests$Domain)
  tests$Source_Code <- as_text_col(tests$Source_Code)
  tests$TESTCD <- as_text_col(tests$TESTCD)
  tests$Standard_Unit <- as_text_col(tests$Standard_Unit)
  tests$Ref_Low <- as_text_col(tests$Ref_Low)
  tests$Ref_High <- as_text_col(tests$Ref_High)
  tests$Result_Type <- as_text_col(tests$Result_Type)
  codes$Codelist <- as_text_col(codes$Codelist)
  codes$Source_Code <- as_text_col(codes$Source_Code)
  codes$Submission_Value <- as_text_col(codes$Submission_Value)
  supp$QNAM <- as_text_col(supp$QNAM)
  supp$Source_Variable <- as_text_col(supp$Source_Variable)

  required_visits <- data.frame(
    VISITNUM = c(10L, 20L, 30L, 40L, 50L, 60L),
    VISIT = c(
      "Screening", "Baseline (Day 1)", "Week 2 (Day 15)", "Week 4 (Day 29)",
      "End of Treatment (Day 57)", "Safety Follow-Up (Day 71)"
    ),
    VISITDY = c(-14L, 1L, 15L, 29L, 57L, 71L),
    EPOCH = c("SCREENING", "BASELINE", "TREATMENT", "TREATMENT", "TREATMENT", "FOLLOW-UP"),
    stringsAsFactors = FALSE
  )
  for (i in seq_len(nrow(required_visits))) {
    hit <- visits$VISITNUM == required_visits$VISITNUM[[i]]
    if (!any(hit) ||
        visits$VISIT[hit][[1L]] != required_visits$VISIT[[i]] ||
        visits$VISITDY[hit][[1L]] != required_visits$VISITDY[[i]] ||
        visits$EPOCH[hit][[1L]] != required_visits$EPOCH[[i]]) {
      stop("Visit_Epoch_Map does not contain the OPEN-SDTM-001 planned visits.")
    }
  }
  expect_tests <- list(
    LB = c("RBC", "WBC", "HGB", "ALT", "AST", "GLUC", "CREAT", "PH", "SPGRAV", "HCG"),
    EG = c("HR", "PR", "QRS", "QT", "QTCF", "RR", "INTP"),
    PE = c("GENERAL", "HEADNECK", "CHEST", "CARDIO", "ABDOMEN", "SKIN", "MUSSKE", "NEURO", "LYMSYS"),
    VS = c("SYSBP", "DIABP", "PULSE", "TEMP", "HEIGHT", "WEIGHT", "BMI")
  )
  for (domain in names(expect_tests)) {
    got <- tests$TESTCD[tests$Domain == domain]
    if (!identical(got, expect_tests[[domain]]) || any(tests$Source_Code[tests$Domain == domain] != got)) {
      stop("Finding_Test_Map tests for ", domain, " do not match Source_Code and TESTCD.")
    }
  }
  need_supp <- c("ETHNGRP", "EDULVL", "ECREASND", "LOT", "AEDIS", "CMRELAE", "MHNOTE", "EGCLSIG", "LBCLSIG", "PECLSIG", "PECOMM")
  if (any(!need_supp %in% supp$Source_Variable)) {
    stop("SUPP_Definitions is missing a raw source variable required by the EDC generator.")
  }
  require_codes(codes, "NY", c("1", "2"))
  require_codes(codes, "SEX", c("1", "2"))
  require_codes(codes, "RACE", as.character(1:7))
  require_codes(codes, "ETHNIC", c("1", "2"))
  require_codes(codes, "AGEU", "1")
  require_codes(codes, "SVCNTMOD", c("1", "2", "3"))
  require_codes(codes, "AESEV", c("1", "2", "3"))
  require_codes(codes, "AEREL", as.character(1:5))
  require_codes(codes, "AEACN", c("1", "4", "5"))
  require_codes(codes, "AEOUT", c("1", "2", "3"))
  require_codes(codes, "DOSFRM", c("1", "TABLET"))
  require_codes(codes, "ROUTE", c("1", "2", "ORAL", "INTRAVENOUS"))
  require_codes(codes, "DOSFRQ", c("1", "6"))
  require_codes(codes, "DSDECOD", c("1", "2", "3", "4", "9"))
  require_codes(codes, "DSCAT", c("1", "2"))
  require_codes(codes, "IECAT", c("1", "2"))
  require_codes(codes, "STAT", "1")
  require_codes(codes, "LBNRIND", c("1", "2", "3", "4"))
  require_codes(codes, "VSPOS", "1")
  require_codes(codes, "VSLOC", c("1", "2", "3"))
  require_codes(codes, "PEMETHOD", c("1", "2", "4"))
  require_codes(codes, "EGMETHOD", "1")
  require_codes(codes, "FINDING_INTERP", c("NORMAL", "ABNORMAL, CLINICALLY SIGNIFICANT"))
  require_codes(codes, "ENRTPT", "1")
  require_codes(codes, "ARMNRS", "SCREEN FAILURE")
  require_codes(codes, "UNIT", "mg")
  visits <- visits[order(visits$VISITNUM), , drop = FALSE]
  rownames(visits) <- NULL
  list(visits = visits, tests = tests, codes = codes, supp = supp)
}

visit_on <- function(anchor, visitdy) {
  visitdy <- as.integer(visitdy)
  # Study day is negative before the reference and has no day 0.
  if (visitdy >= 1L) {
    return(as.Date(anchor) + (visitdy - 1L))
  }
  as.Date(anchor) + visitdy
}

completed_years <- function(birth, ref) {
  birth <- as.Date(birth)
  ref <- as.Date(ref)
  years <- as.integer(format(ref, "%Y")) - as.integer(format(birth, "%Y"))
  anniv <- as.Date(sprintf("%s-%s", format(ref, "%Y"), format(birth, "%m-%d")))
  if (is.na(anniv)) {
    anniv <- as.Date(sprintf("%s-03-01", format(ref, "%Y"))) - 1
  }
  if (ref < anniv) {
    years <- years - 1L
  }
  as.integer(years)
}

allocate_subjects <- function(n, visits) {
  counts <- rep(n %/% 3L, 3L)
  rem <- n %% 3L
  if (rem > 0L) {
    counts[seq_len(rem)] <- counts[seq_len(rem)] + 1L
  }
  n_sf <- max(1L, as.integer(round(n * 0.125)))
  n_et <- max(1L, as.integer(round(n * 0.125)))
  while (n_sf + n_et > n - 3L && (n_sf > 1L || n_et > 1L)) {
    if (n_et >= n_sf && n_et > 1L) {
      n_et <- n_et - 1L
    } else {
      n_sf <- n_sf - 1L
    }
  }

  blocks <- vector("list", 3L)
  names(blocks) <- SITE_IDS
  cursor <- 1L
  for (s in seq_along(SITE_IDS)) {
    if (counts[[s]] < 1L) {
      blocks[[s]] <- integer(0)
      next
    }
    blocks[[s]] <- seq.int(cursor, cursor + counts[[s]] - 1L)
    cursor <- cursor + counts[[s]]
  }
  status <- rep("Completed", n)
  place_from_tail <- function(label, k) {
    guard <- 0L
    while (k > 0L && guard < n) {
      moved <- FALSE
      for (b in blocks) {
        if (k <= 0L || !length(b)) {
          next
        }
        free <- b[status[b] == "Completed"]
        if (length(free)) {
          status[free[[length(free)]]] <<- label
          k <- k - 1L
          moved <- TRUE
        }
      }
      if (!moved) {
        break
      }
      guard <- guard + 1L
    }
  }
  place_from_tail("Screen Failure", n_sf)
  place_from_tail("Early Termination", n_et)

  subnum <- integer(n)
  site <- character(n)
  for (s in seq_along(SITE_IDS)) {
    b <- blocks[[s]]
    if (!length(b)) {
      next
    }
    site[b] <- SITE_IDS[[s]]
    subnum[b] <- seq_along(b)
  }

  comp <- which(status == "Completed")
  et <- which(status == "Early Termination")
  arm <- rep("", n)
  if (length(comp)) {
    arm[comp] <- rep(ARM_IDS, length.out = length(comp))
  }
  if (length(et)) {
    arm[et] <- rep(ARM_IDS, length.out = length(et))
  }
  et_reason <- rep("", n)
  if (length(et)) {
    et_reason[et] <- rep(c("ADVERSE EVENT", "WITHDRAWAL BY SUBJECT"), length.out = length(et))
  }

  sex <- sample(c("1", "2"), n, replace = TRUE, prob = c(0.5, 0.5))
  race <- sample(c("1", "2", "5", "6"), n, replace = TRUE, prob = c(0.05, 0.75, 0.15, 0.05))
  ethnic <- sample(c("1", "2"), n, replace = TRUE, prob = c(0.08, 0.92))
  age <- sample(35:70, n, replace = TRUE)
  ethn_grp <- rep(c("Synthetic Group A", "Synthetic Group B", "Synthetic Group C"), length.out = n)
  edu <- rep(c("SECONDARY SCHOOL", "COLLEGE", "POSTGRADUATE"), length.out = n)

  anchor0 <- as.Date("2026-01-06")
  rows <- vector("list", n)
  for (i in seq_len(n)) {
    screen <- anchor0 + (i - 1L) * 2L
    base <- if (status[[i]] == "Screen Failure") as.Date(NA) else screen + 14L
    ref_for_age <- if (is.na(base)) screen else base
    birth_year <- as.integer(format(ref_for_age, "%Y")) - age[[i]] - 1L
    birth <- as.Date(sprintf("%04d-06-15", birth_year))
    age[[i]] <- completed_years(birth, ref_for_age)
    h_mean <- if (sex[[i]] == "1") 174 else 162
    height <- round(clamp(rnorm(1, h_mean, 5), 150, 195), 1)
    bmi0 <- clamp(rnorm(1, 24.2, 1.6), 19.5, 31)
    weight <- round(bmi0 * (height / 100) ^ 2, 1)
    sbp <- as.integer(round(clamp(rnorm(1, PHYS_CENTER[["SYSBP"]], 4), 138, 168)))
    dbp <- as.integer(round(clamp(rnorm(1, PHYS_CENTER[["DIABP"]], 3), 78, 104)))
    if (dbp >= sbp - 15L) {
      dbp <- sbp - 20L
    }
    rows[[i]] <- data.frame(
      IDX = i,
      SITEID = site[[i]],
      SITENM = unname(SITE_NAMES[[site[[i]]]]),
      SUBJID = sprintf("%03d", subnum[[i]]),
      USUBJID = paste(STUDY_ID, site[[i]], sprintf("%03d", subnum[[i]]), sep = "-"),
      SUBJSTA = status[[i]],
      ARMCD = arm[[i]],
      ARM = if (nzchar(arm[[i]])) unname(ARM_TEXT[[arm[[i]]]]) else "",
      ARMNRS = if (status[[i]] == "Screen Failure") "SCREEN FAILURE" else "",
      ET_REASON = et_reason[[i]],
      SEX = sex[[i]],
      RACE = race[[i]],
      ETHNIC = ethnic[[i]],
      ETHNGRP = ethn_grp[[i]],
      EDULVL = edu[[i]],
      AGE = age[[i]],
      BRTHDTC = birth,
      SCREEN_DATE = screen,
      BASE_DATE = base,
      HEIGHT = height,
      WEIGHT = weight,
      SBP = sbp,
      DBP = dbp,
      MISS_FU = FALSE,
      EG_ND = FALSE,
      PE_ND = FALSE,
      EC_ND = FALSE,
      PHONE_V = "",
      VIDEO_V = "",
      ONGO_AE = FALSE,
      PARTIAL_AE = FALSE,
      SAE = FALSE,
      ONGO_CM = FALSE,
      CM_REL = FALSE,
      stringsAsFactors = FALSE
    )
  }
  subjects <- do.call(rbind, rows)
  rownames(subjects) <- NULL
  comp <- which(subjects$SUBJSTA == "Completed")
  et <- which(subjects$SUBJSTA == "Early Termination" & subjects$ET_REASON == "ADVERSE EVENT")
  if (length(comp) < 1L) {
    stop("At least one completed subject is required.")
  }
  subjects$MISS_FU[comp[[1L]]] <- TRUE
  subjects$EG_ND[comp[[min(2L, length(comp))]]] <- TRUE
  subjects$PE_ND[comp[[min(3L, length(comp))]]] <- TRUE
  subjects$EC_ND[comp[[min(4L, length(comp))]]] <- TRUE
  subjects$ONGO_AE[comp[[1L]]] <- TRUE
  subjects$PARTIAL_AE[comp[[min(2L, length(comp))]]] <- TRUE
  subjects$SAE[comp[[min(length(comp), 7L)]]] <- TRUE
  subjects$ONGO_CM[comp[[1L]]] <- TRUE
  if (length(et)) {
    subjects$CM_REL[et[[1L]]] <- TRUE
  }
  fu_hosts <- comp[comp != comp[[1L]]]
  if (!length(fu_hosts)) {
    fu_hosts <- comp
  }
  subjects$PHONE_V[fu_hosts[[1L]]] <- "40"
  subjects$VIDEO_V[fu_hosts[[min(2L, length(fu_hosts))]]] <- "60"
  subjects
}

subject_visits <- function(subj, visits) {
  if (subj$SUBJSTA == "Screen Failure") {
    return(visits[visits$EPOCH == "SCREENING", , drop = FALSE])
  }
  if (subj$SUBJSTA == "Early Termination") {
    return(visits[visits$VISITDY <= 29L, , drop = FALSE])
  }
  visits
}

exposure_visits <- function(subj, visits) {
  planned <- visits[visits$EPOCH %in% c("BASELINE", "TREATMENT"), , drop = FALSE]
  if (subj$SUBJSTA == "Screen Failure") {
    return(planned[0, , drop = FALSE])
  }
  if (subj$SUBJSTA == "Early Termination") {
    return(planned[planned$VISITDY <= 15L, , drop = FALSE])
  }
  planned
}

ae_term_text <- function(i) {
  item <- AE_TERMS[[((i - 1L) %% length(AE_TERMS)) + 1L]]
  item$en
}

write_ae_term_dictionary <- function(root = get_project_root()) {
  df <- data.frame(
    Term_EN = vapply(AE_TERMS, function(item) item$en, character(1)),
    Term_ZH = vapply(AE_TERMS, function(item) item$cn, character(1)),
    Note = "Display glossary only. Not written to AE.AETERM or any XPT variable.",
    stringsAsFactors = FALSE
  )
  write_utf8_csv(df, file.path(root, "metadata", "ae_term_dictionary.csv"))
}

draw_bounded <- function(code, low, high, digits, center = NA_real_, sd = NA_real_) {
  low <- suppressWarnings(as.numeric(low))
  high <- suppressWarnings(as.numeric(high))
  if (is.na(center)) {
    center <- if (!is.na(low) && !is.na(high)) (low + high) / 2 else PHYS_CENTER[[code]]
  }
  if (is.na(center)) {
    center <- 0
  }
  if (is.na(sd)) {
    sd <- if (!is.na(low) && !is.na(high) && high > low) (high - low) / 8 else abs(center) * 0.03
    if (!is.finite(sd) || sd <= 0) {
      sd <- 1
    }
  }
  value <- rnorm(1, center, sd)
  if (!is.na(low) && !is.na(high) && runif(1) < 0.06) {
    value <- if (runif(1) < 0.5) low - abs(rnorm(1, 0, sd)) else high + abs(rnorm(1, 0, sd))
  }
  fmt_num(value, digits)
}

nr_ind <- function(value, low, high, qualitative = FALSE) {
  if (isTRUE(qualitative)) {
    return(if (toupper(value) == "POSITIVE") "4" else "1")
  }
  val <- suppressWarnings(as.numeric(value))
  lo <- suppressWarnings(as.numeric(low))
  hi <- suppressWarnings(as.numeric(high))
  if (is.na(val) || (is.na(lo) && is.na(hi))) {
    return("")
  }
  if (!is.na(lo) && val < lo) {
    return("3")
  }
  if (!is.na(hi) && val > hi) {
    return("2")
  }
  "1"
}

clsig_for <- function(ind, value, high) {
  if (!nzchar(ind) || ind == "1") {
    return("")
  }
  val <- suppressWarnings(as.numeric(value))
  hi <- suppressWarnings(as.numeric(high))
  if (!is.na(val) && !is.na(hi) && hi > 0 && val >= hi * 1.5) {
    return("1")
  }
  "2"
}

vs_pos_loc <- function(testcd) {
  if (testcd %in% c("SYSBP", "DIABP")) {
    return(list(pos = "1", loc = "1"))
  }
  if (testcd == "PULSE") {
    return(list(pos = "1", loc = "3"))
  }
  if (testcd == "TEMP") {
    return(list(pos = "", loc = "2"))
  }
  list(pos = "", loc = "")
}

pe_method <- function(testcd) {
  if (testcd %in% c("CHEST", "CARDIO")) {
    return("4")
  }
  if (testcd %in% c("ABDOMEN", "MUSSKE", "LYMSYS")) {
    return("2")
  }
  "1"
}

build_dm <- function(subjects) {
  cols <- c(
    SYS_COLS, "BRTHDTC", "AGE", "AGEU", "SEX", "RACE", "ETHNIC", "ETHNGRP", "EDULVL",
    "COUNTRY", "RFICDAT", "RFICTIM", "RFICDTC", "RFSTDTC", "RFENDTC", "RFXSTDTC",
    "RFXENDTC", "RFPENDTC", "DTHDTC", "DMDTC", "ARMCD", "ARM", "ARMNRS"
  )
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    b$add(
      sys_vals(subj, "Screening", 10L, "Demographics", "DM", 1L),
      list(
        BRTHDTC = iso_date(subj$BRTHDTC),
        AGE = subj$AGE,
        AGEU = "1",
        SEX = subj$SEX,
        RACE = subj$RACE,
        ETHNIC = subj$ETHNIC,
        ETHNGRP = subj$ETHNGRP,
        EDULVL = subj$EDULVL,
        COUNTRY = "CHN",
        RFICDAT = iso_date(subj$SCREEN_DATE),
        RFICTIM = subj$CONSENT_TIME,
        RFICDTC = subj$RFICDTC,
        RFSTDTC = subj$RFSTDTC,
        RFENDTC = subj$RFENDTC,
        RFXSTDTC = subj$RFXSTDTC,
        RFXENDTC = subj$RFXENDTC,
        RFPENDTC = subj$RFPENDTC,
        DTHDTC = "",
        DMDTC = iso_date(subj$SCREEN_DATE),
        ARMCD = subj$ARMCD,
        ARM = subj$ARM,
        ARMNRS = subj$ARMNRS
      )
    )
  }
  b$data()
}

sv_contact <- function(subj, visitnum, occurred) {
  if (!isTRUE(occurred)) {
    return("")
  }
  key <- as.character(visitnum)
  if (nzchar(subj$VIDEO_V) && subj$VIDEO_V == key) {
    return("3")
  }
  if (nzchar(subj$PHONE_V) && subj$PHONE_V == key) {
    return("2")
  }
  "1"
}

build_sv <- function(subjects, visits) {
  cols <- c(SYS_COLS, "SVPRESP", "SVOCCUR", "SVREASOC", "SVCNTMOD", "SVSTDTC", "SVSTTM", "SVENDTC", "SVENTM", "SVUPDES")
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    rec <- 0L
    for (v in seq_len(nrow(visits))) {
      vis <- visits[v, , drop = FALSE]
      attended <- TRUE
      if (subj$SUBJSTA == "Screen Failure" && vis$EPOCH != "SCREENING") {
        next
      }
      if (subj$SUBJSTA == "Early Termination" && vis$VISITDY > 29L) {
        next
      }
      if (isTRUE(subj$MISS_FU) && vis$EPOCH == "FOLLOW-UP") {
        attended <- FALSE
      }
      rec <- rec + 1L
      # Screening is the consent day. Later visits use the Day-1 anchor.
      when <- if (subj$SUBJSTA == "Screen Failure") {
        subj$SCREEN_DATE
      } else {
        visit_on(subj$BASE_DATE, vis$VISITDY)
      }
      start_tm <- if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "09:30" else "07:30"
      end_tm <- if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "11:30" else "11:00"
      b$add(
        sys_vals(subj, vis$VISIT, vis$VISITNUM, "Subject Visits", "SV", rec),
        list(
          SVPRESP = "1",
          SVOCCUR = if (attended) "1" else "2",
          SVREASOC = if (attended) "" else "Subject traveling",
          SVCNTMOD = sv_contact(subj, vis$VISITNUM, attended),
          SVSTDTC = if (attended) iso_date(when) else "",
          SVSTTM = if (attended) start_tm else "",
          SVENDTC = if (attended) iso_date(when) else "",
          SVENTM = if (attended) end_tm else "",
          SVUPDES = ""
        )
      )
    }
  }
  b$data()
}

build_se <- function(subjects, visits) {
  cols <- c(SYS_COLS, "ETCD", "ELEMENT", "TAETORD", "EPOCH", "SESTDTC", "SEENDTC")
  b <- new_builder(cols)
  elements <- data.frame(
    ETCD = c("SCREEN", "BASE", "TREAT", "FU"),
    ELEMENT = c("Screening", "Baseline", "Treatment", "Follow-up"),
    TAETORD = c(1L, 2L, 3L, 4L),
    EPOCH = c("SCREENING", "BASELINE", "TREATMENT", "FOLLOW-UP"),
    VISIT = c("Screening", "Baseline (Day 1)", "Baseline (Day 1)", "Safety Follow-Up (Day 71)"),
    VISITNUM = c(10L, 20L, 20L, 60L),
    stringsAsFactors = FALSE
  )
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    use <- if (subj$SUBJSTA == "Screen Failure") elements[1L, , drop = FALSE] else {
      if (subj$SUBJSTA == "Early Termination") elements[1:3, , drop = FALSE] else elements
    }
    for (k in seq_len(nrow(use))) {
      el <- use[k, , drop = FALSE]
      if (el$ETCD == "SCREEN" && subj$SUBJSTA == "Screen Failure") {
        start <- subj$RFICDTC
        end <- iso_dt(subj$SCREEN_DATE, "12:00")
      } else if (el$ETCD == "SCREEN") {
        start <- subj$RFICDTC
        end <- iso_dt(add_days(subj$BASE_DATE, -1L), "23:59")
      } else if (el$ETCD == "BASE") {
        start <- iso_dt(subj$BASE_DATE, "00:00")
        end <- iso_dt(subj$BASE_DATE, "08:59")
      } else if (el$ETCD == "TREAT") {
        start <- subj$RFXSTDTC
        # Keep the end-of-treatment visit inside the element. RFXENDTC stays the last dose.
        end <- if (subj$SUBJSTA == "Early Termination") {
          subj$RFENDTC
        } else {
          iso_dt(as.Date(substr(subj$RFXENDTC, 1L, 10L)), "23:59")
        }
      } else {
        last_dose <- as.Date(substr(subj$RFXENDTC, 1L, 10L))
        start <- iso_dt(add_days(last_dose, 1L), "00:00")
        end <- subj$RFENDTC
      }
      b$add(
        sys_vals(subj, el$VISIT, el$VISITNUM, "Subject Elements", "SE", k),
        list(
          ETCD = el$ETCD,
          ELEMENT = el$ELEMENT,
          TAETORD = el$TAETORD,
          EPOCH = el$EPOCH,
          SESTDTC = start,
          SEENDTC = end
        )
      )
    }
  }
  b$data()
}

build_ds <- function(subjects) {
  cols <- c(SYS_COLS, "DSTERM", "DSDECOD", "DSCAT", "DSSCAT", "DSSTDTC")
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    rec <- 0L
    add <- function(term, decod, cat, scat, when, visit, visitnum) {
      rec <<- rec + 1L
      b$add(
        sys_vals(subj, visit, visitnum, "Disposition", "DS", rec),
        list(
          DSTERM = term,
          DSDECOD = decod,
          DSCAT = cat,
          DSSCAT = scat,
          DSSTDTC = when
        )
      )
    }
    add("Informed Consent Obtained", "9", "2", "CONSENT", subj$RFICDTC, "Screening", 10L)
    if (subj$SUBJSTA == "Screen Failure") {
      add("Screen Failure", "4", "1", "END OF STUDY", iso_dt(subj$SCREEN_DATE, "12:00"), "Screening", 10L)
    } else {
      add("Randomized", "9", "2", "TREATMENT ASSIGNMENT", iso_dt(subj$BASE_DATE, "08:30"), "Baseline (Day 1)", 20L)
      if (subj$SUBJSTA == "Completed") {
        add("Completed", "1", "1", "END OF STUDY", subj$RFENDTC, "Safety Follow-Up (Day 71)", 60L)
      } else if (subj$ET_REASON == "ADVERSE EVENT") {
        add("Adverse Event", "2", "1", "END OF STUDY", subj$RFENDTC, "Week 4 (Day 29)", 40L)
      } else {
        add("Withdrawal by Subject", "3", "1", "END OF STUDY", subj$RFENDTC, "Week 4 (Day 29)", 40L)
      }
    }
  }
  b$data()
}

build_ie <- function(subjects) {
  cols <- c(SYS_COLS, "IESPID", "IETESTCD", "IECAT", "IEORRES", "IEDTC")
  b <- new_builder(cols)
  sf <- which(subjects$SUBJSTA == "Screen Failure")
  for (k in seq_along(sf)) {
    subj <- subjects[sf[[k]], , drop = FALSE]
    crit <- IE_LIBRARY[((k - 1L) %% nrow(IE_LIBRARY)) + 1L, , drop = FALSE]
    b$add(
      sys_vals(subj, "Screening", 10L, "Inclusion Exclusion", "IE", 1L),
      list(
        IESPID = sprintf("IE-%s-%s-01", subj$SITEID, subj$SUBJID),
        IETESTCD = crit$IETESTCD,
        IECAT = crit$IECAT,
        IEORRES = crit$fail_result,
        IEDTC = iso_dt(subj$SCREEN_DATE, "11:30")
      )
    )
  }
  b$data()
}

build_ec <- function(subjects, visits) {
  cols <- c(
    SYS_COLS, "ECSPID", "ECGRPID", "ECLNKID", "ECTRT", "ECCAT", "ECPRESP", "ECOCCUR",
    "ECDOSE", "ECDOSTXT", "ECDOSU", "ECDOSFRM", "ECDOSFRQ", "ECROUTE", "ECADJ",
    "ECSTDTC", "ECSTTM", "ECENDTC", "ECENTM", "ECREASND", "LOT"
  )
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    plan <- exposure_visits(subj, visits)
    if (!nrow(plan)) {
      next
    }
    for (v in seq_len(nrow(plan))) {
      vis <- plan[v, , drop = FALSE]
      not_given <- isTRUE(subj$EC_ND) && vis$VISITDY == 15L
      given <- !not_given
      b$add(
        sys_vals(subj, vis$VISIT, vis$VISITNUM, "Exposure as Collected", "EC", v),
        list(
          ECSPID = sprintf("EC-%s-%s-%02d", subj$SITEID, subj$SUBJID, v),
          ECGRPID = "1",
          ECLNKID = sprintf("LNK-%s-%s-V%s", subj$SITEID, subj$SUBJID, vis$VISITNUM),
          ECTRT = unname(ARM_TRT[[subj$ARMCD]]),
          ECCAT = "STUDY DRUG",
          ECPRESP = "1",
          ECOCCUR = if (given) "1" else "2",
          ECDOSE = if (given) unname(ARM_DOSE[[subj$ARMCD]]) else "",
          ECDOSTXT = "",
          ECDOSU = if (given) "mg" else "",
          ECDOSFRM = "1",
          ECDOSFRQ = "1",
          ECROUTE = "1",
          ECADJ = "",
          ECSTDTC = iso_date(visit_on(subj$BASE_DATE, vis$VISITDY)),
          ECSTTM = "09:00",
          ECENDTC = if (given) iso_date(visit_on(subj$BASE_DATE, vis$VISITDY)) else "",
          ECENTM = if (given) "09:00" else "",
          ECREASND = if (given) "" else "Subject did not take the scheduled dose",
          LOT = if (given) unname(ARM_LOT[[subj$ARMCD]]) else ""
        )
      )
    }
  }
  b$data()
}

build_ae <- function(subjects) {
  cols <- c(
    SYS_COLS, "AESPID", "AETERM", "AEDECOD", "AEBODSYS", "AESTDTC", "AESTTM", "AEENDTC", "AEENTM",
    "AEENRTPT", "AEENTPT", "AESEV", "AESER", "AEACN", "AEREL", "AEOUT",
    "AESCONG", "AESDISAB", "AESDTH", "AESHOSP", "AESLIFE", "AESMIE", "AECONTRT", "AEDIS"
  )
  b <- new_builder(cols)
  flags <- function(ser, hosp) {
    list(
      AESER = if (ser) "1" else "2",
      AESCONG = "2",
      AESDISAB = "2",
      AESDTH = "2",
      AESHOSP = if (hosp) "1" else "2",
      AESLIFE = "2",
      AESMIE = "2"
    )
  }
  push <- function(subj, recrep, term, start, sttm, end, entm, enrtpt, entpt, sev, acn, rel, out, ser, hosp, contrt, dis, visit, visitnum) {
    b$add(
      sys_vals(subj, visit, visitnum, "Adverse Events", "AE", recrep),
      list(
        AESPID = sprintf("AE-%s-%s-%02d", subj$SITEID, subj$SUBJID, recrep),
        AETERM = term,
        AEDECOD = "",
        AEBODSYS = "",
        AESTDTC = start,
        AESTTM = sttm,
        AEENDTC = end,
        AEENTM = entm,
        AEENRTPT = enrtpt,
        AEENTPT = entpt,
        AESEV = sev,
        AEACN = acn,
        AEREL = rel,
        AEOUT = out,
        AECONTRT = contrt,
        AEDIS = dis
      ),
      flags(ser, hosp)
    )
  }
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    if (subj$SUBJSTA == "Screen Failure") {
      next
    }
    rec <- 1L
    start <- add_days(subj$BASE_DATE, 10L)
    term <- ae_term_text(i)
    if (isTRUE(subj$SAE)) {
      push(
        subj, rec, term, iso_date(add_days(subj$BASE_DATE, 7L)), "15:10",
        iso_date(add_days(subj$BASE_DATE, 12L)), "09:40", "", "",
        "3", "4", "3", "1", TRUE, TRUE, "1", "",
        "Week 2 (Day 15)", 30L
      )
    } else if (isTRUE(subj$PARTIAL_AE)) {
      push(
        subj, rec, term, format(start, "%Y-%m"), "",
        iso_date(add_days(start, 6L)), "", "", "",
        "1", "1", "2", "1", FALSE, FALSE, "2", "",
        "Week 2 (Day 15)", 30L
      )
    } else if (subj$SUBJSTA == "Early Termination" && subj$ET_REASON == "ADVERSE EVENT") {
      onset <- add_days(visit_on(subj$BASE_DATE, 29L), -3L)
      push(
        subj, rec, term, iso_date(onset), "18:05",
        iso_date(visit_on(subj$BASE_DATE, 29L)), "10:00", "", "",
        "3", "5", "4", "2", FALSE, FALSE, "1", "1",
        "Week 4 (Day 29)", 40L
      )
    } else {
      push(
        subj, rec, term, iso_date(start), "14:20",
        iso_date(add_days(start, 5L)), "08:15", "", "",
        if (i %% 3L == 0L) "2" else "1", "1", if (i %% 2L == 0L) "3" else "1", "1",
        FALSE, FALSE, "2", "",
        "Week 2 (Day 15)", 30L
      )
    }
    if (isTRUE(subj$ONGO_AE)) {
      push(
        subj, 2L, ae_term_text(i + 3L),
        iso_date(add_days(subj$BASE_DATE, 18L)), "16:45",
        "", "", "1", "END OF STUDY",
        "2", "1", "3", "3", FALSE, FALSE, "2", "",
        "Week 4 (Day 29)", 40L
      )
    }
  }
  b$data()
}

build_cm <- function(subjects) {
  cols <- c(
    SYS_COLS, "CMSPID", "CMTRT", "CMDECOD", "CMCAT", "CMINDC",
    "CMDOSE", "CMDOSTXT", "CMDOSU", "CMDOSFRM", "CMDOSFRQ", "CMROUTE",
    "CMSTDTC", "CMENDTC", "CMENRTPT", "CMENTPT", "CMRELAE"
  )
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    drug1 <- CM_DRUGS[[((i - 1L) %% length(CM_DRUGS)) + 1L]]
    drug2 <- CM_DRUGS[[(i %% length(CM_DRUGS)) + 1L]]
    b$add(
      sys_vals(subj, "Screening", 10L, "Concomitant Medications", "CM", 1L),
      list(
        CMSPID = sprintf("CM-%s-%s-01", subj$SITEID, subj$SUBJID),
        CMTRT = drug1,
        CMDECOD = "",
        CMCAT = "PRIOR",
        CMINDC = "Essential hypertension",
        CMDOSE = if (i %% 2L == 0L) "25" else "10",
        CMDOSTXT = "",
        CMDOSU = "mg",
        CMDOSFRM = "1",
        CMDOSFRQ = "1",
        CMROUTE = "1",
        CMSTDTC = "2024-11-01",
        CMENDTC = "2025-06-01",
        CMENRTPT = "",
        CMENTPT = "",
        CMRELAE = ""
      )
    )
    ongoing <- isTRUE(subj$ONGO_CM)
    text_dose <- !ongoing && (i %% 2L == 1L)
    end <- if (ongoing) "" else if (subj$SUBJSTA == "Screen Failure") iso_date(subj$SCREEN_DATE) else iso_date(visit_on(subj$BASE_DATE, 57L))
    if (subj$SUBJSTA == "Early Termination" && !ongoing) {
      end <- iso_date(visit_on(subj$BASE_DATE, 29L))
    }
    b$add(
      sys_vals(subj, if (subj$SUBJSTA == "Screen Failure") "Screening" else "Baseline (Day 1)", if (subj$SUBJSTA == "Screen Failure") 10L else 20L, "Concomitant Medications", "CM", 2L),
      list(
        CMSPID = sprintf("CM-%s-%s-02", subj$SITEID, subj$SUBJID),
        CMTRT = drug2,
        CMDECOD = "",
        CMCAT = "CONCOMITANT",
        CMINDC = if (isTRUE(subj$CM_REL)) "Headache" else "Nutritional supplementation",
        CMDOSE = if (text_dose || ongoing) "" else "5",
        CMDOSTXT = if (text_dose || ongoing) "1 tablet at bedtime" else "",
        CMDOSU = if (text_dose || ongoing) "" else "mg",
        CMDOSFRM = "1",
        CMDOSFRQ = if (text_dose) "6" else "1",
        CMROUTE = "1",
        CMSTDTC = if (subj$SUBJSTA == "Screen Failure") iso_date(subj$SCREEN_DATE) else iso_date(subj$BASE_DATE),
        CMENDTC = end,
        CMENRTPT = if (ongoing) "1" else "",
        CMENTPT = if (ongoing) "END OF STUDY" else "",
        CMRELAE = if (isTRUE(subj$CM_REL)) "1" else ""
      )
    )
  }
  b$data()
}

build_mh <- function(subjects) {
  cols <- c(SYS_COLS, "MHTERM", "MHDECOD", "MHCAT", "MHBODSYS", "MHSTDTC", "MHENDTC", "MHENRTPT", "MHENTPT", "MHNOTE")
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    b$add(
      sys_vals(subj, "Screening", 10L, "Medical History", "MH", 1L),
      list(
        MHTERM = "Essential hypertension",
        MHDECOD = "",
        MHCAT = "GENERAL HISTORY",
        MHBODSYS = "",
        MHSTDTC = "2015",
        MHENDTC = "",
        MHENRTPT = "1",
        MHENTPT = "SCREENING",
        MHNOTE = "Chronic condition documented at screening."
      )
    )
    b$add(
      sys_vals(subj, "Screening", 10L, "Medical History", "MH", 2L),
      list(
        MHTERM = "Hyperlipidemia",
        MHDECOD = "",
        MHCAT = "GENERAL HISTORY",
        MHBODSYS = "",
        MHSTDTC = "2019-06",
        MHENDTC = "2022-11-15",
        MHENRTPT = "",
        MHENTPT = "",
        MHNOTE = ""
      )
    )
  }
  b$data()
}

build_su <- function(subjects) {
  cols <- c(
    SYS_COLS, "SUSPID", "SUTRT", "SUDECOD", "SUCAT", "SUPRESP", "SUOCCUR",
    "SUDOSTXT", "SUDUR", "SUSTDTC", "SUENDTC", "SUENRTPT", "SUENTPT"
  )
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    tobacco <- (i %% 3L) != 0L
    alcohol <- (i %% 2L) == 0L
    years_t <- 5L + (i %% 11L)
    years_a <- 2L + (i %% 7L)
    push <- function(recrep, trt, cat, occur, text, years, ongoing) {
      b$add(
        sys_vals(subj, "Screening", 10L, "Substance Use", "SU", recrep),
        list(
          SUSPID = sprintf("SU-%s-%s-%02d", subj$SITEID, subj$SUBJID, recrep),
          SUTRT = trt,
          SUDECOD = "",
          SUCAT = cat,
          SUPRESP = "1",
          SUOCCUR = if (occur) "1" else "2",
          SUDOSTXT = if (occur) text else "",
          SUDUR = if (occur) sprintf("P%dY", years) else "",
          SUSTDTC = if (occur) sprintf("%04d", 2026L - years - 1L) else "",
          SUENDTC = "",
          SUENRTPT = if (occur && ongoing) "1" else "",
          SUENTPT = if (occur && ongoing) "SCREENING" else ""
        )
      )
    }
    push(1L, "Tobacco", "TOBACCO", tobacco, "10 cigarettes per day", years_t, TRUE)
    push(2L, "Alcohol", "ALCOHOL", alcohol, "2 standard drinks per week", years_a, FALSE)
    if (alcohol) {
      # Alcohol use stopped before consent. The row was just appended.
    }
  }
  out <- b$data()
  alcohol <- out$SUCAT == "ALCOHOL" & out$SUOCCUR == "1"
  out$SUENDTC[alcohol] <- "2025-12-01"
  out$SUENRTPT[alcohol] <- ""
  out$SUENTPT[alcohol] <- ""
  out
}

finding_date <- function(subj, vis) {
  if (subj$SUBJSTA == "Screen Failure" || is.na(subj$BASE_DATE)) {
    return(subj$SCREEN_DATE)
  }
  visit_on(subj$BASE_DATE, vis$VISITDY)
}

build_vs <- function(subjects, visits) {
  cols <- c(SYS_COLS, "VSTESTCD", "VSORRES", "VSORRESU", "VSSTAT", "VSREASND", "VSPOS", "VSLOC", "VSDTC", "VSTM")
  tests <- visits
  b <- new_builder(cols)
  vs_tests <- c("SYSBP", "DIABP", "PULSE", "TEMP", "HEIGHT", "WEIGHT", "BMI")
  units <- c(SYSBP = "mmHg", DIABP = "mmHg", PULSE = "beats/min", TEMP = "C", HEIGHT = "cm", WEIGHT = "kg", BMI = "kg/m2")
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    plan <- subject_visits(subj, visits)
    rec <- 0L
    for (v in seq_len(nrow(plan))) {
      vis <- plan[v, , drop = FALSE]
      if (isTRUE(subj$MISS_FU) && vis$EPOCH == "FOLLOW-UP") {
        next
      }
      when <- finding_date(subj, vis)
      drop <- 0
      if (!is.na(vis$VISITDY) && vis$VISITDY >= 15L && subj$ARMCD == "OS101-HD") {
        drop <- 12
      } else if (!is.na(vis$VISITDY) && vis$VISITDY >= 15L && subj$ARMCD == "OS101-LD") {
        drop <- 8
      } else if (!is.na(vis$VISITDY) && vis$VISITDY >= 15L && subj$ARMCD == "PBO") {
        drop <- 2
      }
      sbp <- subj$SBP - drop
      dbp <- min(subj$DBP - as.integer(round(drop * 0.5)), sbp - 15L)
      weight <- round(subj$WEIGHT + (v - 1L) * if (subj$ARMCD == "PBO") 0.15 else -0.2, 1)
      if (weight < 40) {
        weight <- 40
      }
      bmi <- round(weight / (subj$HEIGHT / 100) ^ 2, 1)
      values <- c(
        SYSBP = fmt_num(sbp, 0),
        DIABP = fmt_num(dbp, 0),
        PULSE = fmt_num(clamp(rnorm(1, 74, 4), 52, 110), 0),
        TEMP = fmt_num(clamp(rnorm(1, 36.6, 0.15), 36, 37.4), 1),
        HEIGHT = fmt_num(subj$HEIGHT, 1),
        WEIGHT = fmt_num(weight, 1),
        BMI = fmt_num(bmi, 1)
      )
      for (testcd in vs_tests) {
        rec <- rec + 1L
        loc <- vs_pos_loc(testcd)
        b$add(
          sys_vals(subj, vis$VISIT, vis$VISITNUM, "Vital Signs", "VS", rec),
          list(
            VSTESTCD = testcd,
            VSORRES = unname(values[[testcd]]),
            VSORRESU = unname(units[[testcd]]),
            VSSTAT = "",
            VSREASND = "",
            VSPOS = loc$pos,
            VSLOC = loc$loc,
            VSDTC = iso_date(when),
            VSTM = if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "10:00" else "07:40"
          )
        )
      }
    }
  }
  b$data()
}

build_eg <- function(subjects, visits, tests) {
  cols <- c(SYS_COLS, "EGTESTCD", "EGORRES", "EGORRESU", "EGSTAT", "EGREASND", "EGMETHOD", "EGCLSIG", "EGDTC", "EGTM")
  panel <- tests[tests$Domain == "EG", , drop = FALSE]
  numeric_panel <- panel[panel$Result_Type == "Numeric", , drop = FALSE]
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    plan <- subject_visits(subj, visits)
    rec <- 0L
    for (v in seq_len(nrow(plan))) {
      vis <- plan[v, , drop = FALSE]
      if (isTRUE(subj$MISS_FU) && vis$EPOCH == "FOLLOW-UP") {
        next
      }
      when <- finding_date(subj, vis)
      page_nd <- isTRUE(subj$EG_ND) && vis$VISITDY == 15L
      if (page_nd) {
        rec <- rec + 1L
        b$add(
          sys_vals(subj, vis$VISIT, vis$VISITNUM, "ECG", "EG", rec),
          list(
            EGTESTCD = "",
            EGORRES = "",
            EGORRESU = "",
            EGSTAT = "1",
            EGREASND = "ECG equipment unavailable",
            EGMETHOD = "",
            EGCLSIG = "",
            EGDTC = iso_date(when),
            EGTM = if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "10:20" else "08:00"
          )
        )
        next
      }
      abnormal <- FALSE
      for (t in seq_len(nrow(numeric_panel))) {
        spec <- numeric_panel[t, , drop = FALSE]
        digits <- unname(TEST_DIGITS[[spec$TESTCD]])
        result <- draw_bounded(spec$TESTCD, spec$Ref_Low, spec$Ref_High, digits)
        # One deterministic clinically significant QTc so SUPPEG has a real source value.
        if (spec$TESTCD == "QTCF" && i == 1L && vis$VISITNUM == 20L) {
          result <- "468"
          abnormal <- TRUE
        }
        val <- as.numeric(result)
        hi <- suppressWarnings(as.numeric(spec$Ref_High))
        if (!is.na(hi) && val > hi && spec$TESTCD == "QTCF") {
          abnormal <- TRUE
        }
        rec <- rec + 1L
        b$add(
          sys_vals(subj, vis$VISIT, vis$VISITNUM, "ECG", "EG", rec),
          list(
            EGTESTCD = spec$TESTCD,
            EGORRES = result,
            EGORRESU = spec$Standard_Unit,
            EGSTAT = "",
            EGREASND = "",
            EGMETHOD = "1",
            EGCLSIG = "",
            EGDTC = iso_date(when),
            EGTM = if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "10:20" else "08:00"
          )
        )
      }
      rec <- rec + 1L
      b$add(
        sys_vals(subj, vis$VISIT, vis$VISITNUM, "ECG", "EG", rec),
        list(
          EGTESTCD = "INTP",
          EGORRES = if (abnormal) "ABNORMAL, CLINICALLY SIGNIFICANT" else "NORMAL",
          EGORRESU = "",
          EGSTAT = "",
          EGREASND = "",
          EGMETHOD = "1",
          EGCLSIG = if (abnormal) "1" else "",
          EGDTC = iso_date(when),
          EGTM = if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "10:20" else "08:00"
        )
      )
    }
  }
  b$data()
}

build_lb <- function(subjects, visits, tests) {
  cols <- c(
    SYS_COLS, "LBTESTCD", "LBORRES", "LBORRESU", "LBORNRLO", "LBORNRHI",
    "LBNRIND", "LBSTAT", "LBREASND", "LBCLSIG", "LBDTC", "LBTM"
  )
  panel <- tests[tests$Domain == "LB", , drop = FALSE]
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    plan <- subject_visits(subj, visits)
    rec <- 0L
    for (v in seq_len(nrow(plan))) {
      vis <- plan[v, , drop = FALSE]
      if (isTRUE(subj$MISS_FU) && vis$EPOCH == "FOLLOW-UP") {
        next
      }
      when <- finding_date(subj, vis)
      for (t in seq_len(nrow(panel))) {
        spec <- panel[t, , drop = FALSE]
        rec <- rec + 1L
        if (spec$TESTCD == "HCG") {
          result <- "NEGATIVE"
          ind <- "1"
          clsig <- ""
        } else {
          digits <- unname(TEST_DIGITS[[spec$TESTCD]])
          result <- draw_bounded(spec$TESTCD, spec$Ref_Low, spec$Ref_High, digits)
          if (spec$TESTCD == "ALT" && i == 2L && vis$VISITNUM == 10L) {
            result <- "72"
          }
          ind <- nr_ind(result, spec$Ref_Low, spec$Ref_High)
          clsig <- clsig_for(ind, result, spec$Ref_High)
        }
        b$add(
          sys_vals(subj, vis$VISIT, vis$VISITNUM, "Laboratory", "LB", rec),
          list(
            LBTESTCD = spec$TESTCD,
            LBORRES = result,
            LBORRESU = spec$Standard_Unit,
            LBORNRLO = spec$Ref_Low,
            LBORNRHI = spec$Ref_High,
            LBNRIND = ind,
            LBSTAT = "",
            LBREASND = "",
            LBCLSIG = clsig,
            LBDTC = iso_date(when),
            LBTM = if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "10:40" else "08:15"
          )
        )
      }
    }
  }
  b$data()
}

build_pe <- function(subjects, visits, tests) {
  cols <- c(SYS_COLS, "PETESTCD", "PEORRES", "PEORRESU", "PESTAT", "PEREASND", "PEMETHOD", "PECLSIG", "PECOMM", "PEDTC", "PETM")
  panel <- tests[tests$Domain == "PE", , drop = FALSE]
  b <- new_builder(cols)
  for (i in seq_len(nrow(subjects))) {
    subj <- subjects[i, , drop = FALSE]
    plan <- subject_visits(subj, visits)
    rec <- 0L
    for (v in seq_len(nrow(plan))) {
      vis <- plan[v, , drop = FALSE]
      if (isTRUE(subj$MISS_FU) && vis$EPOCH == "FOLLOW-UP") {
        next
      }
      when <- finding_date(subj, vis)
      if (isTRUE(subj$PE_ND) && vis$VISITDY == 29L) {
        rec <- rec + 1L
        b$add(
          sys_vals(subj, vis$VISIT, vis$VISITNUM, "Physical Examination", "PE", rec),
          list(
            PETESTCD = "",
            PEORRES = "",
            PEORRESU = "",
            PESTAT = "1",
            PEREASND = "Subject declined the physical examination",
            PEMETHOD = "",
            PECLSIG = "",
            PECOMM = "",
            PEDTC = iso_date(when),
            PETM = if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "11:00" else "08:35"
          )
        )
        next
      }
      for (t in seq_len(nrow(panel))) {
        spec <- panel[t, , drop = FALSE]
        abnormal <- i == 3L && vis$VISITNUM == 20L && spec$TESTCD == "CARDIO"
        rec <- rec + 1L
        b$add(
          sys_vals(subj, vis$VISIT, vis$VISITNUM, "Physical Examination", "PE", rec),
          list(
            PETESTCD = spec$TESTCD,
            PEORRES = if (abnormal) "ABNORMAL, CLINICALLY SIGNIFICANT" else "NORMAL",
            PEORRESU = "",
            PESTAT = "",
            PEREASND = "",
            PEMETHOD = pe_method(spec$TESTCD),
            PECLSIG = if (abnormal) "1" else "",
            PECOMM = if (abnormal) "Irregular rhythm assessed as clinically significant." else "",
            PEDTC = iso_date(when),
            PETM = if (!is.na(vis$VISITDY) && vis$VISITDY < 1L) "11:00" else "08:35"
          )
        )
      }
    }
  }
  b$data()
}

stamp_subject_dates <- function(subjects, visits) {
  subjects$CONSENT_TIME <- sprintf("09:%02d", (subjects$IDX - 1L) %% 20L)
  n <- nrow(subjects)
  subjects$RFICDTC <- character(n)
  subjects$RFSTDTC <- character(n)
  subjects$RFXSTDTC <- character(n)
  subjects$RFXENDTC <- character(n)
  subjects$RFENDTC <- character(n)
  subjects$RFPENDTC <- character(n)
  for (i in seq_len(n)) {
    subjects$RFICDTC[[i]] <- iso_dt(subjects$SCREEN_DATE[[i]], subjects$CONSENT_TIME[[i]])
    if (subjects$SUBJSTA[[i]] == "Screen Failure") {
      # No subject reference start: the subject was not randomized and received no treatment.
      subjects$RFSTDTC[[i]] <- ""
      subjects$RFENDTC[[i]] <- iso_dt(subjects$SCREEN_DATE[[i]], "12:00")
      next
    }
    subjects$RFSTDTC[[i]] <- iso_dt(subjects$BASE_DATE[[i]], "08:30")
    subjects$RFXSTDTC[[i]] <- iso_dt(subjects$BASE_DATE[[i]], "09:00")
    last_dy <- if (subjects$SUBJSTA[[i]] == "Early Termination") 15L else 57L
    subjects$RFXENDTC[[i]] <- iso_dt(visit_on(subjects$BASE_DATE[[i]], last_dy), "09:00")
    end_dy <- if (subjects$SUBJSTA[[i]] == "Early Termination") 29L else 71L
    subjects$RFENDTC[[i]] <- iso_dt(visit_on(subjects$BASE_DATE[[i]], end_dy), "11:00")
  }
  subjects$RFPENDTC <- subjects$RFENDTC
  subjects
}

empty_manifest <- function() {
  bind_named(list(), MANIFEST_COLS)
}

record_ref <- function(domain, row) {
  test <- ""
  for (cand in c("LBTESTCD", "EGTESTCD", "VSTESTCD", "PETESTCD", "AESPID", "CMSPID", "ECSPID")) {
    if (!is.null(row[[cand]]) && nzchar(chr(row[[cand]]))) {
      test <- chr(row[[cand]])
      break
    }
  }
  paste(
    domain,
    paste0("SITE=", chr(row$SITEID)),
    paste0("SUBJ=", chr(row$SUBJID)),
    paste0("RECREP=", chr(row$RECREP)),
    paste0("VISIT=", chr(row$VISITNUM)),
    paste0("KEY=", test),
    sep = "|"
  )
}

shift_date <- function(iso, days) {
  raw <- substr(chr(iso), 1L, 10L)
  if (!grepl("^\\d{4}-\\d{2}-\\d{2}$", raw)) {
    return(chr(iso))
  }
  iso_date(add_days(as.Date(raw), days))
}

inject_selected_faults <- function(tables, subjects, fault_ids, output_dir) {
  orphan <- file.path(output_dir, "SUPPAE_orphan_stress.csv")
  if (file.exists(orphan)) {
    unlink(orphan)
  }
  rows <- list()
  add_fault <- function(id, domain, subjid, ref, variable, value, description) {
    rows[[length(rows) + 1L]] <<- list(
      Fault_ID = id,
      Domain = domain,
      SUBJID = subjid,
      Record_Ref = ref,
      Variable = variable,
      Injected_Value = value,
      Expected_Check_ID = id,
      Description = description
    )
  }
  want <- function(id) id %in% fault_ids
  used_ae <- rep(FALSE, nrow(tables$AE_raw))
  take_ae <- function(pred) {
    hit <- which(pred & !used_ae)
    if (!length(hit)) {
      stop("No AE_raw row is available for a requested fault.")
    }
    i <- hit[[1L]]
    used_ae[i] <<- TRUE
    i
  }
  # Ongoing rows are reserved for TIME-ONGO-END-001.
  not_ongoing <- function(ae) {
    ae$AEENRTPT != "1"
  }

  if (want("DTC-TIMEONLY-001")) {
    lb <- tables$LB_raw
    i <- which(nzchar(lb$LBORRES) & nzchar(lb$LBDTC) & nzchar(lb$LBTM) & !nzchar(lb$LBSTAT))[[1L]]
    kept <- lb$LBTM[[i]]
    lb$LBDTC[[i]] <- ""
    tables$LB_raw <- lb
    add_fault(
      "DTC-TIMEONLY-001", "LB", lb$SUBJID[[i]], record_ref("LB", lb[i, , drop = FALSE]),
      "LBDTC", paste0("blank date; LBTM=", kept),
      "Collection time is populated and the collection date is blank."
    )
    sv <- tables$SV_raw
    j <- which(sv$SVOCCUR == "1" & nzchar(sv$SVENDTC) & nzchar(sv$SVENTM))[[1L]]
    kept_tm <- sv$SVENTM[[j]]
    sv$SVENDTC[[j]] <- ""
    tables$SV_raw <- sv
    add_fault(
      "DTC-TIMEONLY-001", "SV", sv$SUBJID[[j]], record_ref("SV", sv[j, , drop = FALSE]),
      "SVENDTC", paste0("blank date; SVENTM=", kept_tm),
      "Visit end time is populated and the visit end date is blank."
    )
  }

  if (want("DTC-ORDER-001")) {
    ae <- tables$AE_raw
    i <- take_ae(not_ongoing(ae) & grepl("^\\d{4}-\\d{2}-\\d{2}$", ae$AESTDTC) & grepl("^\\d{4}-\\d{2}-\\d{2}$", ae$AEENDTC))
    ae$AEENDTC[[i]] <- shift_date(ae$AESTDTC[[i]], -10L)
    ae$AEENTM[[i]] <- ""
    tables$AE_raw <- ae
    add_fault(
      "DTC-ORDER-001", "AE", ae$SUBJID[[i]], record_ref("AE", ae[i, , drop = FALSE]),
      "AEENDTC", ae$AEENDTC[[i]],
      "Adverse event end date is earlier than the start date."
    )
    cm <- tables$CM_raw
    j <- which(cm$CMCAT == "PRIOR" & nzchar(cm$CMSTDTC) & nzchar(cm$CMENDTC))[[1L]]
    cm$CMENDTC[[j]] <- "2024-01-15"
    tables$CM_raw <- cm
    add_fault(
      "DTC-ORDER-001", "CM", cm$SUBJID[[j]], record_ref("CM", cm[j, , drop = FALSE]),
      "CMENDTC", cm$CMENDTC[[j]],
      "Medication end date is earlier than the start date."
    )
  }

  if (want("LOGIC-FORM-ROUTE-001")) {
    ec <- tables$EC_raw
    i <- which(ec$ECOCCUR == "1" & ec$SUBJSTA != "Screen Failure")[[1L]]
    ec$ECDOSFRM[[i]] <- "TABLET"
    ec$ECROUTE[[i]] <- "INTRAVENOUS"
    tables$EC_raw <- ec
    add_fault(
      "LOGIC-FORM-ROUTE-001", "EC", ec$SUBJID[[i]], record_ref("EC", ec[i, , drop = FALSE]),
      "ECDOSFRM|ECROUTE", "TABLET|INTRAVENOUS",
      "Dose form TABLET is combined with route INTRAVENOUS."
    )
  }

  if (want("XDOM-SF-EX-001")) {
    sf <- subjects[subjects$SUBJSTA == "Screen Failure", , drop = FALSE]
    if (!nrow(sf)) {
      stop("A screen-failure subject is required for XDOM-SF-EX-001.")
    }
    subj <- sf[1L, , drop = FALSE]
    ec <- tables$EC_raw
    blank <- ec[1L, , drop = FALSE]
    blank[1L, ] <- ""
    blank$SITENM <- subj$SITENM
    blank$SITEID <- subj$SITEID
    blank$PSTUDYID <- STUDY_ID
    blank$STUDYID <- STUDY_ID
    blank$SUBJID <- subj$SUBJID
    blank$SUBJSTA <- subj$SUBJSTA
    blank$VISIT <- "Baseline (Day 1)"
    blank$VISITNUM <- "20"
    blank$FORMNM <- "Exposure as Collected"
    blank$FORMOID <- "EC"
    blank$RECREP <- "1"
    blank$ECSPID <- sprintf("EC-%s-%s-SF", subj$SITEID, subj$SUBJID)
    blank$ECGRPID <- "1"
    blank$ECLNKID <- sprintf("LNK-%s-%s-V20", subj$SITEID, subj$SUBJID)
    blank$ECTRT <- "OS-101"
    blank$ECCAT <- "STUDY DRUG"
    blank$ECPRESP <- "1"
    blank$ECOCCUR <- "1"
    blank$ECDOSE <- "50"
    blank$ECDOSU <- "mg"
    blank$ECDOSFRM <- "1"
    blank$ECDOSFRQ <- "1"
    blank$ECROUTE <- "1"
    blank$ECSTDTC <- iso_date(subj$SCREEN_DATE)
    blank$ECSTTM <- "09:00"
    blank$ECENDTC <- iso_date(subj$SCREEN_DATE)
    blank$ECENTM <- "09:00"
    blank$LOT <- "SYNLOT-OS101-01"
    tables$EC_raw <- rbind(ec, blank)
    add_fault(
      "XDOM-SF-EX-001", "EC", subj$SUBJID, record_ref("EC", blank),
      "ECOCCUR", "1",
      "Screen-failure subject has an administered study-treatment row."
    )
  }

  if (want("LOGIC-NORMAL-SIG-001")) {
    pe <- tables$PE_raw
    i <- which(pe$PEORRES == "NORMAL" & !nzchar(pe$PECLSIG) & nzchar(pe$PETESTCD))[[1L]]
    pe$PECLSIG[[i]] <- "1"
    tables$PE_raw <- pe
    add_fault(
      "LOGIC-NORMAL-SIG-001", "PE", pe$SUBJID[[i]], record_ref("PE", pe[i, , drop = FALSE]),
      "PECLSIG", "1",
      "NORMAL interpretation is paired with PECLSIG 1 (Y)."
    )
  }

  if (want("CT-UNMAPPED-001")) {
    ae <- tables$AE_raw
    i <- take_ae(not_ongoing(ae) & ae$AESEV %in% c("1", "2", "3"))
    ae$AESEV[[i]] <- "99"
    tables$AE_raw <- ae
    add_fault(
      "CT-UNMAPPED-001", "AE", ae$SUBJID[[i]], record_ref("AE", ae[i, , drop = FALSE]),
      "AESEV", "99",
      "Severity source code 99 is not in the AESEV codelist."
    )
    ec <- tables$EC_raw
    j <- which(ec$ECOCCUR == "1" & !nzchar(ec$ECADJ) & ec$ECROUTE != "INTRAVENOUS")[[1L]]
    ec$ECADJ[[j]] <- "88"
    tables$EC_raw <- ec
    add_fault(
      "CT-UNMAPPED-001", "EC", ec$SUBJID[[j]], record_ref("EC", ec[j, , drop = FALSE]),
      "ECADJ", "88",
      "Dose-adjustment source code 88 is not in the ECADJ codelist."
    )
  }

  if (want("PLC-ORDINAL-001")) {
    ae <- tables$AE_raw
    i <- take_ae(not_ongoing(ae) & nzchar(ae$AETERM) & ae$AETERM != "19")
    ae$AETERM[[i]] <- "19"
    tables$AE_raw <- ae
    add_fault(
      "PLC-ORDINAL-001", "AE", ae$SUBJID[[i]], record_ref("AE", ae[i, , drop = FALSE]),
      "AETERM", "19",
      "Verbatim adverse-event term is the ordinal placeholder 19."
    )
    ds <- tables$DS_raw
    j <- which(ds$DSDECOD == "1")[[1L]]
    ds$DSTERM[[j]] <- "53"
    tables$DS_raw <- ds
    add_fault(
      "PLC-ORDINAL-001", "DS", ds$SUBJID[[j]], record_ref("DS", ds[j, , drop = FALSE]),
      "DSTERM", "53",
      "Disposition term is the ordinal placeholder 53."
    )
  }

  if (want("LOGIC-ND-RESULT-001")) {
    lb <- tables$LB_raw
    i <- which(nzchar(lb$LBORRES) & nzchar(lb$LBDTC) & !nzchar(lb$LBSTAT))[[1L]]
    lb$LBSTAT[[i]] <- "1"
    lb$LBREASND[[i]] <- "Sample not processed"
    tables$LB_raw <- lb
    add_fault(
      "LOGIC-ND-RESULT-001", "LB", lb$SUBJID[[i]], record_ref("LB", lb[i, , drop = FALSE]),
      "LBSTAT", paste0("1|LBORRES=", lb$LBORRES[[i]]),
      "NOT DONE is populated together with a laboratory result."
    )
    eg <- tables$EG_raw
    j <- which(nzchar(eg$EGTESTCD) & eg$EGTESTCD != "INTP" & nzchar(eg$EGORRES) & !nzchar(eg$EGSTAT))[[1L]]
    eg$EGSTAT[[j]] <- "1"
    eg$EGREASND[[j]] <- "Signal artifact"
    tables$EG_raw <- eg
    add_fault(
      "LOGIC-ND-RESULT-001", "EG", eg$SUBJID[[j]], record_ref("EG", eg[j, , drop = FALSE]),
      "EGSTAT", paste0("1|EGORRES=", eg$EGORRES[[j]]),
      "NOT DONE is populated together with an ECG result."
    )
  }

  if (want("LOGIC-DOSE-001")) {
    cm <- tables$CM_raw
    i <- which(nzchar(cm$CMDOSE) & !nzchar(cm$CMDOSTXT) & cm$CMCAT == "PRIOR")
    i <- i[[min(2L, length(i))]]
    cm$CMDOSTXT[[i]] <- "50 mg once daily"
    tables$CM_raw <- cm
    add_fault(
      "LOGIC-DOSE-001", "CM", cm$SUBJID[[i]], record_ref("CM", cm[i, , drop = FALSE]),
      "CMDOSE|CMDOSTXT", paste0(cm$CMDOSE[[i]], "|50 mg once daily"),
      "Numeric dose and free-text dose are both populated."
    )
  }

  if (want("TIME-ONGO-END-001")) {
    ae <- tables$AE_raw
    i <- which(ae$AEENRTPT == "1" & !nzchar(ae$AEENDTC))[[1L]]
    used_ae[i] <- TRUE
    ae$AEENDTC[[i]] <- shift_date(ae$AESTDTC[[i]], 4L)
    tables$AE_raw <- ae
    add_fault(
      "TIME-ONGO-END-001", "AE", ae$SUBJID[[i]], record_ref("AE", ae[i, , drop = FALSE]),
      "AEENDTC", ae$AEENDTC[[i]],
      "Ongoing flag 1 is present together with an end date."
    )
    cm <- tables$CM_raw
    j <- which(cm$CMENRTPT == "1" & !nzchar(cm$CMENDTC))[[1L]]
    cm$CMENDTC[[j]] <- shift_date(cm$CMSTDTC[[j]], 14L)
    tables$CM_raw <- cm
    add_fault(
      "TIME-ONGO-END-001", "CM", cm$SUBJID[[j]], record_ref("CM", cm[j, , drop = FALSE]),
      "CMENDTC", cm$CMENDTC[[j]],
      "Ongoing flag 1 is present together with an end date."
    )
  }

  if (want("SUPP-ORPHAN-001")) {
    host <- subjects[1L, , drop = FALSE]
    orphan_df <- data.frame(
      STUDYID = STUDY_ID,
      RDOMAIN = "AE",
      USUBJID = host$USUBJID,
      IDVAR = "AESEQ",
      IDVARVAL = "9999",
      QNAM = "AEDIS",
      QLABEL = "AE Caused Discontinuation",
      QVAL = "Y",
      QORIG = "CRF",
      QEVAL = "INVESTIGATOR",
      stringsAsFactors = FALSE
    )
    write_utf8_csv(orphan_df, orphan)
    add_fault(
      "SUPP-ORPHAN-001", "SUPPAE", host$SUBJID, "SUPPAE_orphan_stress.csv",
      "IDVARVAL", "9999",
      "Supplemental qualifier points at a parent AESEQ that does not exist."
    )
  }

  if (want("XDOM-SV-AE-001")) {
    ae <- tables$AE_raw
    i <- take_ae(not_ongoing(ae) & grepl("^\\d{4}-\\d{2}-\\d{2}$", ae$AESTDTC))
    dm <- tables$DM_raw
    consent <- dm$RFICDTC[dm$SITEID == ae$SITEID[[i]] & dm$SUBJID == ae$SUBJID[[i]]][[1L]]
    consent_day <- as.Date(substr(consent, 1L, 10L))
    ae$AESTDTC[[i]] <- iso_date(add_days(consent_day, -14L))
    ae$AESTTM[[i]] <- "08:00"
    ae$AEENDTC[[i]] <- iso_date(add_days(consent_day, -7L))
    ae$AEENTM[[i]] <- "08:00"
    ae$AEENRTPT[[i]] <- ""
    ae$AEENTPT[[i]] <- ""
    tables$AE_raw <- ae
    add_fault(
      "XDOM-SV-AE-001", "AE", ae$SUBJID[[i]], record_ref("AE", ae[i, , drop = FALSE]),
      "AESTDTC", ae$AESTDTC[[i]],
      paste0("Onset is earlier than informed consent ", consent, ".")
    )
  }

  manifest <- if (length(rows)) bind_named(rows, MANIFEST_COLS) else empty_manifest()
  list(tables = tables, manifest = manifest)
}

numify <- function(df) {
  for (col in intersect(c("AGE", "VISITNUM", "RECREP", "TAETORD", "CMDOSE", "ECDOSE"), names(df))) {
    df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  }
  df
}

sort_domain <- function(df) {
  if (!nrow(df)) {
    return(df)
  }
  test_col <- intersect(c("LBTESTCD", "EGTESTCD", "VSTESTCD", "PETESTCD", "ETCD", "IETESTCD"), names(df))
  test <- if (length(test_col)) df[[test_col[[1L]]]] else rep("", nrow(df))
  spid_col <- intersect(c("AESPID", "CMSPID", "ECSPID", "SUSPID", "IESPID"), names(df))
  spid <- if (length(spid_col)) df[[spid_col[[1L]]]] else rep("", nrow(df))
  ord <- order(df$SITEID, df$SUBJID, df$VISITNUM, df$RECREP, test, spid, method = "radix")
  out <- df[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

write_utf8_csv <- function(df, path) {
  ensure_dir(dirname(path))
  # Quote every character column so source codes and zero-padded subject numbers
  # are stored as text. Numeric columns stay unquoted.
  quote_cols <- which(vapply(df, is.character, logical(1)))
  if (!length(quote_cols)) {
    quote_cols <- FALSE
  }
  write.table(
    df,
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

write_raw_pair <- function(df, name, output_dir) {
  df <- numify(df)
  df <- sort_domain(df)
  write_utf8_csv(df, file.path(output_dir, "csv", paste0(name, ".csv")))
  write_clean_xlsx(setNames(list(df), name), file.path(output_dir, "xlsx", paste0(name, ".xlsx")))
  invisible(df)
}

resolve_faults <- function(inject_faults) {
  catalog <- get_available_faults()$Fault_ID
  if (is.null(inject_faults)) {
    return(character(0))
  }
  inject_faults <- as.character(inject_faults)
  inject_faults <- inject_faults[!is.na(inject_faults) & nzchar(inject_faults)]
  if (!length(inject_faults)) {
    return(character(0))
  }
  if (any(inject_faults == "ALL")) {
    if (length(inject_faults) != 1L) {
      stop("inject_faults = \"ALL\" cannot be combined with other fault ids.")
    }
    return(catalog)
  }
  bad <- setdiff(inject_faults, catalog)
  if (length(bad)) {
    stop("Unknown fault id: ", paste(bad, collapse = ", "))
  }
  unique(inject_faults)
}

subject_master_frame <- function(subjects) {
  data.frame(
    STUDYID = STUDY_ID,
    USUBJID = subjects$USUBJID,
    SUBJID = subjects$SUBJID,
    SITEID = subjects$SITEID,
    SITENM = subjects$SITENM,
    SUBJSTA = subjects$SUBJSTA,
    ARMCD = subjects$ARMCD,
    ARM = subjects$ARM,
    ARMNRS = subjects$ARMNRS,
    SEX = subjects$SEX,
    RACE = subjects$RACE,
    ETHNIC = subjects$ETHNIC,
    AGE = as.integer(subjects$AGE),
    AGEU = "YEARS",
    BRTHDTC = iso_date(subjects$BRTHDTC),
    RFICDTC = subjects$RFICDTC,
    RFSTDTC = subjects$RFSTDTC,
    RFENDTC = subjects$RFENDTC,
    RFXSTDTC = subjects$RFXSTDTC,
    RFXENDTC = subjects$RFXENDTC,
    RFPENDTC = subjects$RFPENDTC,
    COUNTRY = "CHN",
    stringsAsFactors = FALSE
  )
}

assert_clean_baseline <- function(tables, subjects) {
  ec <- tables$EC_raw
  bad_route <- ec$ECDOSFRM %in% c("1", "TABLET") & ec$ECROUTE %in% c("2", "INTRAVENOUS")
  if (any(bad_route)) {
    stop("Clean EC_raw contains TABLET with INTRAVENOUS.")
  }
  sf <- paste(subjects$SITEID[subjects$SUBJSTA == "Screen Failure"], subjects$SUBJID[subjects$SUBJSTA == "Screen Failure"])
  if (any(paste(ec$SITEID, ec$SUBJID) %in% sf)) {
    stop("Clean EC_raw contains a screen-failure subject.")
  }
  sf_rows <- subjects$SUBJSTA == "Screen Failure"
  if (!any(sf_rows) || any(nzchar(subjects$RFSTDTC[sf_rows]))) {
    stop("A screen-failure subject must keep RFSTDTC blank.")
  }
  if (contains_non_ascii(tables$AE_raw$AETERM)) {
    stop("AE_raw AETERM contains a non-ASCII character.")
  }
  if (!any(ec$ECOCCUR == "2" & nzchar(ec$ECREASND))) {
    stop("Clean EC_raw is missing a not-administered row.")
  }
  pe <- tables$PE_raw
  if (any(pe$PEORRES == "NORMAL" & pe$PECLSIG == "1")) {
    stop("Clean PE_raw pairs NORMAL with PECLSIG 1.")
  }
  if (!any(pe$PEORRES == "ABNORMAL, CLINICALLY SIGNIFICANT" & pe$PECLSIG == "1")) {
    stop("Clean PE_raw is missing a clinically significant abnormal finding.")
  }
  if (!any(!nzchar(tables$EG_raw$EGTESTCD) & tables$EG_raw$EGSTAT == "1" & !nzchar(tables$EG_raw$EGORRES))) {
    stop("Clean EG_raw is missing a page-level not-done row.")
  }
  if (!any(!nzchar(pe$PETESTCD) & pe$PESTAT == "1" & !nzchar(pe$PEORRES))) {
    stop("Clean PE_raw is missing a page-level not-done row.")
  }
  sv <- tables$SV_raw
  if (!any(sv$SVOCCUR == "2" & nzchar(sv$SVREASOC) & !nzchar(sv$SVSTDTC))) {
    stop("Clean SV_raw is missing a missed planned visit.")
  }
  ae <- tables$AE_raw
  dm <- tables$DM_raw
  if (!any(grepl("^\\d{4}-\\d{2}$", ae$AESTDTC))) {
    stop("Clean AE_raw is missing a partial start date.")
  }
  if (!any(ae$AEENRTPT == "1" & nzchar(ae$AEENTPT) & !nzchar(ae$AEENDTC))) {
    stop("Clean AE_raw is missing an ongoing event with an anchor.")
  }
  if (!any(tables$CM_raw$CMENRTPT == "1" & nzchar(tables$CM_raw$CMENTPT) & !nzchar(tables$CM_raw$CMENDTC))) {
    stop("Clean CM_raw is missing an ongoing medication with an anchor.")
  }
  both <- nzchar(tables$CM_raw$CMDOSE) & nzchar(tables$CM_raw$CMDOSTXT)
  if (any(both) || !any(nzchar(tables$CM_raw$CMDOSE)) || !any(nzchar(tables$CM_raw$CMDOSTXT))) {
    stop("Clean CM_raw must use either numeric dose or dose text, and both forms must occur.")
  }
  for (i in seq_len(nrow(ae))) {
    consent <- dm$RFICDTC[dm$SITEID == ae$SITEID[[i]] & dm$SUBJID == ae$SUBJID[[i]]][[1L]]
    onset <- substr(ae$AESTDTC[[i]], 1L, 10L)
    if (grepl("^\\d{4}-\\d{2}-\\d{2}$", onset) && onset < substr(consent, 1L, 10L)) {
      stop("Clean AE_raw has an onset before informed consent.")
    }
  }
  if (!any(tables$MH_raw$MHSTDTC == "2015") || !any(tables$MH_raw$MHSTDTC == "2019-06")) {
    stop("Clean MH_raw is missing the required partial dates.")
  }
  if (!any(grepl("^P\\d+Y$", tables$SU_raw$SUDUR))) {
    stop("Clean SU_raw is missing an ISO duration in years.")
  }
  invisible(TRUE)
}

generate_synthetic_edc <- function(output_dir, n_subjects = 24L, seed = 20260101L,
                                   inject_faults = character(0), root = get_project_root()) {
  n_subjects <- as.integer(n_subjects)
  seed <- as.integer(seed)
  if (length(n_subjects) != 1L || is.na(n_subjects) || n_subjects < 6L) {
    stop("n_subjects must be a single integer >= 6.")
  }
  if (length(seed) != 1L || is.na(seed)) {
    stop("seed must be a single integer.")
  }
  if (length(output_dir) != 1L || is.na(output_dir) || !nzchar(output_dir)) {
    stop("output_dir must be a single path.")
  }
  fault_ids <- resolve_faults(inject_faults)
  write_ae_term_dictionary(root)
  meta <- load_study_metadata(root)
  set.seed(seed)
  subjects <- allocate_subjects(n_subjects, meta$visits)
  subjects <- stamp_subject_dates(subjects, meta$visits)

  tables <- list(
    DM_raw = build_dm(subjects),
    SV_raw = build_sv(subjects, meta$visits),
    SE_raw = build_se(subjects, meta$visits),
    DS_raw = build_ds(subjects),
    IE_raw = build_ie(subjects),
    EC_raw = build_ec(subjects, meta$visits),
    AE_raw = build_ae(subjects),
    CM_raw = build_cm(subjects),
    MH_raw = build_mh(subjects),
    SU_raw = build_su(subjects),
    VS_raw = build_vs(subjects, meta$visits),
    EG_raw = build_eg(subjects, meta$visits, meta$tests),
    LB_raw = build_lb(subjects, meta$visits, meta$tests),
    PE_raw = build_pe(subjects, meta$visits, meta$tests)
  )
  if (!length(fault_ids)) {
    assert_clean_baseline(tables, subjects)
  }
  injected <- inject_selected_faults(tables, subjects, fault_ids, output_dir)
  tables <- injected$tables
  manifest <- injected$manifest
  if (length(fault_ids) && any(!fault_ids %in% manifest$Fault_ID)) {
    stop("Fault manifest is missing: ", paste(setdiff(fault_ids, manifest$Fault_ID), collapse = ", "))
  }

  ensure_dir(output_dir)
  counts <- integer(length(RAW_TABLES))
  names(counts) <- RAW_TABLES
  for (name in RAW_TABLES) {
    written <- write_raw_pair(tables[[name]], name, output_dir)
    counts[[name]] <- nrow(written)
    log_msg("INFO", "M2", paste(name, "rows:", counts[[name]]))
  }
  master <- subject_master_frame(subjects)
  master <- master[order(master$SITEID, master$SUBJID), , drop = FALSE]
  rownames(master) <- NULL
  write_clean_xlsx(list(Subject_Master = master), file.path(output_dir, "subject_master.xlsx"))
  write_utf8_csv(manifest, file.path(output_dir, "fault_manifest.csv"))

  status_breakdown <- as.list(table(factor(
    subjects$SUBJSTA,
    levels = c("Completed", "Early Termination", "Screen Failure")
  )))
  log_msg(
    "INFO", "M2",
    paste0(
      "Wrote ", output_dir,
      " subjects=", n_subjects,
      " faults=", nrow(manifest),
      " status=", paste(sprintf("%s:%s", names(status_breakdown), unlist(status_breakdown)), collapse = ",")
    )
  )
  invisible(list(
    output_dir = normalizePath(output_dir, winslash = "/", mustWork = TRUE),
    n_subjects = n_subjects,
    seed = seed,
    domain_counts = counts,
    status_breakdown = status_breakdown,
    fault_count = nrow(manifest),
    fault_ids = unique(manifest$Fault_ID)
  ))
}

.is_direct_rscript <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (!length(file_args)) {
    return(FALSE)
  }
  script <- sub("^--file=", "", file_args[[1L]])
  grepl("02_generate_synthetic_edc\\.R$", script)
}

if (.is_direct_rscript()) {
  root <- get_project_root()
  generate_synthetic_edc(
    file.path(root, "data", "demo_clean"),
    n_subjects = 24L,
    seed = 20260101L,
    inject_faults = character(0),
    root = root
  )
  generate_synthetic_edc(
    file.path(root, "data", "demo_qc_stress"),
    n_subjects = 24L,
    seed = 20260101L,
    inject_faults = "ALL",
    root = root
  )
}
