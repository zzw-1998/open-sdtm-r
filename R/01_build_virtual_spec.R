# OpenSDTM-R virtual metadata builder.
# Writes the five synthetic SDTMIG 3.4 / SDTM 2.0 workbooks under metadata/.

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

STD_VERSION <- "SDTMIG 3.4 / SDTM 2.0"
CT_VERSION <- "CDISC CT 2024-09-27 (Virtual Demo)"

DATASET_PLAN <- data.frame(
  Dataset = c(
    "TA", "TE", "TV", "TI", "TS",
    "DM", "SV", "SE", "DS", "IE", "EC", "EX", "AE", "CM", "MH", "SU", "VS", "EG", "LB", "PE",
    "SUPPDM", "SUPPEC", "SUPPEX", "SUPPAE", "SUPPCM", "SUPPMH", "SUPPEG", "SUPPLB", "SUPPPE"
  ),
  Class = c(
    rep("Trial Design", 5),
    "Special Purpose", "Special Purpose", "Special Purpose",
    "Events", "Findings", "Interventions", "Interventions", "Events",
    "Interventions", "Events", "Interventions",
    "Findings", "Findings", "Findings", "Findings",
    rep("Supplemental Qualifiers", 9)
  ),
  Dataset_Label = c(
    "Trial Arms",
    "Trial Elements",
    "Trial Visits",
    "Trial Inclusion/Exclusion Criteria",
    "Trial Summary",
    "Demographics",
    "Subject Visits",
    "Subject Elements",
    "Disposition",
    "Inclusion/Exclusion Criteria Not Met",
    "Exposure as Collected",
    "Exposure",
    "Adverse Events",
    "Concomitant/Prior Medications",
    "Medical History",
    "Substance Use",
    "Vital Signs",
    "ECG Test Results",
    "Laboratory Test Results",
    "Physical Examination",
    "Supplemental Qualifiers for DM",
    "Supplemental Qualifiers for EC",
    "Supplemental Qualifiers for EX",
    "Supplemental Qualifiers for AE",
    "Supplemental Qualifiers for CM",
    "Supplemental Qualifiers for MH",
    "Supplemental Qualifiers for EG",
    "Supplemental Qualifiers for LB",
    "Supplemental Qualifiers for PE"
  ),
  stringsAsFactors = FALSE
)

ALLOWED_ROLES <- c(
  "Identifier", "Topic", "Record Qualifier", "Synonym Qualifier",
  "Grouping Qualifier", "Variable Qualifier", "Result Qualifier",
  "Timing", "Rule"
)
ALLOWED_CORE <- c("Req", "Exp", "Perm")
ALLOWED_ORIGIN <- c("Protocol", "Assigned", "CRF", "Derived", "eDT")

V <- function(variable, label, cn, type, var_length, role, core, origin,
              src_ds, src_var, map, codelist = "", deriv = "",
              key = "N", comment = "") {
  label <- trimws(label)
  cn <- trimws(cn)
  if (!nzchar(deriv)) {
    deriv <- "Apply the mapping rule."
  }
  if (!nzchar(comment)) {
    comment <- "SDTMIG 3.4 / SDTM 2.0."
  }
  list(
    variable = variable,
    label = label,
    cn = cn,
    type = type,
    var_length = as.integer(var_length),
    role = role,
    core = core,
    origin = origin,
    src_ds = src_ds,
    src_var = src_var,
    map = map,
    codelist = codelist,
    deriv = deriv,
    key = key,
    comment = comment
  )
}

is_var <- function(x) {
  is.list(x) && !is.null(x$variable) && is.character(x$variable) && length(x$variable) == 1L
}

collect_vars <- function(...) {
  bucket <- list()
  append_var <- function(bucket, item) {
    if (is_var(item)) {
      bucket[[length(bucket) + 1L]] <- item
      return(bucket)
    }
    if (is.list(item)) {
      for (sub in item) {
        bucket <- append_var(bucket, sub)
      }
      return(bucket)
    }
    stop("Expected a variable definition.")
  }
  for (item in list(...)) {
    bucket <- append_var(bucket, item)
  }
  bucket
}

STUDYID_VAR <- function(src, key = "Y") {
  V(
    "STUDYID", "Study Identifier", "研究标识符",
    "Char", 20L, "Identifier", "Req", "Assigned",
    src, "STUDYID",
    "Assign the constant OPEN-SDTM-001.",
    deriv = "Constant study identifier for the virtual protocol.",
    key = key,
    comment = "Synthetic study OPEN-SDTM-001."
  )
}

DOMAIN_VAR <- function(domain) {
  V(
    "DOMAIN", "Domain Abbreviation", "域名缩写",
    "Char", 2L, "Identifier", "Req", "Assigned",
    "ASSIGNED", "DOMAIN",
    paste0("Assign the constant ", domain, "."),
    deriv = paste0("Constant domain code ", domain, "."),
    comment = "Equals the dataset name."
  )
}

USUBJID_VAR <- function(src, key = "Y") {
  V(
    "USUBJID", "Unique Subject Identifier", "唯一受试者标识符",
    "Char", 40L, "Identifier", "Req", "Derived",
    src, "USUBJID",
    "Concatenate STUDYID, SITEID, and SUBJID as OPEN-SDTM-001-{SITEID}-{SUBJID}.",
    deriv = "Derived from the study, site, and subject identifiers.",
    key = key,
    comment = "Stable subject key across all domains."
  )
}

SEQ_VAR <- function(variable, sort_rule) {
  V(
    variable, "Sequence Number", "序号",
    "Num", 8L, "Identifier", "Req", "Derived",
    "DERIVED", variable,
    paste0("After sorting by ", sort_rule, ", assign a positive integer that is contiguous within USUBJID."),
    deriv = paste0("Deterministic sequence after sorting by ", sort_rule, "."),
    key = "Y",
    comment = "Assigned only after the parent sort is final."
  )
}

SPID_VAR <- function(variable, src) {
  V(
    variable, "Sponsor-Defined Identifier", "申办者定义标识符",
    "Char", 40L, "Identifier", "Perm", "CRF",
    src, variable,
    "Copy the sponsor record identifier when the EDC provides one.",
    deriv = "Direct copy of the source record identifier.",
    comment = "Permissible link back to the synthetic EDC."
  )
}

GRPID_VAR <- function(variable, src) {
  V(
    variable, "Group ID", "分组标识",
    "Char", 40L, "Identifier", "Perm", "CRF",
    src, variable,
    "Copy the group identifier when related records were collected together.",
    deriv = "Direct copy of the source group identifier.",
    comment = "Blank when the record is not part of a group."
  )
}

LNKID_VAR <- function(variable, src, src_var = variable, origin = "CRF") {
  V(
    variable, "Link ID", "关联标识",
    "Char", 40L, "Identifier", "Perm", origin,
    src, src_var,
    "Copy the exposure link identifier used to reconcile EC and EX.",
    deriv = "Stable link between collected and actual exposure.",
    comment = "Used by the EC to EX reconciliation."
  )
}

EPOCH_VAR <- function(src = "Visit_Epoch_Map") {
  V(
    "EPOCH", "Epoch", "时期",
    "Char", 20L, "Timing", "Perm", "Derived",
    src, "EPOCH",
    "Assign SCREENING, BASELINE, TREATMENT, or FOLLOW-UP from Visit_Epoch_Map for planned visits, or from the subject element when the record is not visit-based.",
    codelist = "EPOCH",
    deriv = "Derived from the visit map or the subject-element path.",
    comment = "BASELINE is the Day 1 epoch in this virtual study."
  )
}

VISITNUM_VAR <- function(src, core = "Exp") {
  V(
    "VISITNUM", "Visit Number", "访视编号",
    "Num", 8L, "Timing", core, "CRF",
    src, "VISITNUM",
    "Copy the planned visit number 10, 20, 30, 40, 50, or 60. Unplanned visits use a number outside that set.",
    deriv = "Planned visit number from Visit_Epoch_Map.",
    comment = "Planned visits are defined once for every arm."
  )
}

VISIT_VAR <- function(src) {
  V(
    "VISIT", "Visit Name", "访视名称",
    "Char", 40L, "Timing", "Perm", "CRF",
    src, "VISIT",
    "Copy the English visit name that matches VISITNUM. Unplanned visits use UNSCHEDULED.",
    deriv = "Visit name from Visit_Epoch_Map when the visit is planned.",
    comment = "Names are 40 characters or fewer."
  )
}

DTC_VAR <- function(variable, label, cn, src, src_var = variable, core = "Exp", time_var = "") {
  time_note <- if (nzchar(time_var)) {
    paste0(" Combine the date with ", time_var, " when both are present, zero-padding the hour.")
  } else {
    " A clock time in the same source field is retained only when the date is a complete YYYY-MM-DD."
  }
  V(
    variable, label, cn,
    "Char", 20L, "Timing", core, "CRF",
    src, src_var,
    paste0(
      "Build an ISO 8601 value with normalize_iso_dtc(). Preserve YYYY and YYYY-MM.",
      time_note,
      " A time with no date is blank and is logged as DTC-TIMEONLY-001."
    ),
    deriv = "ISO 8601 date or date-time. Partial dates stay partial.",
    comment = "Never store a time-only value such as T09:00."
  )
}

DY_VAR <- function(variable, label, cn, from_var) {
  V(
    variable, label, cn,
    "Num", 8L, "Timing", "Perm", "Derived",
    "DM", "RFSTDTC",
    paste0("calc_study_day(", from_var, ", DM.RFSTDTC). Leave blank when either value is partial or missing."),
    deriv = "If the event date is on or after RFSTDTC, subtract and add 1; otherwise subtract. Day 0 does not exist.",
    comment = "SDTM study day. Partial dates do not produce a study day."
  )
}

LOBX_VAR <- function(variable) {
  V(
    variable, "Last Observation Before Exposure Flag", "暴露前末次观察标志",
    "Char", 1L, "Record Qualifier", "Exp", "Derived",
    "DM", "RFXSTDTC",
    paste0("Set ", variable, " to Y on the last non-missing result on or before DM.RFXSTDTC for that subject and test. Otherwise leave it blank."),
    codelist = "NY",
    deriv = "Last non-missing observation on or before first study treatment.",
    comment = "SDTMIG 3.4 uses --LOBXFL. Legacy --BLFL is not created."
  )
}

DOSFRQ_VAR <- function(variable, src, src_var = variable, origin = "CRF") {
  V(
    variable, "Dosing Frequency per Interval", "给药频率",
    "Char", 20L, "Record Qualifier", "Exp", origin,
    src, src_var,
    "Map the collected frequency to DOSFRQ. Study treatment uses QD.",
    codelist = "DOSFRQ",
    deriv = "Controlled dosing frequency.",
    comment = "SDTM 2.0 role is Record Qualifier."
  )
}

result_vars <- function(prefix, src, stresc_note) {
  list(
    V(
      paste0(prefix, "ORRES"), "Result or Finding in Original Units", "原始结果",
      "Char", 200L, "Result Qualifier", "Exp", "CRF",
      src, paste0(prefix, "ORRES"),
      "Copy the collected result. Do not recode the original text.",
      deriv = "Direct copy of the collected original result.",
      comment = "Blank when the test was not done."
    ),
    V(
      paste0(prefix, "ORRESU"), "Original Units", "原始单位",
      "Char", 20L, "Variable Qualifier", "Perm", "CRF",
      src, paste0(prefix, "ORRESU"),
      "Map the collected unit to UNIT. Leave blank when the result has no unit.",
      codelist = "UNIT",
      deriv = "Controlled original unit.",
      comment = "Blank for qualitative results."
    ),
    V(
      paste0(prefix, "STRESC"), "Character Result/Finding in Std Format", "标准结果（字符）",
      "Char", 200L, "Result Qualifier", "Exp", "Derived",
      src, paste0(prefix, "ORRES"),
      stresc_note,
      deriv = "Standardized character result.",
      comment = "Blank when STAT is NOT DONE."
    ),
    V(
      paste0(prefix, "STRESN"), "Numeric Result/Finding in Standard Units", "标准结果（数值）",
      "Num", 8L, "Result Qualifier", "Perm", "Derived",
      src, paste0(prefix, "ORRES"),
      "Copy the standardized result as a number when the test is quantitative. Leave blank for qualitative results and for NOT DONE.",
      deriv = "Numeric standardized result.",
      comment = "Blank when the result is not numeric."
    ),
    V(
      paste0(prefix, "STRESU"), "Standard Units", "标准单位",
      "Char", 20L, "Variable Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "Standard_Unit",
      "Copy Standard_Unit from Finding_Test_Map when a standardized numeric result is present.",
      codelist = "UNIT",
      deriv = "Standard unit paired with the test code.",
      comment = "Blank for qualitative tests."
    ),
    V(
      paste0(prefix, "STAT"), "Completion Status", "完成状态",
      "Char", 8L, "Record Qualifier", "Perm", "CRF",
      src, paste0(prefix, "STAT"),
      "Set NOT DONE when the measurement was not performed. Otherwise leave blank. NOT DONE cannot coexist with a result.",
      codelist = "STAT",
      deriv = "Controlled completion status.",
      comment = "The only submission value is NOT DONE."
    ),
    V(
      paste0(prefix, "REASND"), "Reason Not Done", "未完成原因",
      "Char", 200L, "Record Qualifier", "Perm", "CRF",
      src, paste0(prefix, "REASND"),
      "Copy the reason when STAT is NOT DONE. Otherwise leave blank.",
      deriv = "Reason collected for a not-done assessment.",
      comment = "Required on a NOT DONE row."
    ),
    LOBX_VAR(paste0(prefix, "LOBXFL"))
  )
}

# ---- Trial Design ----

spec_ta <- function() {
  collect_vars(
    STUDYID_VAR("PROTOCOL"),
    DOMAIN_VAR("TA"),
    V("ARMCD", "Planned Arm Code", "计划组别代码", "Char", 20L, "Topic", "Req", "Protocol",
      "PROTOCOL", "ARMCD",
      "Assign OS101-LD, OS101-HD, and PBO.",
      deriv = "Protocol arm code.", key = "Y",
      comment = "Screen-failure subjects are not rows in TA."),
    V("ARM", "Description of Planned Arm", "计划组别描述", "Char", 200L, "Synonym Qualifier", "Req", "Protocol",
      "PROTOCOL", "ARM",
      "OS101-LD is OS-101 50 mg Oral Tablet QD. OS101-HD is OS-101 100 mg Oral Tablet QD. PBO is Matching Placebo Oral Tablet QD.",
      deriv = "Protocol arm description.",
      comment = "English description of the planned arm."),
    V("TAETORD", "Planned Order of Element within Arm", "组内元素计划顺序", "Num", 8L, "Timing", "Req", "Protocol",
      "PROTOCOL", "TAETORD",
      "Number elements 1 to 4 inside every arm: SCREEN, BASE, TREAT, FU.",
      deriv = "Planned element order.", key = "Y",
      comment = "The same order is used for all three arms."),
    V("ETCD", "Element Code", "元素代码", "Char", 8L, "Record Qualifier", "Req", "Protocol",
      "PROTOCOL", "ETCD",
      "Assign SCREEN, BASE, TREAT, or FU.",
      deriv = "Protocol element code.",
      comment = "Codes are 8 characters or fewer."),
    V("ELEMENT", "Description of Element", "元素描述", "Char", 200L, "Synonym Qualifier", "Perm", "Protocol",
      "PROTOCOL", "ELEMENT",
      "Screening, Baseline, Treatment, or Follow-up.",
      deriv = "Protocol element description.",
      comment = "Paired with ETCD."),
    V("TABRANCH", "Branch", "分支", "Char", 200L, "Rule", "Perm", "Protocol",
      "PROTOCOL", "TABRANCH",
      "Describe the randomization branch at the end of screening when the rule is a branch rather than a transition.",
      deriv = "Protocol branch rule.",
      comment = "Blank when TATRANS carries the randomization rule."),
    V("TATRANS", "Transition Rule", "转移规则", "Char", 200L, "Rule", "Perm", "Protocol",
      "PROTOCOL", "TATRANS",
      "At the end of SCREEN, randomized subjects transition to OS101-LD, OS101-HD, or PBO. Subjects who fail screening do not enter BASE.",
      deriv = "Protocol transition rule.",
      comment = "Screen failures leave the trial-arm path."),
    EPOCH_VAR("PROTOCOL")
  )
}

spec_te <- function() {
  collect_vars(
    STUDYID_VAR("PROTOCOL"),
    DOMAIN_VAR("TE"),
    V("ETCD", "Element Code", "元素代码", "Char", 8L, "Topic", "Req", "Protocol",
      "PROTOCOL", "ETCD",
      "One row for SCREEN, BASE, TREAT, and FU.",
      deriv = "Protocol element code.", key = "Y",
      comment = "Element codes match TA.ETCD."),
    V("ELEMENT", "Description of Element", "元素描述", "Char", 200L, "Synonym Qualifier", "Req", "Protocol",
      "PROTOCOL", "ELEMENT",
      "Screening, Baseline, Treatment, or Follow-up.",
      deriv = "Protocol element description.",
      comment = "Paired with ETCD."),
    V("TESTRL", "Rule for Start of Element", "元素开始规则", "Char", 200L, "Rule", "Req", "Protocol",
      "PROTOCOL", "TESTRL",
      "SCREEN starts at informed consent. BASE starts at Day 1 randomization. TREAT starts at the first dose. FU starts the day after the last dose.",
      deriv = "Protocol start rule.",
      comment = "Rule text, not a subject date."),
    V("TEENRL", "Rule for End of Element", "元素结束规则", "Char", 200L, "Rule", "Perm", "Protocol",
      "PROTOCOL", "TEENRL",
      "SCREEN ends at randomization or screen failure. BASE ends at the first dose. TREAT ends at the last dose. FU ends at the safety follow-up or early discontinuation.",
      deriv = "Protocol end rule.",
      comment = "Rule text, not a subject date."),
    V("TEDUR", "Planned Duration of Element", "元素计划持续时间", "Char", 20L, "Timing", "Perm", "Protocol",
      "PROTOCOL", "TEDUR",
      "Use an ISO 8601 duration: SCREEN P14D, BASE P1D, TREAT P56D, FU P14D.",
      deriv = "Planned ISO 8601 duration.",
      comment = "Duration is not accompanied by a separate unit variable.")
  )
}

spec_tv <- function() {
  collect_vars(
    STUDYID_VAR("PROTOCOL"),
    DOMAIN_VAR("TV"),
    V("VISITNUM", "Visit Number", "访视编号", "Num", 8L, "Timing", "Req", "Protocol",
      "Visit_Epoch_Map", "VISITNUM",
      "One planned visit number for each row of Visit_Epoch_Map, repeated for each arm.",
      deriv = "Planned visit number.", key = "Y",
      comment = "Values are 10, 20, 30, 40, 50, and 60."),
    V("VISIT", "Visit Name", "访视名称", "Char", 40L, "Timing", "Perm", "Protocol",
      "Visit_Epoch_Map", "VISIT",
      "Copy the English visit name from Visit_Epoch_Map.",
      deriv = "Planned visit name.",
      comment = "The same names are used in SV."),
    V("VISITDY", "Planned Study Day of Visit", "计划访视研究日", "Num", 8L, "Timing", "Perm", "Protocol",
      "Visit_Epoch_Map", "VISITDY",
      "Copy VISITDY. Screening is day -14 and Baseline is day 1.",
      deriv = "Planned study day.",
      comment = "Negative days are allowed before Day 1."),
    V("ARMCD", "Planned Arm Code", "计划组别代码", "Char", 20L, "Record Qualifier", "Exp", "Protocol",
      "PROTOCOL", "ARMCD",
      "Repeat every planned visit for OS101-LD, OS101-HD, and PBO.",
      deriv = "Protocol arm code.", key = "Y",
      comment = "Visits are common across arms and are still stored by arm."),
    V("ARM", "Description of Planned Arm", "计划组别描述", "Char", 200L, "Synonym Qualifier", "Perm", "Protocol",
      "PROTOCOL", "ARM",
      "Copy the arm description that matches ARMCD.",
      deriv = "Protocol arm description.",
      comment = "Same descriptions as TA.ARM."),
    V("TVSTRL", "Visit Start Rule", "访视开始规则", "Char", 200L, "Rule", "Req", "Protocol",
      "PROTOCOL", "TVSTRL",
      "The visit starts when the subject arrives inside the visit window defined in Visit_Epoch_Map.",
      deriv = "Protocol visit start rule.",
      comment = "Window bounds are metadata, not TV columns."),
    V("TVENRL", "Visit End Rule", "访视结束规则", "Char", 200L, "Rule", "Perm", "Protocol",
      "PROTOCOL", "TVENRL",
      "The visit ends when that visit's assessments are completed or the window closes.",
      deriv = "Protocol visit end rule.",
      comment = "A missed visit has no SV start date.")
  )
}

spec_ti <- function() {
  collect_vars(
    STUDYID_VAR("PROTOCOL"),
    DOMAIN_VAR("TI"),
    V("IETESTCD", "Inclusion/Exclusion Criterion Short Name", "入排标准短名", "Char", 8L, "Topic", "Req", "Protocol",
      "PROTOCOL", "IETESTCD",
      "Assign a short name of at most 8 characters to every protocol criterion, such as INCL01 or EXCL01.",
      deriv = "Protocol criterion short name.", key = "Y",
      comment = "Short name, not the full criterion text."),
    V("IETEST", "Inclusion/Exclusion Criterion", "入排标准", "Char", 200L, "Synonym Qualifier", "Req", "Protocol",
      "PROTOCOL", "IETEST",
      "Copy the protocol criterion text.",
      deriv = "Protocol criterion text.",
      comment = "Full criterion wording."),
    V("IECAT", "Inclusion/Exclusion Category", "入排类别", "Char", 20L, "Grouping Qualifier", "Req", "Protocol",
      "PROTOCOL", "IECAT",
      "INCLUSION or EXCLUSION.",
      codelist = "IECAT",
      deriv = "Protocol criterion category.",
      comment = "Controlled category."),
    V("IESCAT", "Inclusion/Exclusion Subcategory", "入排子类", "Char", 40L, "Grouping Qualifier", "Perm", "Protocol",
      "PROTOCOL", "IESCAT",
      "Copy a subcategory such as AGE, DISEASE, or LABORATORY when the protocol defines one.",
      deriv = "Protocol subcategory.",
      comment = "Blank when the protocol has no subcategory."),
    V("TIRL", "Inclusion/Exclusion Criterion Rule", "入排标准规则", "Char", 200L, "Rule", "Perm", "Protocol",
      "PROTOCOL", "TIRL",
      "Copy the evaluable rule for the criterion when it is more specific than the criterion text.",
      deriv = "Protocol criterion rule.",
      comment = "Blank when IETEST is sufficient."),
    V("TIVERS", "Protocol Criteria Versions", "方案标准版本", "Char", 20L, "Record Qualifier", "Perm", "Protocol",
      "PROTOCOL", "TIVERS",
      "Assign the virtual protocol version 1.0.",
      deriv = "Constant protocol version for this virtual study.",
      comment = "One version is used for the demonstration.")
  )
}

spec_ts <- function() {
  collect_vars(
    STUDYID_VAR("PROTOCOL"),
    DOMAIN_VAR("TS"),
    V("TSSEQ", "Sequence Number", "序号", "Num", 8L, "Identifier", "Req", "Derived",
      "DERIVED", "TSSEQ",
      "Assign a contiguous sequence within TSPARMCD when a parameter has more than one value.",
      deriv = "Sequence within trial-summary parameter.", key = "Y",
      comment = "TSSEQ is part of the trial-summary key."),
    V("TSGRPID", "Group ID", "分组标识", "Char", 40L, "Identifier", "Perm", "Protocol",
      "PROTOCOL", "TSGRPID",
      "Group related trial-summary parameters when they describe one topic.",
      deriv = "Protocol parameter group.",
      comment = "Blank when a parameter stands alone."),
    V("TSPARMCD", "Trial Summary Parameter Short Name", "试验摘要参数短名", "Char", 8L, "Topic", "Req", "Protocol",
      "PROTOCOL", "TSPARMCD",
      "Include SDTMVER and SDTIGVER. Also include TITLE, INDIC, TPHASE, STYPE, RAND, BLIND, LENGTH, AGEMIN, AGEMAX, SEXPOP, ROUTE, and DOSFRQ.",
      deriv = "Protocol parameter short name.", key = "Y",
      comment = "SDTMVER and SDTIGVER are required for this standard."),
    V("TSPARM", "Trial Summary Parameter", "试验摘要参数", "Char", 40L, "Synonym Qualifier", "Req", "Protocol",
      "PROTOCOL", "TSPARM",
      "Copy the parameter name paired with TSPARMCD. SDTMVER is SDTM Version. SDTIGVER is SDTM IG Version.",
      deriv = "Parameter name of at most 40 characters.",
      comment = "English parameter name."),
    V("TSVAL", "Parameter Value", "参数值", "Char", 200L, "Result Qualifier", "Exp", "Protocol",
      "PROTOCOL", "TSVAL",
      "SDTMVER is 2.0 and SDTIGVER is 3.4. Other values describe OPEN-SDTM-001, compound OS-101, Phase 2, and the three arms.",
      deriv = "Protocol parameter value.",
      comment = "Controlled values are stored here, not in a separate codelist column."),
    V("TSVALNF", "Parameter Null Flavor", "参数空值类型", "Char", 20L, "Result Qualifier", "Perm", "Protocol",
      "PROTOCOL", "TSVALNF",
      "Populate a null flavor only when TSVAL is blank.",
      deriv = "ISO null flavor for a missing parameter value.",
      comment = "Blank when TSVAL is populated."),
    V("TSVALCD", "Parameter Value Code", "参数值代码", "Char", 40L, "Result Qualifier", "Perm", "Protocol",
      "PROTOCOL", "TSVALCD",
      "Copy a terminology code when the parameter value comes from CDISC CT.",
      deriv = "Code paired with TSVAL.",
      comment = "Blank when the value has no code."),
    V("TSVCDREF", "Name of the Reference Terminology", "参考术语名称", "Char", 40L, "Record Qualifier", "Perm", "Protocol",
      "PROTOCOL", "TSVCDREF",
      "Assign CDISC when TSVALCD is a CDISC CT code.",
      deriv = "Terminology source name.",
      comment = "Blank when TSVALCD is blank."),
    V("TSVCDVER", "Version of the Reference Terminology", "参考术语版本", "Char", 40L, "Record Qualifier", "Perm", "Protocol",
      "PROTOCOL", "TSVCDVER",
      "Assign 2024-09-27 when the value uses the virtual CDISC CT version.",
      deriv = "Terminology version.",
      comment = "Aligned with CDISC CT 2024-09-27 (Virtual Demo).")
  )
}

# ---- Special Purpose and clinical mains ----

spec_dm <- function() {
  collect_vars(
    STUDYID_VAR("RAW_DM"),
    DOMAIN_VAR("DM"),
    USUBJID_VAR("RAW_DM"),
    V("SUBJID", "Subject Identifier for the Study", "受试者标识符", "Char", 20L, "Identifier", "Req", "CRF",
      "RAW_DM", "SUBJID",
      "Copy the subject number within the study.",
      deriv = "Direct copy of the synthetic subject number.",
      comment = "Combined with SITEID to form USUBJID."),
    V("RFSTDTC", "Subject Reference Start Date/Time", "受试者参考开始日期/时间", "Char", 20L, "Timing", "Exp", "Derived",
      "DM", "RFXSTDTC",
      "For a treated subject, set RFSTDTC from the first actual exposure. Leave RFSTDTC blank for a screen failure. A subject who is not a screen failure and has no administered dose keeps the informed-consent datetime.",
      deriv = "RFXSTDTC when a dose exists. Blank when ARMNRS is SCREEN FAILURE. Otherwise RFICDTC.",
      comment = "Screen failures are not assigned a subject reference start. Study day stays blank when RFSTDTC is blank."),
    DTC_VAR("RFENDTC", "Subject Reference End Date/Time", "受试者参考结束日期/时间", "RAW_DM"),
    DTC_VAR("RFXSTDTC", "Date/Time of First Study Treatment", "首次研究治疗日期/时间", "RAW_DM", core = "Exp"),
    DTC_VAR("RFXENDTC", "Date/Time of Last Study Treatment", "末次研究治疗日期/时间", "RAW_DM", core = "Exp"),
    DTC_VAR("RFICDTC", "Date/Time of Informed Consent", "知情同意日期/时间", "RAW_DM"),
    DTC_VAR("RFPENDTC", "Date/Time of End of Participation", "参与结束日期/时间", "RAW_DM"),
    DTC_VAR("DTHDTC", "Date/Time of Death", "死亡日期/时间", "RAW_DM", core = "Perm"),
    V("DTHFL", "Subject Death Flag", "死亡标志", "Char", 1L, "Record Qualifier", "Perm", "Derived",
      "RAW_DM", "DTHDTC",
      "Set Y when DTHDTC is populated. Otherwise leave blank.",
      codelist = "NY",
      deriv = "Y if and only if the death date is populated.",
      comment = "Not set to N when death is absent."),
    V("SITEID", "Study Site Identifier", "研究中心标识符", "Char", 10L, "Record Qualifier", "Req", "CRF",
      "RAW_DM", "SITEID",
      "Copy 101, 102, or 103.",
      deriv = "Synthetic site identifier.",
      comment = "101 Synthetic General Hospital A; 102 Synthetic Clinical Center B; 103 Synthetic Medical Institute C."),
    DTC_VAR("BRTHDTC", "Date/Time of Birth", "出生日期/时间", "RAW_DM", core = "Perm"),
    V("AGE", "Age", "年龄", "Num", 8L, "Record Qualifier", "Exp", "Derived",
      "RAW_DM", "BRTHDTC",
      "Derive integer age at RFSTDTC when both dates are complete. Otherwise copy a collected age.",
      deriv = "Integer age with AGEU.",
      comment = "AGE and AGEU are both populated or both blank."),
    V("AGEU", "Age Units", "年龄单位", "Char", 10L, "Variable Qualifier", "Exp", "CRF",
      "RAW_DM", "AGEU",
      "Map the age unit to AGEU. Adult subjects use YEARS.",
      codelist = "AGEU",
      deriv = "Controlled age unit.",
      comment = "Required when AGE is populated."),
    V("SEX", "Sex", "性别", "Char", 10L, "Record Qualifier", "Req", "CRF",
      "RAW_DM", "SEX",
      "Map the collected sex to M, F, or U.",
      codelist = "SEX",
      deriv = "Controlled sex code.",
      comment = "Submission values are M, F, and U."),
    V("RACE", "Race", "种族", "Char", 60L, "Record Qualifier", "Exp", "CRF",
      "RAW_DM", "RACE",
      "Map the collected race to the RACE codelist.",
      codelist = "RACE",
      deriv = "Controlled race term.",
      comment = "Length 60 holds the longest CDISC race term."),
    V("ETHNIC", "Ethnicity", "民族", "Char", 40L, "Record Qualifier", "Perm", "CRF",
      "RAW_DM", "ETHNIC",
      "Map the collected ethnicity to the ETHNIC codelist.",
      codelist = "ETHNIC",
      deriv = "Controlled ethnicity term.",
      comment = "A finer ethnic group, when collected, goes to SUPPDM.ETHNGRP."),
    V("ARMCD", "Planned Arm Code", "计划组别代码", "Char", 20L, "Record Qualifier", "Exp", "Assigned",
      "RAW_DM", "ARMCD",
      "Copy OS101-LD, OS101-HD, or PBO. Leave blank for a screen failure or a subject who was not assigned.",
      deriv = "Planned arm code, blank when ARMNRS is populated.",
      comment = "Do not use a placeholder arm for screen failures."),
    V("ARM", "Description of Planned Arm", "计划组别描述", "Char", 200L, "Synonym Qualifier", "Exp", "Assigned",
      "RAW_DM", "ARM",
      "Copy the planned arm description. Leave blank when ARMCD is blank.",
      deriv = "Description paired with ARMCD.",
      comment = "Blank together with ARMCD."),
    V("ACTARMCD", "Actual Arm Code", "实际组别代码", "Char", 20L, "Record Qualifier", "Exp", "Derived",
      "RAW_EX", "EXTRT",
      "Derive the actual arm from exposure. Leave blank when the subject has no exposure or the arm was not assigned.",
      deriv = "Actual arm from EX, otherwise blank.",
      comment = "Screen failures have no actual arm."),
    V("ACTARM", "Description of Actual Arm", "实际组别描述", "Char", 200L, "Synonym Qualifier", "Exp", "Derived",
      "RAW_EX", "EXTRT",
      "Copy the actual arm description. Leave blank when ACTARMCD is blank.",
      deriv = "Description paired with ACTARMCD.",
      comment = "Blank together with ACTARMCD."),
    V("ARMNRS", "Reason Arm and/or Actual Arm is Null", "组别为空的原因", "Char", 40L, "Record Qualifier", "Exp", "Derived",
      "RAW_DS", "DSDECOD",
      "When ARMCD, ARM, ACTARMCD, and ACTARM are all blank, set SCREEN FAILURE or NOT ASSIGNED. Otherwise leave ARMNRS blank.",
      codelist = "ARMNRS",
      deriv = "SDTMIG 3.4 null-arm reason.",
      comment = "Screen failures use SCREEN FAILURE."),
    V("ACTARMUD", "Description of Unplanned Actual Arm", "计划外实际组别描述", "Char", 40L, "Record Qualifier", "Perm", "Derived",
      "RAW_EX", "EXTRT",
      "Describe an actual treatment that does not match a planned arm. Otherwise leave blank.",
      deriv = "Unplanned actual-arm description.",
      comment = "Permissible SDTMIG 3.4 variable."),
    V("COUNTRY", "Country", "国家", "Char", 3L, "Record Qualifier", "Req", "Assigned",
      "RAW_DM", "COUNTRY",
      "Assign the ISO 3166-1 alpha-3 code CHN for the synthetic sites.",
      deriv = "Constant country for the virtual sites.",
      comment = "No real site geography is used."),
    DTC_VAR("DMDTC", "Date/Time of Collection", "收集日期/时间", "RAW_DM", core = "Perm"),
    DY_VAR("DMDY", "Study Day of Collection", "收集研究日", "DMDTC")
  )
}

spec_sv <- function() {
  collect_vars(
    STUDYID_VAR("RAW_SV"),
    DOMAIN_VAR("SV"),
    USUBJID_VAR("RAW_SV"),
    SEQ_VAR("SVSEQ", "USUBJID, VISITNUM, and SVSTDTC"),
    VISITNUM_VAR("RAW_SV"),
    VISIT_VAR("RAW_SV"),
    V("VISITDY", "Planned Study Day of Visit", "计划访视研究日", "Num", 8L, "Timing", "Perm", "Derived",
      "Visit_Epoch_Map", "VISITDY",
      "Copy VISITDY for a planned visit. Leave blank for an unplanned visit.",
      deriv = "Planned day from Visit_Epoch_Map.",
      comment = "Not the actual study day. Actual days are SVSTDY and SVENDY."),
    V("TAETORD", "Planned Order of Element within Arm", "组内元素计划顺序", "Num", 8L, "Timing", "Perm", "Derived",
      "TA", "TAETORD",
      "Assign the element order that contains the visit.",
      deriv = "Element order from the trial-arm path.",
      comment = "Blank when the visit cannot be placed in an element."),
    EPOCH_VAR(),
    V("SVPRESP", "Pre-Specified", "预先规定", "Char", 1L, "Record Qualifier", "Exp", "Assigned",
      "Visit_Epoch_Map", "VISITNUM",
      "Set Y for every planned visit, including a missed planned visit. Set N for an unplanned visit.",
      codelist = "NY",
      deriv = "Y when VISITNUM is on the visit map.",
      comment = "SDTMIG 3.4 operational variable."),
    V("SVOCCUR", "Occurrence", "是否发生", "Char", 1L, "Record Qualifier", "Exp", "CRF",
      "RAW_SV", "SVOCCUR",
      "Set Y when the visit occurred and N when a planned visit was missed.",
      codelist = "NY",
      deriv = "Collected occurrence after NY mapping.",
      comment = "A missed visit is SVOCCUR N, not a legacy SVSTAT."),
    V("SVREASOC", "Reason for Occur Value", "发生状态原因", "Char", 200L, "Record Qualifier", "Perm", "CRF",
      "RAW_SV", "SVREASOC",
      "Copy the reason when SVOCCUR is N. Leave blank when the visit occurred.",
      deriv = "Reason a planned visit did not occur.",
      comment = "Replaces legacy SVREASND."),
    V("SVCNTMOD", "Contact Mode", "接触方式", "Char", 20L, "Record Qualifier", "Perm", "CRF",
      "RAW_SV", "SVCNTMOD",
      "Map 1 to IN PERSON, 2 to TELEPHONE, and 3 to VIDEO when the visit occurred.",
      codelist = "SVCNTMOD",
      deriv = "Controlled contact mode.",
      comment = "Blank when the visit did not occur."),
    DTC_VAR("SVSTDTC", "Start Date/Time of Visit", "访视开始日期/时间", "RAW_SV", time_var = "SVSTTM"),
    DTC_VAR("SVENDTC", "End Date/Time of Visit", "访视结束日期/时间", "RAW_SV", core = "Perm", time_var = "SVENTM"),
    DY_VAR("SVSTDY", "Study Day of Start of Visit", "访视开始研究日", "SVSTDTC"),
    DY_VAR("SVENDY", "Study Day of End of Visit", "访视结束研究日", "SVENDTC"),
    V("SVUPDES", "Description of Unplanned Visit", "计划外访视描述", "Char", 200L, "Record Qualifier", "Perm", "CRF",
      "RAW_SV", "SVUPDES",
      "Describe an unplanned visit. Leave blank for a planned visit.",
      deriv = "Collected description of an unplanned visit.",
      comment = "SDTM 2.0 role is Record Qualifier. SVSTAT and SVREASND are not used.")
  )
}

spec_se <- function() {
  collect_vars(
    STUDYID_VAR("DM"),
    DOMAIN_VAR("SE"),
    USUBJID_VAR("DM"),
    SEQ_VAR("SESEQ", "USUBJID, TAETORD, and SESTDTC"),
    V("ETCD", "Element Code", "元素代码", "Char", 8L, "Record Qualifier", "Req", "Derived",
      "TA", "ETCD",
      "Assign the element that the subject actually entered.",
      deriv = "Element from the subject's arm path.", key = "N",
      comment = "A screen failure does not enter BASE, TREAT, or FU."),
    V("ELEMENT", "Description of Element", "元素描述", "Char", 200L, "Synonym Qualifier", "Perm", "Derived",
      "TE", "ELEMENT",
      "Copy the element description that matches ETCD.",
      deriv = "Description from TE.",
      comment = "Paired with ETCD."),
    DTC_VAR("SESTDTC", "Start Date/Time of Element", "元素开始日期/时间", "DM", "RFSTDTC"),
    DTC_VAR("SEENDTC", "End Date/Time of Element", "元素结束日期/时间", "DM", "RFENDTC", core = "Perm"),
    DY_VAR("SESTDY", "Study Day of Start of Element", "元素开始研究日", "SESTDTC"),
    DY_VAR("SEENDY", "Study Day of End of Element", "元素结束研究日", "SEENDTC"),
    V("TAETORD", "Planned Order of Element within Arm", "组内元素计划顺序", "Num", 8L, "Timing", "Perm", "Derived",
      "TA", "TAETORD",
      "Copy the planned order of ETCD within the subject's arm.",
      deriv = "Element order from TA.",
      comment = "Blank for an unplanned element."),
    EPOCH_VAR("TA"),
    V("SEUPDES", "Description of Unplanned Element", "计划外元素描述", "Char", 200L, "Record Qualifier", "Perm", "Derived",
      "DM", "ACTARMUD",
      "Describe an unplanned element. Leave blank for a planned element.",
      deriv = "Unplanned element description.",
      comment = "Used only when the element is not in TA.")
  )
}

spec_ds <- function() {
  collect_vars(
    STUDYID_VAR("RAW_DS"),
    DOMAIN_VAR("DS"),
    USUBJID_VAR("RAW_DS"),
    SEQ_VAR("DSSEQ", "USUBJID, DSCAT, DSDECOD, and DSSTDTC"),
    V("DSTERM", "Reported Term for the Disposition Event", "处置事件报告术语", "Char", 200L, "Topic", "Req", "CRF",
      "RAW_DS", "DSTERM",
      "Copy the reported disposition term without recoding.",
      deriv = "Verbatim disposition term.",
      comment = "The standardized value is DSDECOD."),
    V("DSDECOD", "Standardized Disposition Term", "标准处置术语", "Char", 40L, "Synonym Qualifier", "Req", "CRF",
      "RAW_DS", "DSDECOD",
      "Map the disposition to DSDECOD, including COMPLETED, SCREEN FAILURE, ADVERSE EVENT, and WITHDRAWAL BY SUBJECT.",
      codelist = "DSDECOD",
      deriv = "Controlled disposition term.",
      comment = "Screen failure must agree with DM.ARMNRS."),
    V("DSCAT", "Category for Disposition Event", "处置事件类别", "Char", 40L, "Grouping Qualifier", "Req", "CRF",
      "RAW_DS", "DSCAT",
      "Map the category to DISPOSITION EVENT, PROTOCOL MILESTONE, or OTHER EVENT.",
      codelist = "DSCAT",
      deriv = "Controlled disposition category.",
      comment = "End of study is a disposition event."),
    V("DSSCAT", "Subcategory for Disposition Event", "处置事件子类", "Char", 40L, "Grouping Qualifier", "Perm", "CRF",
      "RAW_DS", "DSSCAT",
      "Copy a subcategory when one was collected.",
      deriv = "Collected subcategory.",
      comment = "Blank when not collected."),
    EPOCH_VAR(),
    DTC_VAR("DSSTDTC", "Start Date/Time of Disposition Event", "处置开始日期/时间", "RAW_DS"),
    DY_VAR("DSSTDY", "Study Day of Start of Disposition Event", "处置开始研究日", "DSSTDTC")
  )
}

spec_ie <- function() {
  collect_vars(
    STUDYID_VAR("RAW_IE"),
    DOMAIN_VAR("IE"),
    USUBJID_VAR("RAW_IE"),
    SEQ_VAR("IESEQ", "USUBJID, IECAT, and IETESTCD"),
    SPID_VAR("IESPID", "RAW_IE"),
    V("IETESTCD", "Inclusion/Exclusion Criterion Short Name", "入排标准短名", "Char", 8L, "Topic", "Req", "CRF",
      "RAW_IE", "IETESTCD",
      "Copy the criterion short name. It must exist in TI.",
      deriv = "Criterion short name from the exception CRF.",
      key = "N",
      comment = "One row per criterion that was not met."),
    V("IETEST", "Inclusion/Exclusion Criterion", "入排标准", "Char", 200L, "Synonym Qualifier", "Req", "Derived",
      "TI", "IETEST",
      "Copy the criterion text from TI for IETESTCD.",
      deriv = "Criterion text from TI.",
      comment = "Not retyped from the subject CRF."),
    V("IECAT", "Inclusion/Exclusion Category", "入排类别", "Char", 20L, "Grouping Qualifier", "Req", "CRF",
      "RAW_IE", "IECAT",
      "Copy INCLUSION or EXCLUSION from TI.",
      codelist = "IECAT",
      deriv = "Category from TI.",
      comment = "A screen failure has at least one IE row."),
    V("IESCAT", "Inclusion/Exclusion Subcategory", "入排子类", "Char", 40L, "Grouping Qualifier", "Perm", "Derived",
      "TI", "IESCAT",
      "Copy the subcategory from TI when TI defines one.",
      deriv = "Subcategory from TI.",
      comment = "Blank when TI.IESCAT is blank."),
    V("IEORRES", "I/E Criterion Original Result", "入排标准原始结果", "Char", 200L, "Result Qualifier", "Exp", "CRF",
      "RAW_IE", "IEORRES",
      "Copy the collected exception result.",
      deriv = "Original exception result.",
      comment = "Verbatim result as collected."),
    V("IESTRESC", "I/E Criterion Result in Std Format", "入排标准标准结果", "Char", 20L, "Result Qualifier", "Exp", "Derived",
      "RAW_IE", "IEORRES",
      "Standardize an inclusion that was not met to N and an exclusion that was met to Y.",
      codelist = "NY",
      deriv = "Standard exception result.",
      comment = "The IE dataset stores exceptions only."),
    VISITNUM_VAR("RAW_IE", core = "Perm"),
    VISIT_VAR("RAW_IE"),
    EPOCH_VAR(),
    DTC_VAR("IEDTC", "Date/Time of Collection", "收集日期/时间", "RAW_IE", core = "Perm"),
    DY_VAR("IEDY", "Study Day of Collection", "收集研究日", "IEDTC")
  )
}

dose_vars <- function(prefix, src, origin = "CRF", src_prefix = prefix) {
  list(
    V(paste0(prefix, "DOSE"), "Dose", "剂量", "Num", 8L, "Record Qualifier", "Perm", origin,
      src, paste0(src_prefix, "DOSE"),
      "Copy the numeric dose. Do not also populate the dose-text variable.",
      deriv = "Numeric dose. Mutually exclusive with dose text.",
      comment = "Blank when only dose text is collected."),
    V(paste0(prefix, "DOSTXT"), "Dose Description", "剂量描述", "Char", 200L, "Record Qualifier", "Perm", origin,
      src, paste0(src_prefix, "DOSTXT"),
      "Copy the dose text when a numeric dose is not available. Never populate both dose and dose text.",
      deriv = "Text dose. Mutually exclusive with numeric dose.",
      comment = "Used for free-text amounts."),
    V(paste0(prefix, "DOSU"), "Dose Units", "剂量单位", "Char", 20L, "Variable Qualifier", "Perm", origin,
      src, paste0(src_prefix, "DOSU"),
      "Map the dose unit to UNIT.",
      codelist = "UNIT",
      deriv = "Controlled dose unit.",
      comment = "Blank when no dose is present."),
    V(paste0(prefix, "DOSFRM"), "Dose Form", "剂型", "Char", 20L, "Variable Qualifier", "Perm", origin,
      src, paste0(src_prefix, "DOSFRM"),
      "Map the dose form to DOSFRM. Study treatment uses TABLET.",
      codelist = "DOSFRM",
      deriv = "Controlled dose form.",
      comment = "TABLET is not compatible with INTRAVENOUS."),
    DOSFRQ_VAR(paste0(prefix, "DOSFRQ"), src, paste0(src_prefix, "DOSFRQ"), origin),
    V(paste0(prefix, "ROUTE"), "Route of Administration", "给药途径", "Char", 20L, "Record Qualifier", "Perm", origin,
      src, paste0(src_prefix, "ROUTE"),
      "Map the route to ROUTE. Study treatment uses ORAL.",
      codelist = "ROUTE",
      deriv = "Controlled route.",
      comment = "Checked against dose form.")
  )
}

spec_ec <- function() {
  collect_vars(
    STUDYID_VAR("RAW_EC"),
    DOMAIN_VAR("EC"),
    USUBJID_VAR("RAW_EC"),
    SEQ_VAR("ECSEQ", "USUBJID, ECSTDTC, ECTRT, and VISITNUM"),
    GRPID_VAR("ECGRPID", "RAW_EC"),
    SPID_VAR("ECSPID", "RAW_EC"),
    LNKID_VAR("ECLNKID", "RAW_EC"),
    V("ECTRT", "Name of Treatment", "治疗名称", "Char", 200L, "Topic", "Req", "CRF",
      "RAW_EC", "ECTRT",
      "Copy the collected treatment name, including placebo.",
      deriv = "Collected treatment name.",
      comment = "All collected administrations stay in EC."),
    V("ECCAT", "Category for Treatment", "治疗类别", "Char", 40L, "Grouping Qualifier", "Perm", "CRF",
      "RAW_EC", "ECCAT",
      "Copy the treatment category when collected.",
      deriv = "Collected treatment category.",
      comment = "Blank when the EDC has no category."),
    V("ECPRESP", "Pre-Specified", "预先规定", "Char", 1L, "Record Qualifier", "Exp", "Assigned",
      "PROTOCOL", "ECTRT",
      "Set Y for protocol-specified study treatment and N for an addition that was not pre-specified.",
      codelist = "NY",
      deriv = "Y for planned study drug or placebo.",
      comment = "SDTMIG exposure-as-collected variable."),
    V("ECOCCUR", "Occurrence", "是否给药", "Char", 1L, "Record Qualifier", "Exp", "CRF",
      "RAW_EC", "ECOCCUR",
      "Set Y when the dose was administered and N when it was not. A not-administered row stays in EC and does not create EX.",
      codelist = "NY",
      deriv = "Collected administration flag.",
      comment = "The reason for N is SUPPEC.ECREASND, not a parent variable."),
    dose_vars("EC", "RAW_EC"),
    V("ECADJ", "Reason for Dose Adjustment", "剂量调整原因", "Char", 40L, "Record Qualifier", "Perm", "CRF",
      "RAW_EC", "ECADJ",
      "Map a dose adjustment reason to ECADJ. Leave blank when the dose was not adjusted.",
      codelist = "ECADJ",
      deriv = "Controlled dose-adjustment reason.",
      comment = "Not used as the reason a dose was not given."),
    EPOCH_VAR(),
    DTC_VAR("ECSTDTC", "Start Date/Time of Treatment", "治疗开始日期/时间", "RAW_EC", time_var = "ECSTTM"),
    DTC_VAR("ECENDTC", "End Date/Time of Treatment", "治疗结束日期/时间", "RAW_EC", core = "Perm", time_var = "ECENTM"),
    DY_VAR("ECSTDY", "Study Day of Start of Treatment", "治疗开始研究日", "ECSTDTC"),
    DY_VAR("ECENDY", "Study Day of End of Treatment", "治疗结束研究日", "ECENDTC"),
    VISITNUM_VAR("RAW_EC", core = "Perm"),
    VISIT_VAR("RAW_EC")
  )
}

spec_ex <- function() {
  collect_vars(
    STUDYID_VAR("EC"),
    DOMAIN_VAR("EX"),
    USUBJID_VAR("EC"),
    SEQ_VAR("EXSEQ", "USUBJID, EXSTDTC, EXTRT, and VISITNUM"),
    V("EXGRPID", "Group ID", "分组标识", "Char", 40L, "Identifier", "Perm", "Derived",
      "EC", "ECGRPID",
      "Copy ECGRPID from the source EC row with ECOCCUR Y.",
      deriv = "Copied from the administered EC row.",
      comment = "Blank when EC has no group."),
    V("EXSPID", "Sponsor-Defined Identifier", "申办者定义标识符", "Char", 40L, "Identifier", "Perm", "Derived",
      "EC", "ECSPID",
      "Copy ECSPID from the source EC row.",
      deriv = "Copied from the administered EC row.",
      comment = "Traceability back to EC."),
    LNKID_VAR("EXLNKID", "EC", "ECLNKID", "Derived"),
    V("EXTRT", "Name of Treatment", "治疗名称", "Char", 200L, "Topic", "Req", "Derived",
      "EC", "ECTRT",
      "Copy ECTRT from EC rows with ECOCCUR Y.",
      deriv = "Actual treatment name.",
      comment = "EX has no EXOCCUR and no EXPRESP."),
    V("EXCAT", "Category for Treatment", "治疗类别", "Char", 40L, "Grouping Qualifier", "Perm", "Derived",
      "EC", "ECCAT",
      "Copy ECCAT from the source EC row.",
      deriv = "Copied category.",
      comment = "Blank when EC category is blank."),
    dose_vars("EX", "EC", origin = "Derived", src_prefix = "EC"),
    EPOCH_VAR(),
    V("EXSTDTC", "Start Date/Time of Treatment", "治疗开始日期/时间", "Char", 20L, "Timing", "Exp", "Derived",
      "EC", "ECSTDTC",
      "Copy the ISO 8601 start from the administered EC row.",
      deriv = "Actual exposure start.",
      comment = "Not rebuilt from raw time fields."),
    V("EXENDTC", "End Date/Time of Treatment", "治疗结束日期/时间", "Char", 20L, "Timing", "Perm", "Derived",
      "EC", "ECENDTC",
      "Copy the ISO 8601 end from the administered EC row.",
      deriv = "Actual exposure end.",
      comment = "Blank when EC end is blank."),
    DY_VAR("EXSTDY", "Study Day of Start of Treatment", "治疗开始研究日", "EXSTDTC"),
    DY_VAR("EXENDY", "Study Day of End of Treatment", "治疗结束研究日", "EXENDTC"),
    V("VISITNUM", "Visit Number", "访视编号", "Num", 8L, "Timing", "Perm", "Derived",
      "EC", "VISITNUM",
      "Copy VISITNUM from the administered EC row.",
      deriv = "Visit of the actual exposure.",
      comment = "Blank when EC has no visit."),
    V("VISIT", "Visit Name", "访视名称", "Char", 40L, "Timing", "Perm", "Derived",
      "EC", "VISIT",
      "Copy VISIT from the administered EC row.",
      deriv = "Visit name of the actual exposure.",
      comment = "Blank when EC has no visit.")
  )
}

spec_ae <- function() {
  collect_vars(
    STUDYID_VAR("RAW_AE"),
    DOMAIN_VAR("AE"),
    USUBJID_VAR("RAW_AE"),
    SEQ_VAR("AESEQ", "USUBJID, AESTDTC, and AETERM"),
    SPID_VAR("AESPID", "RAW_AE"),
    V("AETERM", "Reported Term for the Adverse Event", "不良事件报告术语", "Char", 200L, "Topic", "Req", "CRF",
      "RAW_AE", "AETERM",
      "Copy the reported term. Do not guess a dictionary term. This synthetic study stores an ASCII English term.",
      deriv = "Verbatim adverse-event term. XPT character values are ASCII.",
      comment = "Chinese glosses are in ae_term_dictionary.csv and are not written to the XPT."),
    V("AEDECOD", "Dictionary-Derived Term", "词典派生术语", "Char", 200L, "Synonym Qualifier", "Exp", "CRF",
      "RAW_AE", "AEDECOD",
      "Copy a coded term only when the source supplies one. Otherwise leave blank.",
      deriv = "Dictionary term when a coded source value exists.",
      comment = "No inferred MedDRA coding."),
    V("AEBODSYS", "Body System or Organ Class", "系统器官分类", "Char", 200L, "Record Qualifier", "Exp", "CRF",
      "RAW_AE", "AEBODSYS",
      "Copy a body system only when the source supplies one. Otherwise leave blank.",
      deriv = "Body system when a coded source value exists.",
      comment = "No inferred body system."),
    V("AESEV", "Severity/Intensity", "严重程度", "Char", 20L, "Record Qualifier", "Exp", "CRF",
      "RAW_AE", "AESEV",
      "Map severity to MILD, MODERATE, or SEVERE.",
      codelist = "AESEV",
      deriv = "Controlled severity.",
      comment = "Not a toxicity grade."),
    V("AESER", "Serious Event", "严重事件", "Char", 1L, "Record Qualifier", "Exp", "Derived",
      "RAW_AE", "AESER",
      "Set Y when any seriousness criterion is Y. Otherwise set N when seriousness was assessed.",
      codelist = "NY",
      deriv = "Y if any AES* seriousness flag is Y.",
      comment = "Must agree with the seriousness criteria."),
    V("AEACN", "Action Taken with Study Treatment", "对研究治疗采取的措施", "Char", 40L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AEACN",
      "Map the action taken with study treatment to AEACN.",
      codelist = "AEACN",
      deriv = "Controlled action taken.",
      comment = "Blank when no action was recorded."),
    V("AEREL", "Causality", "相关性", "Char", 30L, "Record Qualifier", "Exp", "CRF",
      "RAW_AE", "AEREL",
      "Map investigator causality to AEREL.",
      codelist = "AEREL",
      deriv = "Controlled causality.",
      comment = "Investigator assessment."),
    V("AEOUT", "Outcome of Adverse Event", "不良事件结局", "Char", 40L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AEOUT",
      "Map the outcome to AEOUT.",
      codelist = "AEOUT",
      deriv = "Controlled outcome.",
      comment = "FATAL agrees with a death date when death is the outcome."),
    V("AESCONG", "Congenital Anomaly or Birth Defect", "先天异常或出生缺陷", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AESCONG", "Map the seriousness criterion to Y or N.", codelist = "NY",
      deriv = "Seriousness criterion.", comment = "Contributes to AESER."),
    V("AESDISAB", "Persist or Signif Disability/Incapacity", "持续或显著残疾/功能丧失", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AESDISAB", "Map the seriousness criterion to Y or N.", codelist = "NY",
      deriv = "Seriousness criterion.", comment = "Contributes to AESER."),
    V("AESDTH", "Results in Death", "导致死亡", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AESDTH", "Map the seriousness criterion to Y or N.", codelist = "NY",
      deriv = "Seriousness criterion.", comment = "Y agrees with a death outcome when both are collected."),
    V("AESHOSP", "Requires or Prolongs Hospitalization", "需要或延长住院", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AESHOSP", "Map the seriousness criterion to Y or N.", codelist = "NY",
      deriv = "Seriousness criterion.", comment = "Contributes to AESER."),
    V("AESLIFE", "Is Life Threatening", "危及生命", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AESLIFE", "Map the seriousness criterion to Y or N.", codelist = "NY",
      deriv = "Seriousness criterion.", comment = "Contributes to AESER."),
    V("AESMIE", "Other Medically Important Serious Event", "其他重要严重事件", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AESMIE", "Map the seriousness criterion to Y or N.", codelist = "NY",
      deriv = "Seriousness criterion.", comment = "Contributes to AESER."),
    V("AECONTRT", "Concomitant or Additional Trtmnt Given", "给予合并或附加治疗", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_AE", "AECONTRT", "Map concomitant or additional treatment given to Y or N.", codelist = "NY",
      deriv = "Collected treatment flag.", comment = "Not a concomitant-medication record."),
    EPOCH_VAR(),
    DTC_VAR("AESTDTC", "Start Date/Time of Adverse Event", "不良事件开始日期/时间", "RAW_AE", time_var = "AESTTM"),
    DTC_VAR("AEENDTC", "End Date/Time of Adverse Event", "不良事件结束日期/时间", "RAW_AE", core = "Perm", time_var = "AEENTM"),
    DY_VAR("AESTDY", "Study Day of Start of Adverse Event", "不良事件开始研究日", "AESTDTC"),
    DY_VAR("AEENDY", "Study Day of End of Adverse Event", "不良事件结束研究日", "AEENDTC"),
    V("AEENRTPT", "End Relative to Reference Time Point", "相对参照时点的结束", "Char", 20L, "Timing", "Perm", "CRF",
      "RAW_AE", "AEENRTPT",
      "Use ONGOING, BEFORE, AFTER, COINCIDENT, or UNKNOWN. Ongoing requires a blank end date and a populated AEENTPT. AEENRF is not used.",
      codelist = "ENRTPT",
      deriv = "End relative to the reference time point.",
      comment = "ONGOING does not coexist with AEENDTC."),
    V("AEENTPT", "End Reference Time Point", "结束参照时点", "Char", 40L, "Timing", "Perm", "CRF",
      "RAW_AE", "AEENTPT",
      "Copy the anchor, such as END OF TREATMENT, when AEENRTPT is populated.",
      deriv = "Explicit end anchor.",
      comment = "Required when AEENRTPT is ONGOING.")
  )
}

spec_cm <- function() {
  collect_vars(
    STUDYID_VAR("RAW_CM"),
    DOMAIN_VAR("CM"),
    USUBJID_VAR("RAW_CM"),
    SEQ_VAR("CMSEQ", "USUBJID, CMSTDTC, and CMTRT"),
    SPID_VAR("CMSPID", "RAW_CM"),
    V("CMTRT", "Reported Name of Drug, Med, or Therapy", "药物或治疗报告名称", "Char", 200L, "Topic", "Req", "CRF",
      "RAW_CM", "CMTRT",
      "Copy the reported medication name.",
      deriv = "Verbatim medication name.",
      comment = "Not recoded when no dictionary term is supplied."),
    V("CMDECOD", "Standardized Medication Name", "标准药物名称", "Char", 200L, "Synonym Qualifier", "Perm", "CRF",
      "RAW_CM", "CMDECOD",
      "Copy a standardized name only when the source supplies one.",
      deriv = "Standardized name when supplied.",
      comment = "Blank when the source is verbatim only."),
    V("CMCAT", "Category for Medication", "药物类别", "Char", 40L, "Grouping Qualifier", "Perm", "CRF",
      "RAW_CM", "CMCAT",
      "Copy the medication category when collected.",
      deriv = "Collected category.",
      comment = "Blank when not collected."),
    V("CMINDC", "Indication", "适应症", "Char", 200L, "Record Qualifier", "Perm", "CRF",
      "RAW_CM", "CMINDC",
      "Copy the indication. Do not replace it with an adverse-event term.",
      deriv = "Collected indication.",
      comment = "A relationship to an AE is SUPPCM.CMRELAE."),
    dose_vars("CM", "RAW_CM"),
    EPOCH_VAR(),
    DTC_VAR("CMSTDTC", "Start Date/Time of Medication", "用药开始日期/时间", "RAW_CM", core = "Perm"),
    DTC_VAR("CMENDTC", "End Date/Time of Medication", "用药结束日期/时间", "RAW_CM", core = "Perm"),
    DY_VAR("CMSTDY", "Study Day of Start of Medication", "用药开始研究日", "CMSTDTC"),
    DY_VAR("CMENDY", "Study Day of End of Medication", "用药结束研究日", "CMENDTC"),
    V("CMENRTPT", "End Relative to Reference Time Point", "相对参照时点的结束", "Char", 20L, "Timing", "Perm", "CRF",
      "RAW_CM", "CMENRTPT",
      "Use ENRTPT. Ongoing medication uses ONGOING, a blank CMENDTC, and a populated CMENTPT. CMENRF is not a variable.",
      codelist = "ENRTPT",
      deriv = "End relative to the reference time point.",
      comment = "ONGOING does not coexist with an end date."),
    V("CMENTPT", "End Reference Time Point", "结束参照时点", "Char", 40L, "Timing", "Perm", "CRF",
      "RAW_CM", "CMENTPT",
      "Copy the anchor when CMENRTPT is populated.",
      deriv = "Explicit end anchor.",
      comment = "Required when CMENRTPT is ONGOING.")
  )
}

spec_mh <- function() {
  collect_vars(
    STUDYID_VAR("RAW_MH"),
    DOMAIN_VAR("MH"),
    USUBJID_VAR("RAW_MH"),
    SEQ_VAR("MHSEQ", "USUBJID, MHSTDTC, and MHTERM"),
    V("MHTERM", "Reported Term for the Medical History", "病史报告术语", "Char", 200L, "Topic", "Req", "CRF",
      "RAW_MH", "MHTERM",
      "Copy the reported history term.",
      deriv = "Verbatim medical-history term.",
      comment = "Preserved exactly as collected."),
    V("MHDECOD", "Dictionary-Derived Term", "词典派生术语", "Char", 200L, "Synonym Qualifier", "Perm", "CRF",
      "RAW_MH", "MHDECOD",
      "Copy a coded term only when the source supplies one.",
      deriv = "Dictionary term when supplied.",
      comment = "No inferred coding."),
    V("MHCAT", "Category for Medical History", "病史类别", "Char", 40L, "Grouping Qualifier", "Perm", "CRF",
      "RAW_MH", "MHCAT",
      "Copy the history category when collected.",
      deriv = "Collected category.",
      comment = "Blank when not collected."),
    V("MHBODSYS", "Body System or Organ Class", "系统器官分类", "Char", 200L, "Record Qualifier", "Perm", "CRF",
      "RAW_MH", "MHBODSYS",
      "Copy a body system only when the source supplies one.",
      deriv = "Body system when supplied.",
      comment = "No inferred body system."),
    EPOCH_VAR(),
    DTC_VAR("MHSTDTC", "Start Date/Time of Medical History", "病史开始日期/时间", "RAW_MH", core = "Perm"),
    DTC_VAR("MHENDTC", "End Date/Time of Medical History", "病史结束日期/时间", "RAW_MH", core = "Perm"),
    DY_VAR("MHSTDY", "Study Day of Start of Medical History", "病史开始研究日", "MHSTDTC"),
    DY_VAR("MHENDY", "Study Day of End of Medical History", "病史结束研究日", "MHENDTC"),
    V("MHENRTPT", "End Relative to Reference Time Point", "相对参照时点的结束", "Char", 20L, "Timing", "Perm", "CRF",
      "RAW_MH", "MHENRTPT",
      "Use ENRTPT. Ongoing history uses ONGOING and MHENTPT, with a blank end date. MHENRF is not a variable.",
      codelist = "ENRTPT",
      deriv = "End relative to the reference time point.",
      comment = "ONGOING does not coexist with MHENDTC."),
    V("MHENTPT", "End Reference Time Point", "结束参照时点", "Char", 40L, "Timing", "Perm", "CRF",
      "RAW_MH", "MHENTPT",
      "Copy the anchor when MHENRTPT is populated.",
      deriv = "Explicit end anchor.",
      comment = "Required when MHENRTPT is ONGOING.")
  )
}

spec_su <- function() {
  collect_vars(
    STUDYID_VAR("RAW_SU"),
    DOMAIN_VAR("SU"),
    USUBJID_VAR("RAW_SU"),
    SEQ_VAR("SUSEQ", "USUBJID, SUSTDTC, and SUTRT"),
    SPID_VAR("SUSPID", "RAW_SU"),
    V("SUTRT", "Reported Name of Substance", "物质报告名称", "Char", 200L, "Topic", "Req", "CRF",
      "RAW_SU", "SUTRT",
      "Copy the reported substance name.",
      deriv = "Verbatim substance name.",
      comment = "Tobacco, alcohol, or caffeine as collected."),
    V("SUDECOD", "Standardized Substance Name", "标准物质名称", "Char", 200L, "Synonym Qualifier", "Perm", "CRF",
      "RAW_SU", "SUDECOD",
      "Copy a standardized name only when the source supplies one.",
      deriv = "Standardized substance name when supplied.",
      comment = "Blank when not supplied."),
    V("SUCAT", "Category for Substance Use", "物质使用类别", "Char", 40L, "Grouping Qualifier", "Perm", "CRF",
      "RAW_SU", "SUCAT",
      "Copy the substance category when collected.",
      deriv = "Collected category.",
      comment = "Blank when not collected."),
    V("SUPRESP", "Pre-Specified", "预先规定", "Char", 1L, "Record Qualifier", "Perm", "Assigned",
      "PROTOCOL", "SUTRT",
      "Set Y when the substance was pre-specified on the CRF.",
      codelist = "NY",
      deriv = "Pre-specified substance flag.",
      comment = "Permissible collection flag."),
    V("SUOCCUR", "Occurrence", "是否发生", "Char", 1L, "Record Qualifier", "Perm", "CRF",
      "RAW_SU", "SUOCCUR",
      "Set Y or N. When N, amount, duration, and dates are blank.",
      codelist = "NY",
      deriv = "Collected occurrence.",
      comment = "A no answer does not create a duration."),
    V("SUDOSTXT", "Dose Description", "使用量描述", "Char", 200L, "Record Qualifier", "Perm", "CRF",
      "RAW_SU", "SUDOSTXT",
      "Copy the text amount. Do not create SUDURU.",
      deriv = "Text amount of substance use.",
      comment = "SDTMIG uses text amount rather than a duration unit."),
    V("SUDUR", "Duration of Substance Use", "物质使用持续时间", "Char", 20L, "Record Qualifier", "Perm", "CRF",
      "RAW_SU", "SUDUR",
      "Store an ISO 8601 duration such as P10Y. Do not create SUDURU.",
      deriv = "ISO 8601 duration.",
      comment = "No separate duration-unit variable."),
    EPOCH_VAR(),
    DTC_VAR("SUSTDTC", "Start Date/Time of Substance Use", "物质使用开始日期/时间", "RAW_SU", core = "Perm"),
    DTC_VAR("SUENDTC", "End Date/Time of Substance Use", "物质使用结束日期/时间", "RAW_SU", core = "Perm"),
    DY_VAR("SUSTDY", "Study Day of Start of Substance Use", "物质使用开始研究日", "SUSTDTC"),
    DY_VAR("SUENDY", "Study Day of End of Substance Use", "物质使用结束研究日", "SUENDTC"),
    V("SUENRTPT", "End Relative to Reference Time Point", "相对参照时点的结束", "Char", 20L, "Timing", "Perm", "CRF",
      "RAW_SU", "SUENRTPT",
      "Use ENRTPT. Ongoing use sets ONGOING and SUENTPT, with a blank end date. SUENRF is not a variable.",
      codelist = "ENRTPT",
      deriv = "End relative to the reference time point.",
      comment = "ONGOING does not coexist with SUENDTC."),
    V("SUENTPT", "End Reference Time Point", "结束参照时点", "Char", 40L, "Timing", "Perm", "CRF",
      "RAW_SU", "SUENTPT",
      "Copy the anchor when SUENRTPT is populated.",
      deriv = "Explicit end anchor.",
      comment = "Required when SUENRTPT is ONGOING.")
  )
}

spec_vs <- function() {
  collect_vars(
    STUDYID_VAR("RAW_VS"),
    DOMAIN_VAR("VS"),
    USUBJID_VAR("RAW_VS"),
    SEQ_VAR("VSSEQ", "USUBJID, VISITNUM, VSTESTCD, and VSDTC"),
    V("VSTESTCD", "Vital Signs Test Short Name", "生命体征检查短名", "Char", 8L, "Topic", "Req", "CRF",
      "Finding_Test_Map", "TESTCD",
      "Map the collected test to SYSBP, DIABP, PULSE, TEMP, HEIGHT, WEIGHT, or BMI.",
      deriv = "Test short name from Finding_Test_Map.", key = "N",
      comment = "BMI may be derived from HEIGHT and WEIGHT."),
    V("VSTEST", "Vital Signs Test Name", "生命体征检查名称", "Char", 40L, "Synonym Qualifier", "Req", "Derived",
      "Finding_Test_Map", "TEST",
      "Copy TEST from Finding_Test_Map for VSTESTCD.",
      deriv = "Standard test name.",
      comment = "At most 40 characters."),
    V("VSCAT", "Category for Vital Signs", "生命体征类别", "Char", 40L, "Grouping Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "CAT",
      "Copy CAT from Finding_Test_Map.",
      deriv = "Test category.",
      comment = "VITAL SIGNS for this study."),
    result_vars(
      "VS", "RAW_VS",
      "Standardize the original result into the standard unit from Finding_Test_Map."
    ),
    V("VSPOS", "Vital Signs Position of Subject", "生命体征体位", "Char", 20L, "Record Qualifier", "Perm", "CRF",
      "RAW_VS", "VSPOS",
      "Map the position to VSPOS when collected.",
      codelist = "VSPOS",
      deriv = "Controlled position.",
      comment = "Used for blood pressure and pulse."),
    V("VSLOC", "Location of Vital Signs Measurement", "生命体征测量部位", "Char", 20L, "Record Qualifier", "Perm", "CRF",
      "RAW_VS", "VSLOC",
      "Map the location to VSLOC when collected.",
      codelist = "VSLOC",
      deriv = "Controlled location.",
      comment = "Blank when not collected."),
    VISITNUM_VAR("RAW_VS"),
    VISIT_VAR("RAW_VS"),
    EPOCH_VAR(),
    DTC_VAR("VSDTC", "Date/Time of Measurements", "测量日期/时间", "RAW_VS", time_var = "VSTM"),
    DY_VAR("VSDY", "Study Day of Vital Signs", "生命体征研究日", "VSDTC")
  )
}

spec_eg <- function() {
  collect_vars(
    STUDYID_VAR("RAW_EG"),
    DOMAIN_VAR("EG"),
    USUBJID_VAR("RAW_EG"),
    SEQ_VAR("EGSEQ", "USUBJID, VISITNUM, EGTESTCD, and EGDTC"),
    V("EGTESTCD", "ECG Test or Examination Short Name", "心电图检查短名", "Char", 8L, "Topic", "Req", "CRF",
      "Finding_Test_Map", "TESTCD",
      "Map the collected test to HR, PR, QRS, QT, QTCF, RR, or INTP. A page that was not done is one EGALL row and suppresses per-test placeholders.",
      deriv = "Test short name from Finding_Test_Map, or EGALL when the page was not done.",
      comment = "EGALL is the group-level not-done code."),
    V("EGTEST", "ECG Test or Examination Name", "心电图检查名称", "Char", 40L, "Synonym Qualifier", "Req", "Derived",
      "Finding_Test_Map", "TEST",
      "Copy TEST from Finding_Test_Map. EGALL uses ECG Test Results.",
      deriv = "Standard test name.",
      comment = "At most 40 characters."),
    V("EGCAT", "Category for ECG", "心电图类别", "Char", 40L, "Grouping Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "CAT",
      "Copy CAT from Finding_Test_Map.",
      deriv = "Test category.",
      comment = "MEASUREMENT, INTERVAL, or INTERPRETATION."),
    result_vars(
      "EG", "RAW_EG",
      "Standardize numeric ECG measurements. For EGTESTCD INTP, standardize the interpretation with FINDING_INTERP."
    ),
    V("EGMETHOD", "Method of ECG Test", "心电图检查方法", "Char", 40L, "Record Qualifier", "Perm", "CRF",
      "RAW_EG", "EGMETHOD",
      "Map the method to EGMETHOD.",
      codelist = "EGMETHOD",
      deriv = "Controlled ECG method.",
      comment = "Clinical significance is SUPPEG.EGCLSIG, not an EG variable."),
    VISITNUM_VAR("RAW_EG"),
    VISIT_VAR("RAW_EG"),
    EPOCH_VAR(),
    DTC_VAR("EGDTC", "Date/Time of ECG", "心电图日期/时间", "RAW_EG", time_var = "EGTM"),
    DY_VAR("EGDY", "Study Day of ECG", "心电图研究日", "EGDTC")
  )
}

spec_lb <- function() {
  collect_vars(
    STUDYID_VAR("RAW_LB"),
    DOMAIN_VAR("LB"),
    USUBJID_VAR("RAW_LB"),
    SEQ_VAR("LBSEQ", "USUBJID, VISITNUM, LBTESTCD, and LBDTC"),
    V("LBTESTCD", "Lab Test or Examination Short Name", "实验室检查短名", "Char", 8L, "Topic", "Req", "CRF",
      "Finding_Test_Map", "TESTCD",
      "Map the collected test to RBC, WBC, HGB, ALT, AST, GLUC, CREAT, PH, SPGRAV, or HCG.",
      deriv = "Test short name from Finding_Test_Map.",
      comment = "Ten laboratory tests are in scope."),
    V("LBTEST", "Lab Test or Examination Name", "实验室检查名称", "Char", 40L, "Synonym Qualifier", "Req", "Derived",
      "Finding_Test_Map", "TEST",
      "Copy TEST from Finding_Test_Map.",
      deriv = "Standard test name.",
      comment = "At most 40 characters."),
    V("LBCAT", "Category for Lab Test", "实验室检查类别", "Char", 40L, "Grouping Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "CAT",
      "Copy CAT from Finding_Test_Map: HEMATOLOGY, CHEMISTRY, or URINALYSIS.",
      deriv = "Test category.",
      comment = "Category comes from the test map."),
    V("LBORRES", "Result or Finding in Original Units", "原始结果", "Char", 200L, "Result Qualifier", "Exp", "CRF",
      "RAW_LB", "LBORRES",
      "Copy the collected result, including a qualitative HCG result.",
      deriv = "Direct copy of the original result.",
      comment = "Blank when the test was not done."),
    V("LBORRESU", "Original Units", "原始单位", "Char", 20L, "Variable Qualifier", "Perm", "CRF",
      "RAW_LB", "LBORRESU",
      "Map the collected unit to UNIT. Leave blank for unitless or qualitative tests.",
      codelist = "UNIT",
      deriv = "Controlled original unit.",
      comment = "Blank for pH, specific gravity, and HCG."),
    V("LBORNRLO", "Reference Range Lower Limit in Orig Unit", "原始单位参考范围下限", "Char", 20L, "Variable Qualifier", "Perm", "CRF",
      "RAW_LB", "LBORNRLO",
      "Copy the original-unit lower reference limit.",
      deriv = "Collected original lower limit.",
      comment = "Character so that inequalities can be stored."),
    V("LBORNRHI", "Reference Range Upper Limit in Orig Unit", "原始单位参考范围上限", "Char", 20L, "Variable Qualifier", "Perm", "CRF",
      "RAW_LB", "LBORNRHI",
      "Copy the original-unit upper reference limit.",
      deriv = "Collected original upper limit.",
      comment = "Character so that inequalities can be stored."),
    V("LBSTRESC", "Character Result/Finding in Std Format", "标准结果（字符）", "Char", 200L, "Result Qualifier", "Exp", "Derived",
      "RAW_LB", "LBORRES",
      "Standardize the result in the standard unit. Qualitative HCG uses the collected positive or negative text.",
      deriv = "Standardized character result.",
      comment = "Blank when STAT is NOT DONE."),
    V("LBSTRESN", "Numeric Result/Finding in Standard Units", "标准结果（数值）", "Num", 8L, "Result Qualifier", "Perm", "Derived",
      "RAW_LB", "LBORRES",
      "Numeric standardized result for quantitative tests. Blank for HCG and for NOT DONE.",
      deriv = "Numeric standardized result.",
      comment = "Blank when the result is not numeric."),
    V("LBSTRESU", "Standard Units", "标准单位", "Char", 20L, "Variable Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "Standard_Unit",
      "Copy Standard_Unit from Finding_Test_Map when a numeric standard result is present.",
      codelist = "UNIT",
      deriv = "Standard unit from the test map.",
      comment = "Blank for qualitative tests."),
    V("LBSTNRLO", "Reference Range Lower Limit in Std Unit", "标准单位参考范围下限", "Char", 20L, "Variable Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "Ref_Low",
      "Copy the standard-unit lower limit from Finding_Test_Map or from a converted original limit.",
      deriv = "Standard-unit lower reference limit.",
      comment = "Blank when the test has no numeric range."),
    V("LBSTNRHI", "Reference Range Upper Limit in Std Unit", "标准单位参考范围上限", "Char", 20L, "Variable Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "Ref_High",
      "Copy the standard-unit upper limit from Finding_Test_Map or from a converted original limit.",
      deriv = "Standard-unit upper reference limit.",
      comment = "Blank when the test has no numeric range."),
    V("LBNRIND", "Reference Range Indicator", "参考范围指示", "Char", 20L, "Variable Qualifier", "Perm", "Derived",
      "RAW_LB", "LBSTRESN",
      "Set NORMAL, LOW, HIGH, or ABNORMAL by comparing the standard result with the standard range.",
      codelist = "LBNRIND",
      deriv = "Derived reference-range indicator.",
      comment = "Blank when the range or the result is missing."),
    V("LBSTAT", "Completion Status", "完成状态", "Char", 8L, "Record Qualifier", "Perm", "CRF",
      "RAW_LB", "LBSTAT",
      "Set NOT DONE when the test was not performed. A time without a collection date is rejected and does not create a result.",
      codelist = "STAT",
      deriv = "Controlled completion status.",
      comment = "NOT DONE cannot coexist with a result."),
    V("LBREASND", "Reason Not Done", "未完成原因", "Char", 200L, "Record Qualifier", "Perm", "CRF",
      "RAW_LB", "LBREASND",
      "Copy the reason when LBSTAT is NOT DONE.",
      deriv = "Reason the test was not done.",
      comment = "Blank when the test was done."),
    LOBX_VAR("LBLOBXFL"),
    VISITNUM_VAR("RAW_LB"),
    VISIT_VAR("RAW_LB"),
    EPOCH_VAR(),
    DTC_VAR("LBDTC", "Date/Time of Specimen Collection", "样本采集日期/时间", "RAW_LB", time_var = "LBTM"),
    DY_VAR("LBDY", "Study Day of Specimen Collection", "样本采集研究日", "LBDTC")
  )
}

spec_pe <- function() {
  collect_vars(
    STUDYID_VAR("RAW_PE"),
    DOMAIN_VAR("PE"),
    USUBJID_VAR("RAW_PE"),
    SEQ_VAR("PESEQ", "USUBJID, VISITNUM, PETESTCD, and PEDTC"),
    V("PETESTCD", "Body System Examined Short Name", "检查身体系统短名", "Char", 8L, "Topic", "Req", "CRF",
      "Finding_Test_Map", "TESTCD",
      "Map the body system to GENERAL, HEADNECK, CHEST, CARDIO, ABDOMEN, SKIN, MUSSKE, NEURO, or LYMSYS. A page that was not done is one PEALL row.",
      deriv = "Body-system short name, or PEALL for a not-done page.",
      comment = "PEALL suppresses empty body-system rows."),
    V("PETEST", "Body System Examined", "检查身体系统", "Char", 40L, "Synonym Qualifier", "Req", "Derived",
      "Finding_Test_Map", "TEST",
      "Copy TEST from Finding_Test_Map. PEALL uses Physical Examination.",
      deriv = "Standard body-system name.",
      comment = "At most 40 characters."),
    V("PECAT", "Category for Examination", "检查类别", "Char", 40L, "Grouping Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "CAT",
      "Copy CAT from Finding_Test_Map.",
      deriv = "Examination category.",
      comment = "PHYSICAL EXAMINATION for body systems."),
    V("PEORRES", "Result or Finding in Original Units", "原始结果", "Char", 200L, "Result Qualifier", "Exp", "CRF",
      "RAW_PE", "PEORRES",
      "Copy the collected finding text.",
      deriv = "Verbatim examination finding.",
      comment = "Blank when the examination was not done."),
    V("PEORRESU", "Original Units", "原始单位", "Char", 20L, "Variable Qualifier", "Perm", "CRF",
      "RAW_PE", "PEORRESU",
      "Map a unit only when the finding has one. Body-system findings are normally unitless.",
      codelist = "UNIT",
      deriv = "Original unit when present.",
      comment = "Usually blank."),
    V("PESTRESC", "Character Result/Finding in Std Format", "标准结果（字符）", "Char", 200L, "Result Qualifier", "Exp", "Derived",
      "RAW_PE", "PEORRES",
      "Standardize the finding to FINDING_INTERP.",
      codelist = "FINDING_INTERP",
      deriv = "Controlled examination result.",
      comment = "NORMAL must not be paired with SUPPPE PECLSIG Y."),
    V("PESTRESN", "Numeric Result/Finding in Standard Units", "标准结果（数值）", "Num", 8L, "Result Qualifier", "Perm", "Derived",
      "RAW_PE", "PEORRES",
      "Leave blank. Body-system findings in this study are qualitative.",
      deriv = "Not used for qualitative body-system findings.",
      comment = "Retained so the findings structure is complete."),
    V("PESTRESU", "Standard Units", "标准单位", "Char", 20L, "Variable Qualifier", "Perm", "Derived",
      "Finding_Test_Map", "Standard_Unit",
      "Leave blank for qualitative body-system findings.",
      codelist = "UNIT",
      deriv = "Standard unit when a numeric result exists.",
      comment = "Usually blank."),
    V("PESTAT", "Completion Status", "完成状态", "Char", 8L, "Record Qualifier", "Perm", "CRF",
      "RAW_PE", "PESTAT",
      "Set NOT DONE when the body system or the whole page was not examined.",
      codelist = "STAT",
      deriv = "Controlled completion status.",
      comment = "NOT DONE cannot coexist with a result."),
    V("PEREASND", "Reason Not Done", "未完成原因", "Char", 200L, "Record Qualifier", "Perm", "CRF",
      "RAW_PE", "PEREASND",
      "Copy the reason when PESTAT is NOT DONE.",
      deriv = "Reason the examination was not done.",
      comment = "Required on a NOT DONE row."),
    LOBX_VAR("PELOBXFL"),
    V("PEMETHOD", "Method of Physical Examination", "体格检查方法", "Char", 40L, "Record Qualifier", "Perm", "CRF",
      "RAW_PE", "PEMETHOD",
      "Map the method to PEMETHOD.",
      codelist = "PEMETHOD",
      deriv = "Controlled examination method.",
      comment = "Clinical significance is SUPPPE.PECLSIG, not a PE variable."),
    VISITNUM_VAR("RAW_PE"),
    VISIT_VAR("RAW_PE"),
    EPOCH_VAR(),
    DTC_VAR("PEDTC", "Date/Time of Examination", "检查日期/时间", "RAW_PE", time_var = "PETM"),
    DY_VAR("PEDY", "Study Day of Examination", "检查研究日", "PEDTC")
  )
}

spec_supp <- function(parent) {
  dataset <- paste0("SUPP", parent)
  collect_vars(
    V("STUDYID", "Study Identifier", "研究标识符", "Char", 20L, "Identifier", "Req", "Assigned",
      parent, "STUDYID",
      "Copy STUDYID from the parent record.",
      deriv = "Parent study identifier.", key = "Y",
      comment = paste0("Key variable of ", dataset, ".")),
    V("RDOMAIN", "Related Domain Abbreviation", "相关域名缩写", "Char", 2L, "Identifier", "Req", "Assigned",
      "ASSIGNED", "RDOMAIN",
      paste0("Assign the constant ", parent, "."),
      deriv = paste0("Constant parent domain ", parent, "."), key = "Y",
      comment = paste0("Parent domain of ", dataset, ".")),
    V("USUBJID", "Unique Subject Identifier", "唯一受试者标识符", "Char", 40L, "Identifier", "Req", "Derived",
      parent, "USUBJID",
      "Copy USUBJID from the parent record.",
      deriv = "Parent unique subject identifier.", key = "Y",
      comment = "Must match an existing parent subject."),
    V("IDVAR", "Identifying Variable", "标识变量", "Char", 8L, "Identifier", "Exp", "Assigned",
      parent, "IDVAR",
      paste0("Set IDVAR to the parent sequence variable ", parent, "SEQ after that sequence is final."),
      deriv = "Name of the parent identifier variable.", key = "Y",
      comment = "Built only after the parent sequence is final."),
    V("IDVARVAL", "Identifying Variable Value", "标识变量值", "Char", 200L, "Identifier", "Exp", "Derived",
      parent, "IDVAR",
      "Copy the parent value of IDVAR. Do not create a row when the parent key does not exist.",
      deriv = "Value of the parent identifier.", key = "Y",
      comment = "An unmatched value is an orphan supplemental record."),
    V("QNAM", "Qualifier Variable Name", "限定语变量名", "Char", 8L, "Topic", "Req", "Assigned",
      "SUPP_Definitions", "QNAM",
      paste0("Use only a QNAM defined for ", parent, " in SUPP_Definitions. QNAM is at most 8 characters."),
      deriv = "Supplemental qualifier name.", key = "Y",
      comment = "Not a standard parent variable."),
    V("QLABEL", "Qualifier Variable Label", "限定语变量标签", "Char", 40L, "Synonym Qualifier", "Req", "Assigned",
      "SUPP_Definitions", "QLABEL",
      "Copy QLABEL from SUPP_Definitions. The label is at most 40 characters.",
      deriv = "Supplemental qualifier label.",
      comment = "English label for the QNAM."),
    V("QVAL", "Data Value", "数据值", "Char", 200L, "Result Qualifier", "Req", "CRF",
      parent, "QVAL",
      "Copy the non-missing qualifier value. Do not write a blank, a single dot, or a value that belongs in a standard parent variable.",
      deriv = "Non-missing supplemental value.",
      comment = "Empty and dot values are not submitted."),
    V("QORIG", "Origin", "来源", "Char", 20L, "Record Qualifier", "Exp", "Assigned",
      "SUPP_Definitions", "QORIG",
      "Copy QORIG from SUPP_Definitions.",
      codelist = "ORIGIN",
      deriv = "Origin of the supplemental value.",
      comment = "CRF for collected qualifiers."),
    V("QEVAL", "Evaluator", "评估者", "Char", 40L, "Record Qualifier", "Perm", "Assigned",
      "SUPP_Definitions", "QEVAL",
      "Copy QEVAL from SUPP_Definitions. Leave blank when no evaluator is defined.",
      deriv = "Evaluator of the supplemental value.",
      comment = "INVESTIGATOR for assessed qualifiers; otherwise blank.")
  )
}

build_domain_vars <- function(dataset) {
  if (startsWith(dataset, "SUPP")) {
    return(spec_supp(substring(dataset, 5L)))
  }
  fn <- get(paste0("spec_", tolower(dataset)), mode = "function", inherits = TRUE)
  fn()
}

compile_block <- function(domain, dataset, dataset_label, vars) {
  if (!length(vars)) {
    stop("No variables were defined for ", dataset, ".")
  }
  n <- length(vars)
  pull <- function(name) {
    vapply(vars, function(item) as.character(item[[name]]), character(1))
  }
  out <- data.frame(
    Domain = rep(domain, n),
    Dataset = rep(dataset, n),
    Dataset_Label = rep(dataset_label, n),
    Variable = pull("variable"),
    Variable_Label = pull("label"),
    Chinese_Label = pull("cn"),
    Type = pull("type"),
    Length = vapply(vars, function(item) as.integer(item$var_length), integer(1)),
    Order = seq_len(n),
    Role = pull("role"),
    Core = pull("core"),
    Origin = pull("origin"),
    Source_Dataset = pull("src_ds"),
    Source_Variable = pull("src_var"),
    Mapping_Rule = pull("map"),
    Codelist = pull("codelist"),
    Derivation_Rule = pull("deriv"),
    Key_Flag = pull("key"),
    Sort_Order = seq_len(n),
    Standard_Version = rep(STD_VERSION, n),
    Status = rep("ACTIVE", n),
    Comment = pull("comment"),
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  out
}

build_master_spec <- function() {
  blocks <- lapply(seq_len(nrow(DATASET_PLAN)), function(i) {
    dataset <- DATASET_PLAN$Dataset[[i]]
    compile_block(
      domain = dataset,
      dataset = dataset,
      dataset_label = DATASET_PLAN$Dataset_Label[[i]],
      vars = build_domain_vars(dataset)
    )
  })
  spec <- do.call(rbind, blocks)
  rownames(spec) <- NULL
  assert_master_spec(spec)
  spec
}

assert_master_spec <- function(spec) {
  problems <- character(0)
  add <- function(msg) {
    problems <<- c(problems, msg)
  }
  required <- c(
    "Domain", "Dataset", "Dataset_Label", "Variable", "Variable_Label", "Chinese_Label",
    "Type", "Length", "Order", "Role", "Core", "Origin", "Source_Dataset", "Source_Variable",
    "Mapping_Rule", "Derivation_Rule", "Key_Flag", "Sort_Order", "Standard_Version", "Status", "Comment"
  )
  missing_cols <- setdiff(required, names(spec))
  if (length(missing_cols)) {
    add(paste("Missing columns:", paste(missing_cols, collapse = ", ")))
  }
  if (length(problems)) {
    stop(paste(c("Master spec failed validation:", problems), collapse = "\n"))
  }
  for (col in required) {
    if (any(is.na(spec[[col]]) | !nzchar(trimws(as.character(spec[[col]]))))) {
      add(paste("Blank required field in", col))
    }
  }
  if (any(is.na(spec$Codelist))) {
    add("Codelist contains NA. Use a blank string when a variable has no codelist.")
  }
  datasets <- unique(spec$Dataset)
  if (!identical(datasets, DATASET_PLAN$Dataset)) {
    add("Dataset order or membership is not the 29-dataset contract.")
  }
  if (any(nchar(spec$Dataset) > 8L | !grepl("^[A-Z][A-Z0-9]{0,7}$", spec$Dataset))) {
    add("A dataset name is not 1 to 8 uppercase ASCII characters.")
  }
  if (any(nchar(spec$Variable) > 8L | !grepl("^[A-Z][A-Z0-9]{0,7}$", spec$Variable))) {
    add("A variable name is not 1 to 8 uppercase ASCII characters.")
  }
  label_bytes <- nchar(spec$Variable_Label, type = "bytes", allowNA = TRUE)
  label_chars <- nchar(spec$Variable_Label, type = "chars", allowNA = TRUE)
  if (any(is.na(label_bytes) | label_bytes > 40L | label_chars > 40L)) {
    bad <- unique(spec$Variable_Label[is.na(label_bytes) | label_bytes > 40L | label_chars > 40L])
    add(paste("Variable label exceeds 40 characters:", paste(bad, collapse = " | ")))
  }
  ds_bytes <- nchar(spec$Dataset_Label, type = "bytes", allowNA = TRUE)
  if (any(is.na(ds_bytes) | ds_bytes > 40L | grepl("[^\001-\177]", spec$Dataset_Label, perl = TRUE))) {
    add("A dataset label is not ASCII or exceeds 40 characters.")
  }
  if (any(grepl("[^\001-\177]", spec$Variable_Label, perl = TRUE))) {
    add("A variable label contains a non-ASCII character.")
  }
  if (any(!spec$Type %in% c("Char", "Num"))) {
    add("Type must be Char or Num.")
  }
  bad_num <- spec$Type == "Num" & spec$Length != 8L
  bad_char <- spec$Type == "Char" & (is.na(spec$Length) | spec$Length < 1L | spec$Length > 200L)
  if (any(bad_num | bad_char)) {
    add("Length must be 8 for Num and a positive integer of at most 200 for Char.")
  }
  if (any(!spec$Role %in% ALLOWED_ROLES)) {
    add(paste("Unexpected Role:", paste(unique(spec$Role[!spec$Role %in% ALLOWED_ROLES]), collapse = ", ")))
  }
  if (any(!spec$Core %in% ALLOWED_CORE)) {
    add("Core must be Req, Exp, or Perm.")
  }
  if (any(!spec$Origin %in% ALLOWED_ORIGIN)) {
    add("Origin is outside Protocol, Assigned, CRF, Derived, and eDT.")
  }
  if (any(!spec$Key_Flag %in% c("Y", "N"))) {
    add("Key_Flag must be Y or N.")
  }
  if (any(spec$Standard_Version != STD_VERSION)) {
    add("Standard_Version is not SDTMIG 3.4 / SDTM 2.0.")
  }
  if (any(spec$Status != "ACTIVE")) {
    add("Status is not ACTIVE.")
  }
  keys <- paste(spec$Dataset, spec$Variable, sep = "|")
  if (any(duplicated(keys))) {
    add(paste("Duplicate Dataset/Variable:", paste(unique(keys[duplicated(keys)]), collapse = ", ")))
  }
  for (ds in unique(spec$Dataset)) {
    ord <- as.integer(spec$Order[spec$Dataset == ds])
    sort_ord <- as.integer(spec$Sort_Order[spec$Dataset == ds])
    if (!identical(ord, seq_along(ord))) {
      add(paste("Order is not contiguous for", ds))
    }
    if (!identical(sort_ord, ord)) {
      add(paste("Sort_Order does not follow Order for", ds))
    }
  }
  forbidden <- c(
    "SVSTAT", "SVREASND", "EXOCCUR", "EXPRESP", "CMENRF", "MHENRF", "SUENRF", "AEENRF",
    "SUDURU", "VSBLFL", "EGBLFL", "LBBLFL", "PEBLFL", "PECLSIG", "LBCLSIG", "EGCLSIG", "PECOMM"
  )
  hit <- intersect(spec$Variable, forbidden)
  if (length(hit)) {
    add(paste("Forbidden variable present:", paste(hit, collapse = ", ")))
  }
  must_have <- function(dataset, variables) {
    got <- spec$Variable[spec$Dataset == dataset]
    miss <- setdiff(variables, got)
    if (length(miss)) {
      add(paste(dataset, "is missing", paste(miss, collapse = ", ")))
    }
  }
  must_have("DM", c(
    "STUDYID", "DOMAIN", "USUBJID", "SUBJID", "RFSTDTC", "RFENDTC", "RFXSTDTC", "RFXENDTC",
    "RFICDTC", "RFPENDTC", "DTHDTC", "DTHFL", "SITEID", "BRTHDTC", "AGE", "AGEU", "SEX",
    "RACE", "ETHNIC", "ARMCD", "ARM", "ACTARMCD", "ACTARM", "ARMNRS", "ACTARMUD", "COUNTRY"
  ))
  must_have("SV", c(
    "SVPRESP", "SVOCCUR", "SVREASOC", "SVCNTMOD", "SVSTDTC", "SVENDTC", "SVSTDY", "SVENDY", "SVUPDES"
  ))
  must_have("AE", c(
    "AESEQ", "AESPID", "AETERM", "AEDECOD", "AEBODSYS", "AESEV", "AESER", "AEACN", "AEREL",
    "AEOUT", "AESCONG", "AESDISAB", "AESDTH", "AESHOSP", "AESLIFE", "AESMIE", "AECONTRT",
    "AESTDTC", "AEENDTC", "AESTDY", "AEENDY", "AEENRTPT", "AEENTPT"
  ))
  must_have("MH", c("MHTERM", "MHDECOD", "MHCAT", "MHBODSYS", "MHSTDTC", "MHENDTC", "MHENRTPT", "MHENTPT"))
  must_have("CM", c("CMDOSE", "CMDOSTXT", "CMDOSFRQ", "CMENRTPT", "CMENTPT"))
  must_have("SU", c("SUDOSTXT", "SUDUR", "SUENRTPT", "SUENTPT"))
  must_have("EC", c("ECPRESP", "ECOCCUR", "ECADJ", "ECDOSFRQ"))
  must_have("EX", c("EXDOSFRQ"))
  for (prefix in c("VS", "EG", "LB", "PE")) {
    must_have(prefix, paste0(prefix, "LOBXFL"))
  }
  role_of <- function(dataset, variable) {
    spec$Role[spec$Dataset == dataset & spec$Variable == variable]
  }
  for (pair in list(c("SV", "SVUPDES"), c("EC", "ECDOSFRQ"), c("EX", "EXDOSFRQ"), c("CM", "CMDOSFRQ"))) {
    got <- role_of(pair[[1]], pair[[2]])
    if (!identical(got, "Record Qualifier")) {
      add(paste(pair[[1]], pair[[2]], "Role is not Record Qualifier"))
    }
  }
  supp_order <- c("STUDYID", "RDOMAIN", "USUBJID", "IDVAR", "IDVARVAL", "QNAM", "QLABEL", "QVAL", "QORIG", "QEVAL")
  supp_sets <- DATASET_PLAN$Dataset[startsWith(DATASET_PLAN$Dataset, "SUPP")]
  for (ds in supp_sets) {
    got <- spec$Variable[spec$Dataset == ds]
    if (!identical(got, supp_order)) {
      add(paste(ds, "does not have the 10 SUPP variables in order"))
    }
  }
  if (length(problems)) {
    stop(paste(c("Master spec failed validation:", problems), collapse = "\n"))
  }
  invisible(spec)
}

build_dataset_summary <- function(spec) {
  rows <- lapply(seq_len(nrow(DATASET_PLAN)), function(i) {
    ds <- DATASET_PLAN$Dataset[[i]]
    part <- spec[spec$Dataset == ds, , drop = FALSE]
    keys <- part$Variable[part$Key_Flag == "Y"]
    data.frame(
      Dataset = ds,
      Class = DATASET_PLAN$Class[[i]],
      Dataset_Label = DATASET_PLAN$Dataset_Label[[i]],
      Variable_Count = nrow(part),
      Key_Variables = paste(keys, collapse = ", "),
      Standard_Version = STD_VERSION,
      Status = "ACTIVE",
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

build_study_overview <- function() {
  data.frame(
    Parameter = c(
      "Study Identifier",
      "Study Title",
      "Compound",
      "Indication",
      "Phase",
      "Study Design",
      "Standard Version",
      "SDTM Version",
      "SDTMIG Version",
      "Controlled Terminology",
      "Arm OS101-LD",
      "Arm OS101-HD",
      "Arm PBO",
      "Null Arm Rule",
      "Site 101",
      "Site 102",
      "Site 103",
      "Planned Visits",
      "Epochs",
      "Dataset Count",
      "Population",
      "Sponsor",
      "Data Classification",
      "Country",
      "Primary Objective"
    ),
    Value = c(
      "OPEN-SDTM-001",
      "Oral Compound OS-101 vs. Placebo in Mild Essential Hypertension",
      "OS-101",
      "Mild Essential Hypertension",
      "Phase 2",
      "Randomized, double-blind, placebo-controlled, parallel-group",
      STD_VERSION,
      "2.0",
      "3.4",
      CT_VERSION,
      "OS-101 50 mg Oral Tablet QD",
      "OS-101 100 mg Oral Tablet QD",
      "Matching Placebo Oral Tablet QD",
      "Screen failures leave ARMCD, ARM, ACTARMCD, and ACTARM blank and set ARMNRS = SCREEN FAILURE",
      "Synthetic General Hospital A",
      "Synthetic Clinical Center B",
      "Synthetic Medical Institute C",
      "10 Screening (Day -14, SCREENING); 20 Baseline (Day 1, BASELINE); 30 Week 2 (Day 15, TREATMENT); 40 Week 4 (Day 29, TREATMENT); 50 End of Treatment (Day 57, TREATMENT); 60 Safety Follow-Up (Day 71, FOLLOW-UP)",
      "SCREENING; BASELINE; TREATMENT; FOLLOW-UP",
      "29",
      "Fully synthetic adult subjects; no real persons",
      "OpenSDTM Virtual Sponsor",
      "100 percent synthetic and fully de-identified",
      "CHN",
      "Evaluate oral OS-101 versus placebo on systolic blood pressure in mild essential hypertension"
    ),
    Comment = c(
      "Virtual protocol identifier.",
      "Fictional protocol title.",
      "Fictional investigational compound.",
      "Fictional indication.",
      "Virtual phase.",
      "Virtual design.",
      "Structural authority for every dataset.",
      "Stored in TS as SDTMVER.",
      "Stored in TS as SDTIGVER.",
      "Virtual demonstration terminology dated 2024-09-27.",
      "ARMCD OS101-LD.",
      "ARMCD OS101-HD.",
      "ARMCD PBO.",
      "SDTMIG 3.4 ARMNRS rule.",
      "SITEID 101.",
      "SITEID 102.",
      "SITEID 103.",
      "Six planned visits from Visit_Epoch_Map.",
      "Epoch codelist used by this study.",
      "Trial Design 5, clinical main 15, supplemental qualifiers 9.",
      "No real subject is represented.",
      "Fictional organization. No personal name.",
      "Zero real study data.",
      "ISO 3166-1 alpha-3 for the synthetic sites.",
      "Virtual primary objective."
    ),
    stringsAsFactors = FALSE
  )
}

ct_rows <- function(source_code, cn, submission, cdisc = "", note = "") {
  n <- length(submission)
  empty <- data.frame(
    Source_Code = character(),
    Source_Label_CN = character(),
    Submission_Value = character(),
    CDISC_CT_Code = character(),
    Value_Comment = character(),
    stringsAsFactors = FALSE
  )
  if (n == 0L) {
    return(empty)
  }
  if (length(source_code) != n || length(cn) != n) {
    stop("Controlled-terminology columns have different lengths.")
  }
  if (length(cdisc) == 1L) {
    cdisc <- rep(cdisc, n)
  }
  if (length(note) == 1L) {
    note <- rep(note, n)
  }
  if (length(cdisc) != n || length(note) != n) {
    stop("Controlled-terminology code or note length does not match.")
  }
  data.frame(
    Source_Code = as.character(source_code),
    Source_Label_CN = as.character(cn),
    Submission_Value = as.character(submission),
    CDISC_CT_Code = as.character(cdisc),
    Value_Comment = as.character(note),
    stringsAsFactors = FALSE
  )
}

ct_coded <- function(raw_code, cn, submission, cdisc = "", note = "") {
  n <- length(submission)
  if (length(cdisc) == 1L) {
    cdisc <- rep(cdisc, n)
  }
  if (length(note) == 1L) {
    note <- rep(note, n)
  }
  raw <- ct_rows(raw_code, cn, submission, cdisc, note)
  first <- !duplicated(submission) & !submission %in% raw_code
  id <- ct_rows(
    submission[first],
    cn[first],
    submission[first],
    cdisc[first],
    paste0("Identity map for ", submission[first], ".")
  )
  rbind(raw, id)
}

ct_catalog <- function() {
  list(
    NY = ct_coded(
      c("1", "2"), c("是", "否"), c("Y", "N"), c("C49488", "C49487"),
      c("Raw code 1 maps to Yes.", "Raw code 2 maps to No.")
    ),
    SEX = ct_coded(
      c("1", "2", "3"), c("男", "女", "未知"), c("M", "F", "U"),
      c("C20197", "C16576", "C17998"),
      c("Raw code for Male.", "Raw code for Female.", "Raw code for Unknown.")
    ),
    RACE = ct_coded(
      c("1", "2", "3", "4", "5", "6", "7"),
      c("美洲印第安人或阿拉斯加原住民", "亚洲人", "黑人或非裔美国人", "夏威夷原住民或其他太平洋岛民", "白人", "未报告", "未知"),
      c("AMERICAN INDIAN OR ALASKA NATIVE", "ASIAN", "BLACK OR AFRICAN AMERICAN", "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER", "WHITE", "NOT REPORTED", "UNKNOWN"),
      c("C41259", "C41260", "C16352", "C41219", "C41261", "C43234", "C17998"),
      "Raw race code."
    ),
    ETHNIC = ct_coded(
      c("1", "2", "3", "4"),
      c("西班牙裔或拉丁裔", "非西班牙裔或拉丁裔", "未报告", "未知"),
      c("HISPANIC OR LATINO", "NOT HISPANIC OR LATINO", "NOT REPORTED", "UNKNOWN"),
      c("C17459", "C41222", "C43234", "C17998"),
      "Raw ethnicity code."
    ),
    AGEU = ct_coded(
      c("1", "2", "3", "4"),
      c("岁", "月", "周", "天"),
      c("YEARS", "MONTHS", "WEEKS", "DAYS"),
      c("C29848", "C29846", "C29844", "C25301"),
      "Raw age unit."
    ),
    ARMNRS = ct_rows(
      c("SCREEN FAILURE", "NOT ASSIGNED", "ASSIGNED, NOT TREATED", "UNPLANNED TREATMENT"),
      c("筛选失败", "未分配", "已分配未治疗", "计划外治疗"),
      c("SCREEN FAILURE", "NOT ASSIGNED", "ASSIGNED, NOT TREATED", "UNPLANNED TREATMENT"),
      "",
      c(
        "Screen failure leaves planned and actual arm blank.",
        "Subject was not assigned to an arm.",
        "Arm was assigned but treatment did not start.",
        "Actual treatment does not match a planned arm."
      )
    ),
    EPOCH = ct_coded(
      c("1", "2", "3", "4"),
      c("筛选期", "基线期", "治疗期", "随访期"),
      c("SCREENING", "BASELINE", "TREATMENT", "FOLLOW-UP"),
      "",
      "Raw epoch code."
    ),
    SVCNTMOD = ct_coded(
      c("1", "2", "3"),
      c("现场访视", "电话访视", "视频访视"),
      c("IN PERSON", "TELEPHONE", "VIDEO"),
      "",
      c("Raw code 1 is an in-person visit.", "Raw code 2 is a telephone visit.", "Raw code 3 is a video visit.")
    ),
    AESEV = ct_coded(
      c("1", "2", "3"), c("轻度", "中度", "重度"), c("MILD", "MODERATE", "SEVERE"),
      c("C41338", "C41339", "C41340"),
      "Raw severity code."
    ),
    AEREL = ct_coded(
      c("1", "2", "3", "4", "5"),
      c("无关", "可能无关", "可能有关", "很可能有关", "有关"),
      c("NOT RELATED", "UNLIKELY RELATED", "POSSIBLY RELATED", "PROBABLY RELATED", "RELATED"),
      "",
      "Raw causality code."
    ),
    AEACN = ct_coded(
      c("1", "2", "3", "4", "5", "6", "7"),
      c("剂量未改变", "剂量降低", "剂量增加", "给药中断", "停药", "不适用", "未知"),
      c("DOSE NOT CHANGED", "DOSE REDUCED", "DOSE INCREASED", "DRUG INTERRUPTED", "DRUG WITHDRAWN", "NOT APPLICABLE", "UNKNOWN"),
      "",
      "Raw action-taken code."
    ),
    AEOUT = ct_coded(
      c("1", "2", "3", "4", "5", "6"),
      c("恢复/解决", "恢复中/解决中", "未恢复/未解决", "恢复/解决伴有后遗症", "致死", "未知"),
      c("RECOVERED/RESOLVED", "RECOVERING/RESOLVING", "NOT RECOVERED/NOT RESOLVED", "RECOVERED/RESOLVED WITH SEQUELAE", "FATAL", "UNKNOWN"),
      "",
      "Raw outcome code."
    ),
    DOSFRM = ct_coded(
      c("1", "2", "3"), c("片剂", "胶囊", "溶液"), c("TABLET", "CAPSULE", "SOLUTION"),
      c("C42998", "C25158", "C42986"),
      "Raw dose-form code."
    ),
    DOSFRQ = ct_coded(
      c("1", "2", "3", "4", "5", "6", "7", "8"),
      c("每日一次", "每日两次", "每日三次", "每日四次", "每月一次", "必要时", "一次", "未知"),
      c("QD", "BID", "TID", "QID", "QM", "PRN", "ONCE", "UNKNOWN"),
      "",
      "Raw frequency code. Study treatment uses QD."
    ),
    ROUTE = ct_coded(
      c("1", "2", "3", "4"),
      c("口服", "静脉注射", "皮下注射", "外用"),
      c("ORAL", "INTRAVENOUS", "SUBCUTANEOUS", "TOPICAL"),
      c("C38288", "C38276", "C38299", "C38304"),
      "Raw route code. Study treatment uses ORAL."
    ),
    UNIT = ct_rows(
      c("mg", "g", "mL", "kg", "cm", "mmHg", "C", "beats/min", "msec", "U/L", "mmol/L", "umol/L", "g/L", "10^9/L", "10^12/L", "kg/m2"),
      c("毫克", "克", "毫升", "千克", "厘米", "毫米汞柱", "摄氏度", "次/分", "毫秒", "单位/升", "毫摩尔/升", "微摩尔/升", "克/升", "10^9/升", "10^12/升", "千克/平方米"),
      c("mg", "g", "mL", "kg", "cm", "mmHg", "C", "beats/min", "msec", "U/L", "mmol/L", "umol/L", "g/L", "10^9/L", "10^12/L", "kg/m2"),
      "",
      "Submission value equals the collected unit code."
    ),
    DSDECOD = ct_coded(
      c("1", "2", "3", "4", "5", "6", "7", "8", "9"),
      c("完成", "不良事件", "受试者撤回", "筛选失败", "失访", "方案偏离", "医生决定", "死亡", "其他"),
      c("COMPLETED", "ADVERSE EVENT", "WITHDRAWAL BY SUBJECT", "SCREEN FAILURE", "LOST TO FOLLOW-UP", "PROTOCOL DEVIATION", "PHYSICIAN DECISION", "DEATH", "OTHER"),
      "",
      "Raw disposition code."
    ),
    DSCAT = ct_coded(
      c("1", "2", "3"),
      c("处置事件", "方案里程碑", "其他事件"),
      c("DISPOSITION EVENT", "PROTOCOL MILESTONE", "OTHER EVENT"),
      "",
      "Raw disposition category."
    ),
    IECAT = ct_coded(
      c("1", "2"), c("入选", "排除"), c("INCLUSION", "EXCLUSION"), "",
      c("Raw inclusion category.", "Raw exclusion category.")
    ),
    STAT = ct_coded("1", "未做", "NOT DONE", "", "Raw code 1 maps to NOT DONE."),
    EPOCH_PLACEHOLDER = NULL,
    LBNRIND = ct_coded(
      c("1", "2", "3", "4"),
      c("正常", "高", "低", "异常"),
      c("NORMAL", "HIGH", "LOW", "ABNORMAL"),
      "",
      "Raw reference-range indicator."
    ),
    VSPOS = ct_coded(
      c("1", "2", "3", "4"),
      c("坐位", "站位", "仰卧", "半卧位"),
      c("SITTING", "STANDING", "SUPINE", "SEMI-RECUMBENT"),
      "",
      "Raw vital-signs position."
    ),
    VSLOC = ct_coded(
      c("1", "2", "3"), c("上臂", "口腔", "桡动脉"), c("ARM", "ORAL", "RADIAL"), "",
      "Raw vital-signs location."
    ),
    PEMETHOD = ct_coded(
      c("1", "2", "3", "4"),
      c("视诊", "触诊", "叩诊", "听诊"),
      c("INSPECTION", "PALPATION", "PERCUSSION", "AUSCULTATION"),
      "",
      "Raw physical-examination method."
    ),
    EGMETHOD = ct_coded(
      c("1", "2"),
      c("标准十二导联", "持续监测"),
      c("12 LEAD STANDARD", "CONTINUOUS MONITORING"),
      "",
      "Raw ECG method."
    ),
    FINDING_INTERP = ct_coded(
      c("1", "2", "3", "4"),
      c("正常", "异常", "异常，有临床意义", "异常，无临床意义"),
      c("NORMAL", "ABNORMAL", "ABNORMAL, CLINICALLY SIGNIFICANT", "ABNORMAL, NOT CLINICALLY SIGNIFICANT"),
      "",
      "Raw finding interpretation."
    ),
    ECADJ = ct_coded(
      c("1", "2", "3", "4", "5"),
      c("不良事件", "医生决定", "受试者决定", "按计划", "其他"),
      c("ADVERSE EVENT", "PHYSICIAN DECISION", "SUBJECT DECISION", "SCHEDULED", "OTHER"),
      "",
      "Raw dose-adjustment reason."
    ),
    ENRTPT = ct_coded(
      c("1", "2", "3", "4", "5"),
      c("持续", "之前", "之后", "同时", "未知"),
      c("ONGOING", "BEFORE", "AFTER", "COINCIDENT", "UNKNOWN"),
      "",
      "Raw end-relative time point."
    ),
    ORIGIN = ct_rows(
      c("CRF", "ASSIGNED", "DERIVED", "PROTOCOL"),
      c("病例报告表", "指定", "派生", "方案"),
      c("CRF", "ASSIGNED", "DERIVED", "PROTOCOL"),
      "",
      "Origin of a supplemental qualifier value."
    )
  )
}

build_project_codelist <- function(spec) {
  catalog <- ct_catalog()
  catalog$EPOCH_PLACEHOLDER <- NULL
  referenced <- unique(spec$Codelist[nzchar(spec$Codelist)])
  unknown <- setdiff(referenced, names(catalog))
  if (length(unknown)) {
    stop("No codelist catalog for: ", paste(unknown, collapse = ", "))
  }
  rows <- list()
  for (cl in referenced) {
    values <- catalog[[cl]]
    if (any(duplicated(values$Source_Code))) {
      stop("Duplicate source code in codelist ", cl)
    }
    targets <- unique(spec[spec$Codelist == cl, c("Domain", "Variable"), drop = FALSE])
    targets <- targets[order(targets$Domain, targets$Variable), , drop = FALSE]
    for (i in seq_len(nrow(targets))) {
      rows[[length(rows) + 1L]] <- data.frame(
        Codelist = cl,
        Domain = targets$Domain[[i]],
        Variable = targets$Variable[[i]],
        Source_Code = values$Source_Code,
        Source_Label_CN = values$Source_Label_CN,
        Submission_Value = values$Submission_Value,
        CDISC_CT_Code = values$CDISC_CT_Code,
        CT_Version = CT_VERSION,
        Status = "ACTIVE",
        Comment = values$Value_Comment,
        stringsAsFactors = FALSE
      )
    }
  }
  values <- catalog[["FINDING_INTERP"]]
  for (variable in c("EGORRES", "EGSTRESC")) {
    rows[[length(rows) + 1L]] <- data.frame(
      Codelist = "FINDING_INTERP",
      Domain = "EG",
      Variable = variable,
      Source_Code = values$Source_Code,
      Source_Label_CN = values$Source_Label_CN,
      Submission_Value = values$Submission_Value,
      CDISC_CT_Code = values$CDISC_CT_Code,
      CT_Version = CT_VERSION,
      Status = "ACTIVE",
      Comment = paste0(values$Value_Comment, " Applies only when EGTESTCD is INTP."),
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

ft_row <- function(domain, code, test, cat, unit, result_type, low, high, comment) {
  data.frame(
    Domain = domain,
    Source_Code = code,
    TESTCD = code,
    TEST = test,
    CAT = cat,
    Standard_Unit = unit,
    Result_Type = result_type,
    Ref_Low = low,
    Ref_High = high,
    Status = "ACTIVE",
    Comment = comment,
    stringsAsFactors = FALSE
  )
}

build_finding_test_map <- function() {
  rows <- list(
    ft_row("LB", "RBC", "Erythrocytes", "HEMATOLOGY", "10^12/L", "Numeric", "3.8", "5.8", "Synthetic adult reference range."),
    ft_row("LB", "WBC", "Leukocytes", "HEMATOLOGY", "10^9/L", "Numeric", "3.5", "9.5", "Synthetic adult reference range."),
    ft_row("LB", "HGB", "Hemoglobin", "HEMATOLOGY", "g/L", "Numeric", "120", "160", "Synthetic adult reference range."),
    ft_row("LB", "ALT", "Alanine Aminotransferase", "CHEMISTRY", "U/L", "Numeric", "0", "40", "Synthetic adult reference range."),
    ft_row("LB", "AST", "Aspartate Aminotransferase", "CHEMISTRY", "U/L", "Numeric", "0", "40", "Synthetic adult reference range."),
    ft_row("LB", "GLUC", "Glucose", "CHEMISTRY", "mmol/L", "Numeric", "3.9", "6.1", "Fasting synthetic reference range."),
    ft_row("LB", "CREAT", "Creatinine", "CHEMISTRY", "umol/L", "Numeric", "44", "106", "Synthetic adult reference range."),
    ft_row("LB", "PH", "pH", "URINALYSIS", "", "Numeric", "4.5", "8.0", "Unitless urine pH."),
    ft_row("LB", "SPGRAV", "Specific Gravity", "URINALYSIS", "", "Numeric", "1.005", "1.030", "Unitless urine specific gravity."),
    ft_row("LB", "HCG", "Choriogonadotropin Beta", "URINALYSIS", "", "Character", "", "", "Qualitative result POSITIVE or NEGATIVE."),
    ft_row("EG", "HR", "Heart Rate", "MEASUREMENT", "beats/min", "Numeric", "60", "100", "Standard ECG heart rate."),
    ft_row("EG", "PR", "PR Interval", "INTERVAL", "msec", "Numeric", "120", "200", "Standard PR interval."),
    ft_row("EG", "QRS", "QRS Duration", "INTERVAL", "msec", "Numeric", "60", "120", "Standard QRS duration."),
    ft_row("EG", "QT", "QT Interval", "INTERVAL", "msec", "Numeric", "350", "450", "Standard QT interval."),
    ft_row("EG", "QTCF", "QTcF Interval", "INTERVAL", "msec", "Numeric", "350", "450", "Fridericia corrected QT."),
    ft_row("EG", "RR", "RR Interval", "INTERVAL", "msec", "Numeric", "600", "1200", "Standard RR interval."),
    ft_row("EG", "INTP", "Interpretation", "INTERPRETATION", "", "Character", "", "", "Uses FINDING_INTERP when a result is present."),
    ft_row("PE", "GENERAL", "General Appearance", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "HEADNECK", "Head and Neck", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "CHEST", "Chest", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "CARDIO", "Cardiovascular", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "ABDOMEN", "Abdomen", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "SKIN", "Skin", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "MUSSKE", "Musculoskeletal", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "NEURO", "Neurological", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("PE", "LYMSYS", "Lymphatic", "PHYSICAL EXAMINATION", "", "Character", "", "", "Body-system examination."),
    ft_row("VS", "SYSBP", "Systolic Blood Pressure", "VITAL SIGNS", "mmHg", "Numeric", "90", "139", "Seated synthetic reference range."),
    ft_row("VS", "DIABP", "Diastolic Blood Pressure", "VITAL SIGNS", "mmHg", "Numeric", "60", "89", "Seated synthetic reference range."),
    ft_row("VS", "PULSE", "Pulse Rate", "VITAL SIGNS", "beats/min", "Numeric", "60", "100", "Standard pulse rate."),
    ft_row("VS", "TEMP", "Temperature", "VITAL SIGNS", "C", "Numeric", "36", "37.5", "Degrees Celsius."),
    ft_row("VS", "HEIGHT", "Height", "VITAL SIGNS", "cm", "Numeric", "", "", "No abnormality range."),
    ft_row("VS", "WEIGHT", "Weight", "VITAL SIGNS", "kg", "Numeric", "", "", "No abnormality range."),
    ft_row("VS", "BMI", "Body Mass Index", "VITAL SIGNS", "kg/m2", "Numeric", "18.5", "24.9", "May be derived from HEIGHT and WEIGHT.")
  )
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

visit_row <- function(num, visit, cn, day, epoch, low, high, comment) {
  data.frame(
    VISITNUM = as.integer(num),
    VISIT = visit,
    VISIT_CN = cn,
    VISITDY = as.integer(day),
    EPOCH = epoch,
    Window_Low = as.integer(low),
    Window_High = as.integer(high),
    Status = "ACTIVE",
    Comment = comment,
    stringsAsFactors = FALSE
  )
}

build_visit_epoch_map <- function() {
  out <- rbind(
    visit_row(10, "Screening", "筛选", -14, "SCREENING", -21, -1, "Screening window around planned day -14."),
    visit_row(20, "Baseline (Day 1)", "基线（第1天）", 1, "BASELINE", 1, 1, "Baseline is Day 1 only."),
    visit_row(30, "Week 2 (Day 15)", "第2周（第15天）", 15, "TREATMENT", 12, 18, "Day 15 plus or minus 3 days."),
    visit_row(40, "Week 4 (Day 29)", "第4周（第29天）", 29, "TREATMENT", 26, 32, "Day 29 plus or minus 3 days."),
    visit_row(50, "End of Treatment (Day 57)", "治疗结束（第57天）", 57, "TREATMENT", 54, 60, "Day 57 plus or minus 3 days."),
    visit_row(60, "Safety Follow-Up (Day 71)", "安全性随访（第71天）", 71, "FOLLOW-UP", 66, 76, "Day 71 plus or minus 5 days.")
  )
  rownames(out) <- NULL
  out
}

R <- function(domain, id, type, severity, target, description) {
  fields <- c(domain, id, type, severity, target, description)
  if (any(is.na(fields) | !nzchar(fields))) {
    stop("A domain rule has a blank field.")
  }
  data.frame(
    Domain = domain,
    Rule_ID = id,
    Rule_Type = type,
    Severity = severity,
    Target_Variable = target,
    Rule_Description = description,
    Status = "ACTIVE",
    stringsAsFactors = FALSE
  )
}

build_domain_rules <- function() {
  rows <- list(
    R("ALL", "GEN-STRUCT-001", "STRUCTURE", "ERROR", "VARIABLE", "Dataset and variable names are uppercase ASCII and at most 8 characters, for SAS XPT v5."),
    R("ALL", "GEN-LABEL-001", "STRUCTURE", "ERROR", "VARIABLE_LABEL", "Dataset labels and variable labels are CDISC English and at most 40 characters."),
    R("ALL", "GEN-TYPE-001", "STRUCTURE", "ERROR", "TYPE", "Type is Char or Num. Num length is 8. Char length is a positive integer of at most 200."),
    R("ALL", "GEN-ORDER-001", "STRUCTURE", "ERROR", "ORDER", "Variable order is contiguous from 1 to N within each dataset, with no duplicate variable."),
    R("ALL", "GEN-VER-001", "GENERAL", "ERROR", "STANDARD_VERSION", "Every active row uses SDTMIG 3.4 / SDTM 2.0."),
    R("ALL", "GEN-STUDY-001", "GENERAL", "ERROR", "STUDYID", "STUDYID is the constant OPEN-SDTM-001."),
    R("ALL", "GEN-DOM-001", "GENERAL", "ERROR", "DOMAIN", "DOMAIN equals the dataset name. SUPP datasets use RDOMAIN for the parent."),
    R("ALL", "GEN-SEQ-001", "KEY", "ERROR", "SEQ", "Sequence is a positive integer, unique and contiguous within USUBJID, after a deterministic sort."),
    R("ALL", "GEN-DTC-001", "DATETIME", "ERROR", "DTC", "Date/time values are ISO 8601: YYYY, YYYY-MM, YYYY-MM-DD, or YYYY-MM-DDThh:mm with optional seconds."),
    R("ALL", "GEN-TIMEONLY-001", "DATETIME", "ERROR", "DTC", "A time with no date is rejected as DTC-TIMEONLY-001 and is never stored as a time-only value."),
    R("ALL", "GEN-DY-001", "DATETIME", "ERROR", "DY", "Study day adds 1 when the event is on or after the reference and otherwise subtracts. Partial dates stay blank. Day 0 does not exist."),
    R("ALL", "GEN-EPOCH-001", "CONTROLLED_TERMINOLOGY", "ERROR", "EPOCH", "EPOCH is SCREENING, BASELINE, TREATMENT, or FOLLOW-UP."),
    R("ALL", "GEN-CT-001", "CONTROLLED_TERMINOLOGY", "ERROR", "CODELIST", "Controlled values match Project_Codelist submission values. An unmapped raw code is CT-UNMAPPED-001."),
    R("ALL", "GEN-PLACE-001", "GENERAL", "ERROR", "VARIABLE", "Character, term, and date variables must not contain ordinal placeholders such as 19 or 53."),
    R("ALL", "GEN-ONGO-001", "LOGIC", "ERROR", "ENDTC", "An ONGOING end relative time point does not coexist with a populated end date."),
    R("DM", "DM-ARMNRS-001", "LOGIC", "ERROR", "ARMNRS", "When ARMCD, ARM, ACTARMCD, and ACTARM are all blank, ARMNRS is SCREEN FAILURE or NOT ASSIGNED."),
    R("DM", "DM-ARMNRS-002", "LOGIC", "ERROR", "ARMNRS", "When any planned or actual arm value is populated, ARMNRS is blank."),
    R("DM", "DM-SF-001", "LOGIC", "ERROR", "ARMNRS", "A screen failure uses ARMNRS SCREEN FAILURE and has no planned or actual arm."),
    R("DM", "DM-DTH-001", "LOGIC", "ERROR", "DTHFL", "DTHFL is Y if and only if DTHDTC is populated."),
    R("DM", "DM-AGE-001", "LOGIC", "ERROR", "AGEU", "AGE and AGEU are both populated or both blank, and AGEU comes from the AGEU codelist."),
    R("DM", "DM-RF-001", "DATETIME", "ERROR", "RFSTDTC", "When both dates are complete, RFSTDTC is not after RFENDTC and RFXSTDTC is not after RFXENDTC."),
    R("DM", "DM-COUNTRY-001", "GENERAL", "ERROR", "COUNTRY", "COUNTRY is the ISO 3166-1 alpha-3 code CHN for these synthetic sites."),
    R("SV", "SV-OCCUR-001", "LOGIC", "ERROR", "SVOCCUR", "A missed planned visit has SVPRESP Y, SVOCCUR N, and SVREASOC populated. Legacy SVSTAT and SVREASND are not used."),
    R("SV", "SV-OCCUR-002", "LOGIC", "ERROR", "SVSTDTC", "When SVOCCUR is Y, SVSTDTC is populated. When SVOCCUR is N, SVSTDTC and SVENDTC are blank."),
    R("SV", "SV-CNTMOD-001", "CONTROLLED_TERMINOLOGY", "ERROR", "SVCNTMOD", "SVCNTMOD is IN PERSON, TELEPHONE, or VIDEO when the visit occurred."),
    R("SV", "SV-UPDES-001", "DOMAIN", "ERROR", "SVUPDES", "An unplanned visit requires SVUPDES. Its role is Record Qualifier."),
    R("SV", "SV-ORDER-001", "DATETIME", "ERROR", "SVENDTC", "When both visit dates are complete, SVSTDTC is not after SVENDTC."),
    R("SE", "SE-ELEM-001", "LOGIC", "ERROR", "ETCD", "ETCD and its dates follow the TA and TE path for the subject actual arm."),
    R("SE", "SE-DY-001", "DATETIME", "ERROR", "SESTDY", "SESTDY and SEENDY use the study-day rule against DM.RFSTDTC."),
    R("DS", "DS-DECOD-001", "CONTROLLED_TERMINOLOGY", "ERROR", "DSDECOD", "DSDECOD and DSCAT use controlled terminology."),
    R("DS", "DS-SF-001", "CROSS_DOMAIN", "ERROR", "DSDECOD", "A screen-failure disposition agrees with DM.ARMNRS SCREEN FAILURE."),
    R("IE", "IE-CAT-001", "CONTROLLED_TERMINOLOGY", "ERROR", "IECAT", "IECAT is INCLUSION or EXCLUSION, and IETESTCD exists in TI."),
    R("IE", "IE-SF-001", "CROSS_DOMAIN", "ERROR", "IETESTCD", "Each screen-failure subject has at least one IE row for a criterion that was not met."),
    R("EC", "EC-PRESP-001", "LOGIC", "ERROR", "ECPRESP", "Protocol-specified study treatment has ECPRESP Y."),
    R("EC", "EC-OCCUR-001", "LOGIC", "ERROR", "ECOCCUR", "ECOCCUR is Y or N. A not-administered row stays in EC and does not create EX."),
    R("EC", "EC-DOSFRQ-001", "STRUCTURE", "ERROR", "ECDOSFRQ", "ECDOSFRQ is present and its role is Record Qualifier."),
    R("EC", "EC-DOSE-001", "LOGIC", "ERROR", "ECDOSE", "ECDOSE and ECDOSTXT are not both populated."),
    R("EC", "EC-FORM-001", "LOGIC", "ERROR", "ECROUTE", "Dose form and route must be compatible. TABLET with INTRAVENOUS is LOGIC-FORM-ROUTE-001."),
    R("EC", "EC-ADJ-001", "CONTROLLED_TERMINOLOGY", "ERROR", "ECADJ", "ECADJ, when populated, is in the ECADJ codelist."),
    R("EX", "EX-NOOCCUR-001", "STRUCTURE", "ERROR", "EXOCCUR", "EX does not contain EXOCCUR or EXPRESP. EX contains actual exposure only."),
    R("EX", "EX-DOSFRQ-001", "STRUCTURE", "ERROR", "EXDOSFRQ", "EXDOSFRQ is present and its role is Record Qualifier."),
    R("EX", "EC-EX-001", "EC_EX", "ERROR", "EXTRT", "Every EX row matches one EC row with ECOCCUR Y, and every such EC row has one EX row."),
    R("EX", "EC-EX-002", "EC_EX", "ERROR", "EXSTDTC", "Treatment and timing on EX equal the source EC row joined by the link identifier."),
    R("EX", "XDOM-SF-EX-001", "CROSS_DOMAIN", "ERROR", "USUBJID", "A subject with DM.ARMNRS SCREEN FAILURE has no EX row."),
    R("AE", "AE-SER-001", "LOGIC", "ERROR", "AESER", "AESER is Y when any seriousness criterion is Y, and N when seriousness was assessed and none apply."),
    R("AE", "AE-DTC-001", "DATETIME", "ERROR", "AEENDTC", "When both dates are complete, AESTDTC is not after AEENDTC."),
    R("AE", "AE-ONGO-001", "LOGIC", "ERROR", "AEENRTPT", "Ongoing events use AEENRTPT ONGOING and AEENTPT, with AEENDTC blank. AEENRF is not used."),
    R("AE", "AE-SEV-001", "CONTROLLED_TERMINOLOGY", "ERROR", "AESEV", "AESEV, AEREL, AEACN, and AEOUT use controlled terminology."),
    R("AE", "AE-TERM-001", "GENERAL", "WARNING", "AEDECOD", "AEDECOD and AEBODSYS stay blank unless a coded term was supplied. AETERM is preserved."),
    R("CM", "CM-DOSE-001", "LOGIC", "ERROR", "CMDOSE", "CMDOSE and CMDOSTXT are mutually exclusive."),
    R("CM", "CM-DOSFRQ-001", "STRUCTURE", "ERROR", "CMDOSFRQ", "CMDOSFRQ is present and its role is Record Qualifier."),
    R("CM", "CM-ONGO-001", "LOGIC", "ERROR", "CMENRTPT", "Ongoing medication uses CMENRTPT ONGOING and CMENTPT, with CMENDTC blank. CMENRF is not a variable."),
    R("CM", "CM-DTC-001", "DATETIME", "ERROR", "CMENDTC", "When both dates are complete, CMSTDTC is not after CMENDTC."),
    R("MH", "MH-ONGO-001", "LOGIC", "ERROR", "MHENRTPT", "Ongoing history uses MHENRTPT ONGOING and MHENTPT. MHENRF is not a variable."),
    R("MH", "MH-TERM-001", "GENERAL", "WARNING", "MHDECOD", "MHDECOD and MHBODSYS stay blank unless a coded term was supplied."),
    R("MH", "MH-DTC-001", "DATETIME", "ERROR", "MHENDTC", "When both dates are complete, MHSTDTC is not after MHENDTC."),
    R("SU", "SU-DUR-001", "DATETIME", "ERROR", "SUDUR", "SUDUR is an ISO 8601 duration. SUDURU is not a variable."),
    R("SU", "SU-ONGO-001", "LOGIC", "ERROR", "SUENRTPT", "Ongoing substance use uses SUENRTPT ONGOING and SUENTPT. SUENRF is not a variable."),
    R("SU", "SU-OCCUR-001", "LOGIC", "ERROR", "SUOCCUR", "When SUOCCUR is N, amount, duration, and dates are blank."),
    R("VS", "VS-LOBX-001", "STRUCTURE", "ERROR", "VSLOBXFL", "VS uses VSLOBXFL and does not contain VSBLFL."),
    R("VS", "VS-STAT-001", "LOGIC", "ERROR", "VSSTAT", "VSSTAT NOT DONE implies the result variables are blank and VSREASND is populated."),
    R("VS", "VS-TEST-001", "CONTROLLED_TERMINOLOGY", "ERROR", "VSTESTCD", "VSTESTCD, VSTEST, VSCAT, and the standard unit come from Finding_Test_Map."),
    R("VS", "VS-POS-001", "CONTROLLED_TERMINOLOGY", "ERROR", "VSPOS", "VSPOS and VSLOC use controlled terminology when populated."),
    R("EG", "EG-LOBX-001", "STRUCTURE", "ERROR", "EGLOBXFL", "EG uses EGLOBXFL and does not contain EGBLFL or EGCLSIG."),
    R("EG", "EG-ALL-001", "LOGIC", "ERROR", "EGTESTCD", "A page that was not done is one EGALL row with EGSTAT NOT DONE and EGREASND, without per-test placeholders."),
    R("EG", "EG-STAT-001", "LOGIC", "ERROR", "EGSTAT", "NOT DONE does not coexist with a result."),
    R("EG", "EG-TEST-001", "CONTROLLED_TERMINOLOGY", "ERROR", "EGTESTCD", "Measured ECG tests are HR, PR, QRS, QT, QTCF, RR, and INTP from Finding_Test_Map."),
    R("EG", "EG-CLSIG-001", "SUPP", "ERROR", "EGCLSIG", "Clinical significance is SUPPEG QNAM EGCLSIG, not an EG variable."),
    R("LB", "LB-LOBX-001", "STRUCTURE", "ERROR", "LBLOBXFL", "LB uses LBLOBXFL and does not contain LBBLFL or LBCLSIG."),
    R("LB", "LB-STAT-001", "LOGIC", "ERROR", "LBSTAT", "NOT DONE implies original and standard results are blank and LBREASND is populated."),
    R("LB", "LB-NR-001", "LOGIC", "WARNING", "LBNRIND", "LBNRIND agrees with the numeric result versus LBSTNRLO and LBSTNRHI when all three are present."),
    R("LB", "LB-TEST-001", "CONTROLLED_TERMINOLOGY", "ERROR", "LBTESTCD", "The ten laboratory tests come from Finding_Test_Map."),
    R("LB", "LB-CLSIG-001", "SUPP", "ERROR", "LBCLSIG", "Clinical significance is SUPPLB QNAM LBCLSIG, not an LB variable."),
    R("LB", "LB-DTC-001", "DATETIME", "ERROR", "LBDTC", "A collection time without a collection date is DTC-TIMEONLY-001."),
    R("PE", "PE-LOBX-001", "STRUCTURE", "ERROR", "PELOBXFL", "PE uses PELOBXFL and does not contain PEBLFL, PECLSIG, or PECOMM."),
    R("PE", "PE-ALL-001", "LOGIC", "ERROR", "PETESTCD", "A page that was not done is one PEALL row with PESTAT NOT DONE and PEREASND."),
    R("PE", "PE-CLSIG-001", "SUPP", "ERROR", "PECLSIG", "Clinical significance is SUPPPE QNAM PECLSIG. PESTRESC NORMAL must not pair with QVAL Y."),
    R("PE", "PE-TEST-001", "CONTROLLED_TERMINOLOGY", "ERROR", "PETESTCD", "Body-system tests come from Finding_Test_Map."),
    R("PE", "PE-METH-001", "CONTROLLED_TERMINOLOGY", "ERROR", "PEMETHOD", "PEMETHOD uses the PEMETHOD codelist when populated."),
    R("SUPP", "SUPP-STRUCT-001", "SUPP", "ERROR", "QNAM", "Each SUPP dataset has the ten standard variables in model order."),
    R("SUPP", "SUPP-QNAM-001", "SUPP", "ERROR", "QNAM", "QNAM is limited to SUPP_Definitions, is at most 8 characters, and QLABEL is at most 40 characters."),
    R("SUPP", "SUPP-QVAL-001", "SUPP", "ERROR", "QVAL", "QVAL is never blank, a single dot, or a copy of a standard parent variable."),
    R("SUPP", "SUPP-KEY-001", "SUPP", "ERROR", "IDVAR", "IDVAR and IDVARVAL point at an existing parent record. An unmatched key is SUPP-ORPHAN-001."),
    R("SUPP", "SUPP-DUP-001", "SUPP", "ERROR", "QNAM", "The key STUDYID, RDOMAIN, USUBJID, IDVAR, IDVARVAL, QNAM is unique."),
    R("SUPP", "SUPP-PARENT-001", "SUPP", "ERROR", "RDOMAIN", "RDOMAIN is the parent domain and that parent dataset exists."),
    R("SUPP", "SUPP-BUILD-001", "SUPP", "ERROR", "IDVARVAL", "SUPP is built only after the parent sequence is final."),
    R("ALL", "XDOM-RFX-001", "CROSS_DOMAIN", "ERROR", "RFXSTDTC", "DM.RFXSTDTC and DM.RFXENDTC equal the first and last EX dates for a treated subject and are blank when the subject has no EX."),
    R("ALL", "XDOM-RFIC-001", "CROSS_DOMAIN", "ERROR", "RFICDTC", "An AE before DM.RFICDTC must be represented as history or flagged. No result date is after DTHDTC."),
    R("ALL", "XDOM-SV-001", "CROSS_DOMAIN", "ERROR", "SVSTDTC", "An occurred visit falls in the Visit_Epoch_Map window or is described with SVUPDES."),
    R("TA", "TD-ARM-001", "DOMAIN", "ERROR", "ARMCD", "TA contains OS101-LD, OS101-HD, and PBO, and element order matches TE."),
    R("TS", "TD-VER-001", "DOMAIN", "ERROR", "TSPARMCD", "TS includes SDTMVER 2.0 and SDTIGVER 3.4."),
    R("SUPPDM", "SUPPDM-ETHN-001", "SUPP", "ERROR", "ETHNGRP", "ETHNGRP is allowed only in SUPPDM."),
    R("SUPPDM", "SUPPDM-EDU-001", "SUPP", "ERROR", "EDULVL", "EDULVL is allowed only in SUPPDM."),
    R("SUPPEC", "SUPPEC-REAS-001", "SUPP", "ERROR", "ECREASND", "When ECOCCUR is N, the reason is SUPPEC QNAM ECREASND after ECSEQ is final."),
    R("SUPPEX", "SUPPEX-LOT-001", "SUPP", "ERROR", "EXLOT", "The lot of an actual exposure is SUPPEX QNAM EXLOT."),
    R("SUPPAE", "SUPPAE-DIS-001", "SUPP", "ERROR", "AEDIS", "AEDIS records that the adverse event caused discontinuation and is not a parent AE variable."),
    R("SUPPCM", "SUPPCM-REL-001", "SUPP", "ERROR", "CMRELAE", "CMRELAE records a relationship to an adverse event and is not a parent CM variable."),
    R("SUPPMH", "SUPPMH-NOTE-001", "SUPP", "ERROR", "MHNOTE", "MHNOTE is a supplemental note and is not a parent MH variable."),
    R("SUPPEG", "SUPPEG-CLSIG-001", "SUPP", "ERROR", "EGCLSIG", "EGCLSIG is allowed only in SUPPEG."),
    R("SUPPLB", "SUPPLB-CLSIG-001", "SUPP", "ERROR", "LBCLSIG", "LBCLSIG is allowed only in SUPPLB."),
    R("SUPPPE", "SUPPPE-CLSIG-001", "SUPP", "ERROR", "PECLSIG", "PECLSIG is allowed only in SUPPPE."),
    R("SUPPPE", "SUPPPE-COMM-001", "SUPP", "ERROR", "PECOMM", "PECOMM is allowed only in SUPPPE.")
  )
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

supp_row <- function(parent, qnam, qlabel, src_var, qeval, comment) {
  data.frame(
    RDOMAIN = parent,
    QNAM = qnam,
    QLABEL = qlabel,
    Source_Dataset = paste0("RAW_", parent),
    Source_Variable = src_var,
    QORIG = "CRF",
    QEVAL = qeval,
    Status = "ACTIVE",
    Comment = comment,
    stringsAsFactors = FALSE
  )
}

build_supp_definitions <- function() {
  out <- rbind(
    supp_row("DM", "ETHNGRP", "Ethnic Group", "ETHNGRP", "", "Non-standard ethnic grouping collected on the demographics page."),
    supp_row("DM", "EDULVL", "Education Level", "EDULVL", "", "Highest education level collected on the demographics page."),
    supp_row("EC", "ECREASND", "Reason Not Administered", "ECREASND", "", "Reason a pre-specified dose was not administered. Used when ECOCCUR is N."),
    supp_row("EX", "EXLOT", "Lot Number", "LOT", "", "Lot number of the actual exposure, taken from the collected administration."),
    supp_row("AE", "AEDIS", "AE Caused Discontinuation", "AEDIS", "INVESTIGATOR", "Indicates that the adverse event caused study discontinuation."),
    supp_row("CM", "CMRELAE", "Related to Adverse Event", "CMRELAE", "INVESTIGATOR", "Indicates that the medication was taken for an adverse event."),
    supp_row("MH", "MHNOTE", "Medical History Note", "MHNOTE", "", "Free-text note that is not part of the medical-history parent domain."),
    supp_row("EG", "EGCLSIG", "Clinical Significance", "EGCLSIG", "INVESTIGATOR", "ECG clinical significance. Not a variable on EG."),
    supp_row("LB", "LBCLSIG", "Clinical Significance", "LBCLSIG", "INVESTIGATOR", "Laboratory clinical significance. Not a variable on LB."),
    supp_row("PE", "PECLSIG", "Clinical Significance", "PECLSIG", "INVESTIGATOR", "Physical-examination clinical significance. Not a variable on PE."),
    supp_row("PE", "PECOMM", "Physical Exam Comment", "PECOMM", "INVESTIGATOR", "Investigator comment for a physical-examination finding.")
  )
  rownames(out) <- NULL
  out
}

assert_codelist <- function(spec, codelist) {
  problems <- character(0)
  add <- function(msg) {
    problems <<- c(problems, msg)
  }
  required_names <- c(
    "NY", "SEX", "RACE", "ETHNIC", "AESEV", "AEREL", "AEACN", "AEOUT", "DOSFRM", "DOSFRQ",
    "ROUTE", "UNIT", "DSDECOD", "DSCAT", "IECAT", "STAT", "EPOCH", "LBNRIND", "VSPOS", "VSLOC",
    "PEMETHOD", "EGMETHOD", "FINDING_INTERP", "ECADJ", "ARMNRS", "SVCNTMOD", "AGEU", "ORIGIN", "ENRTPT"
  )
  if (any(!required_names %in% codelist$Codelist)) {
    add(paste("Missing codelist:", paste(setdiff(required_names, codelist$Codelist), collapse = ", ")))
  }
  referenced <- unique(spec$Codelist[nzchar(spec$Codelist)])
  if (any(!referenced %in% codelist$Codelist)) {
    add(paste("Master_Spec codelist is not defined:", paste(setdiff(referenced, codelist$Codelist), collapse = ", ")))
  }
  if (any(codelist$Status != "ACTIVE")) {
    add("A codelist row is not ACTIVE.")
  }
  need <- c("Codelist", "Domain", "Variable", "Source_Code", "Source_Label_CN", "Submission_Value", "CT_Version", "Status", "Comment")
  for (col in need) {
    if (any(is.na(codelist[[col]]) | !nzchar(as.character(codelist[[col]])))) {
      add(paste("Blank codelist field:", col))
    }
  }
  sv <- codelist[codelist$Codelist == "SVCNTMOD" & codelist$Source_Code %in% c("1", "2", "3"), , drop = FALSE]
  expected <- c("1" = "IN PERSON", "2" = "TELEPHONE", "3" = "VIDEO")
  for (code in names(expected)) {
    got <- unique(sv$Submission_Value[sv$Source_Code == code])
    if (!identical(got, expected[[code]])) {
      add(paste("SVCNTMOD source", code, "does not map to", expected[[code]]))
    }
  }
  arms <- unique(codelist$Submission_Value[codelist$Codelist == "ARMNRS"])
  if (any(!c("SCREEN FAILURE", "NOT ASSIGNED") %in% arms)) {
    add("ARMNRS is missing SCREEN FAILURE or NOT ASSIGNED.")
  }
  if (length(problems)) {
    stop(paste(c("Codelist failed validation:", problems), collapse = "\n"))
  }
  invisible(codelist)
}

assert_finding_tests <- function(tests) {
  expect <- list(
    LB = c("RBC", "WBC", "HGB", "ALT", "AST", "GLUC", "CREAT", "PH", "SPGRAV", "HCG"),
    EG = c("HR", "PR", "QRS", "QT", "QTCF", "RR", "INTP"),
    PE = c("GENERAL", "HEADNECK", "CHEST", "CARDIO", "ABDOMEN", "SKIN", "MUSSKE", "NEURO", "LYMSYS"),
    VS = c("SYSBP", "DIABP", "PULSE", "TEMP", "HEIGHT", "WEIGHT", "BMI")
  )
  for (domain in names(expect)) {
    got <- tests$TESTCD[tests$Domain == domain]
    if (!identical(got, expect[[domain]])) {
      stop("Finding_Test_Map tests for ", domain, " are not the required list.")
    }
  }
  if (any(tests$Status != "ACTIVE")) {
    stop("A finding-test row is not ACTIVE.")
  }
  if (any(!tests$Result_Type %in% c("Numeric", "Character"))) {
    stop("Result_Type must be Numeric or Character.")
  }
  if (any(nchar(tests$TESTCD) > 8L | nchar(tests$TEST) > 40L)) {
    stop("A test code or test name exceeds its length limit.")
  }
  invisible(tests)
}

assert_visits <- function(visits) {
  if (!identical(as.integer(visits$VISITNUM), c(10L, 20L, 30L, 40L, 50L, 60L))) {
    stop("Visit_Epoch_Map does not contain the six planned visits.")
  }
  if (!identical(visits$EPOCH, c("SCREENING", "BASELINE", "TREATMENT", "TREATMENT", "TREATMENT", "FOLLOW-UP"))) {
    stop("Visit epochs do not match the virtual protocol.")
  }
  if (!identical(as.integer(visits$VISITDY), c(-14L, 1L, 15L, 29L, 57L, 71L))) {
    stop("Planned visit days do not match the virtual protocol.")
  }
  if (any(visits$Status != "ACTIVE" | !nzchar(visits$VISIT) | !nzchar(visits$VISIT_CN))) {
    stop("A visit row is incomplete.")
  }
  invisible(visits)
}

assert_rules <- function(rules) {
  if (any(duplicated(rules$Rule_ID))) {
    stop("Domain rule identifiers are not unique.")
  }
  if (any(!rules$Severity %in% c("ERROR", "WARNING") | rules$Status != "ACTIVE")) {
    stop("A domain rule has an invalid severity or status.")
  }
  if (any(!nzchar(rules$Rule_Description))) {
    stop("A domain rule has a blank description.")
  }
  invisible(rules)
}

assert_supp <- function(supp) {
  if (any(nchar(supp$QNAM) > 8L | nchar(supp$QLABEL) > 40L)) {
    stop("A supplemental qualifier name or label exceeds its limit.")
  }
  if (any(duplicated(paste(supp$RDOMAIN, supp$QNAM)))) {
    stop("Supplemental qualifier names are duplicated within a parent.")
  }
  expected <- c(
    "DM|ETHNGRP", "DM|EDULVL", "EC|ECREASND", "EX|EXLOT", "AE|AEDIS", "CM|CMRELAE",
    "MH|MHNOTE", "EG|EGCLSIG", "LB|LBCLSIG", "PE|PECLSIG", "PE|PECOMM"
  )
  got <- paste(supp$RDOMAIN, supp$QNAM, sep = "|")
  if (!identical(got, expected)) {
    stop("SUPP_Definitions does not match the required qualifier list.")
  }
  if (any(supp$Status != "ACTIVE" | !nzchar(supp$QORIG) | !nzchar(supp$Comment))) {
    stop("A supplemental definition is incomplete.")
  }
  invisible(supp)
}

build_all_virtual_metadata <- function(root = get_project_root()) {
  log_msg("INFO", "M1", "Building virtual SDTMIG 3.4 / SDTM 2.0 metadata")
  meta <- ensure_dir(file.path(root, "metadata"))
  spec <- build_master_spec()
  summary_df <- build_dataset_summary(spec)
  overview <- build_study_overview()
  codelist <- build_project_codelist(spec)
  tests <- build_finding_test_map()
  visits <- build_visit_epoch_map()
  rules <- build_domain_rules()
  supp <- build_supp_definitions()
  assert_codelist(spec, codelist)
  assert_finding_tests(tests)
  assert_visits(visits)
  assert_rules(rules)
  assert_supp(supp)

  paths <- c(
    Virtual_SDTM_Spec = file.path(meta, "Virtual_SDTM_Spec.xlsx"),
    Project_Codelist = file.path(meta, "Project_Codelist.xlsx"),
    Finding_Test_Map = file.path(meta, "Finding_Test_Map.xlsx"),
    Visit_Epoch_Map = file.path(meta, "Visit_Epoch_Map.xlsx"),
    Domain_Rules = file.path(meta, "Domain_Rules.xlsx")
  )
  write_clean_xlsx(
    list(
      Study_Overview = overview,
      Dataset_Summary = summary_df,
      Master_Spec = spec
    ),
    paths[["Virtual_SDTM_Spec"]]
  )
  write_clean_xlsx(list(Codelist = codelist), paths[["Project_Codelist"]])
  write_clean_xlsx(list(Finding_Test_Map = tests), paths[["Finding_Test_Map"]])
  write_clean_xlsx(list(Visit_Epoch_Map = visits), paths[["Visit_Epoch_Map"]])
  write_clean_xlsx(
    list(Domain_Rules = rules, SUPP_Definitions = supp),
    paths[["Domain_Rules"]]
  )

  log_msg("INFO", "M1", paste("Study_Overview rows:", nrow(overview)))
  log_msg("INFO", "M1", paste("Dataset_Summary rows:", nrow(summary_df)))
  log_msg("INFO", "M1", paste("Master_Spec rows:", nrow(spec), "datasets:", length(unique(spec$Dataset))))
  log_msg("INFO", "M1", paste("Codelist rows:", nrow(codelist)))
  log_msg("INFO", "M1", paste("Finding_Test_Map rows:", nrow(tests)))
  log_msg("INFO", "M1", paste("Visit_Epoch_Map rows:", nrow(visits)))
  log_msg("INFO", "M1", paste("Domain_Rules rows:", nrow(rules), "SUPP_Definitions rows:", nrow(supp)))
  invisible(paths)
}

if (sys.nframe() == 0L) {
  build_all_virtual_metadata()
}
