# Trial Design datasets TA, TE, TV, TI, and TS for OPEN-SDTM-001.

if (!exists("load_virtual_metadata", mode = "function")) {
  source(file.path(get_project_root(), "R", "03_common_sdtm_framework.R"), encoding = "UTF-8")
}

protocol_elements <- function() {
  data.frame(
    TAETORD = c(1, 2, 3, 4),
    ETCD = c("SCREEN", "BASE", "TREAT", "FU"),
    ELEMENT = c("Screening", "Baseline", "Treatment", "Follow-up"),
    EPOCH = c("SCREENING", "BASELINE", "TREATMENT", "FOLLOW-UP"),
    TEDUR = c("P14D", "P1D", "P56D", "P14D"),
    TESTRL = c(
      "Element starts at informed consent.",
      "Element starts at Day 1 randomization.",
      "Element starts at the first study treatment dose.",
      "Element starts the day after the last study treatment dose."
    ),
    TEENRL = c(
      "Element ends at randomization or at screen failure.",
      "Element ends at the first study treatment dose.",
      "Element ends at the last study treatment dose.",
      "Element ends at the safety follow-up or early discontinuation."
    ),
    stringsAsFactors = FALSE
  )
}

trial_criteria <- function() {
  data.frame(
    IETESTCD = c("INCL01", "INCL02", "INCL03", "EXCL01", "EXCL02", "EXCL03"),
    IETEST = c(
      "Age 18 to 75 years at the time of informed consent.",
      "Mild essential hypertension confirmed at screening.",
      "Able and willing to provide written informed consent.",
      "Secondary, malignant, or unstable hypertension.",
      "Known hypersensitivity to OS-101 or placebo excipients.",
      "Pregnancy, lactation, or a positive pregnancy test."
    ),
    IECAT = c("INCLUSION", "INCLUSION", "INCLUSION", "EXCLUSION", "EXCLUSION", "EXCLUSION"),
    IESCAT = c("AGE", "DISEASE", "CONSENT", "DISEASE", "MEDICAL", "LABORATORY"),
    TIRL = c(
      "Age is derived from the date of birth and the consent date.",
      "Mean seated systolic blood pressure is 140 to 159 mmHg at screening.",
      "A signed consent form is on file before any study procedure.",
      "History of secondary or malignant hypertension is exclusionary.",
      "Any prior hypersensitivity to the investigational product is exclusionary.",
      "A positive pregnancy test at screening is exclusionary."
    ),
    stringsAsFactors = FALSE
  )
}

trial_summary_rows <- function(meta) {
  data.frame(
    TSPARMCD = c(
      "ADDON", "AGEMAX", "AGEMIN", "DOSFRQ", "INDIC", "INTMODEL", "LENGTH",
      "PLANSUB", "RANDOM", "ROUTE", "SDTIGVER", "SDTMVER", "SEXPOP", "SSTDTC",
      "STYPE", "TBLIND", "TCNTRL", "TITLE", "TPHASE", "TRT"
    ),
    TSPARM = c(
      "Added on to Existing Treatments",
      "Planned Maximum Age of Subjects",
      "Planned Minimum Age of Subjects",
      "Dosing Frequency",
      "Trial Indication",
      "Intervention Model",
      "Trial Length",
      "Planned Number of Subjects",
      "Trial is Randomized",
      "Route of Administration",
      "SDTM IG Version",
      "SDTM Version",
      "Sex of Participants",
      "Study Start Date",
      "Study Type",
      "Trial Blinding Schema",
      "Control Type",
      "Trial Title",
      "Trial Phase Classification",
      "Investigational Therapy or Treatment"
    ),
    TSVAL = c(
      "N",
      "P75Y",
      "P18Y",
      "QD",
      overview_value(meta, "Indication"),
      "PARALLEL",
      "P85D",
      "24",
      "Y",
      "ORAL",
      "3.4",
      "2.0",
      "BOTH",
      "2026-01-06",
      "INTERVENTIONAL",
      "DOUBLE BLIND",
      "PLACEBO",
      overview_value(meta, "Study Title"),
      overview_value(meta, "Phase"),
      overview_value(meta, "Compound")
    ),
    stringsAsFactors = FALSE
  )
}

convert_td <- function(meta, raw = NULL, issues = NULL) {
  arms <- arm_catalog(meta)
  elements <- protocol_elements()
  studyid <- rep(STUDY_ID_VALUE, nrow(arms) * nrow(elements))
  arm_i <- rep(seq_len(nrow(arms)), each = nrow(elements))
  el_i <- rep(seq_len(nrow(elements)), times = nrow(arms))
  trans <- ifelse(
    elements$ETCD[el_i] == "SCREEN",
    "Randomized subjects move to OS101-LD, OS101-HD, or PBO. Screen failures do not enter BASE.",
    ""
  )
  ta <- as_sdtm_df(list(
    STUDYID = studyid,
    DOMAIN = rep("TA", length(studyid)),
    ARMCD = arms$ARMCD[arm_i],
    ARM = arms$ARM[arm_i],
    TAETORD = elements$TAETORD[el_i],
    ETCD = elements$ETCD[el_i],
    ELEMENT = elements$ELEMENT[el_i],
    TABRANCH = rep("", length(studyid)),
    TATRANS = trans,
    EPOCH = elements$EPOCH[el_i]
  ))
  ord <- c_locale_order(ta, c("ARMCD", "TAETORD"))
  ta <- ta[ord, , drop = FALSE]
  rownames(ta) <- NULL

  te <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, nrow(elements)),
    DOMAIN = rep("TE", nrow(elements)),
    ETCD = elements$ETCD,
    ELEMENT = elements$ELEMENT,
    TESTRL = elements$TESTRL,
    TEENRL = elements$TEENRL,
    TEDUR = elements$TEDUR
  ))

  visits <- meta$visit_epoch_map
  visits <- visits[order(visits$VISITNUM), , drop = FALSE]
  n_tv <- nrow(arms) * nrow(visits)
  arm_j <- rep(seq_len(nrow(arms)), each = nrow(visits))
  vis_j <- rep(seq_len(nrow(visits)), times = nrow(arms))
  window <- paste0(
    "The visit starts on arrival inside the planned window from day ",
    visits$Window_Low[vis_j], " to day ", visits$Window_High[vis_j], "."
  )
  tv <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n_tv),
    DOMAIN = rep("TV", n_tv),
    VISITNUM = visits$VISITNUM[vis_j],
    VISIT = visits$VISIT[vis_j],
    VISITDY = visits$VISITDY[vis_j],
    ARMCD = arms$ARMCD[arm_j],
    ARM = arms$ARM[arm_j],
    TVSTRL = window,
    TVENRL = rep(
      "The visit ends when that visit's assessments are completed or the window closes.",
      n_tv
    )
  ))
  tv <- tv[c_locale_order(tv, c("ARMCD", "VISITNUM")), , drop = FALSE]
  rownames(tv) <- NULL

  crit <- trial_criteria()
  ti <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, nrow(crit)),
    DOMAIN = rep("TI", nrow(crit)),
    IETESTCD = crit$IETESTCD,
    IETEST = crit$IETEST,
    IECAT = crit$IECAT,
    IESCAT = crit$IESCAT,
    TIRL = crit$TIRL,
    TIVERS = rep("1.0", nrow(crit))
  ))

  ts_rows <- trial_summary_rows(meta)
  if (any(nchar(ts_rows$TSPARM) > 40L)) {
    stop("A trial-summary parameter name exceeds 40 characters.")
  }
  if (!"2.0" %in% ts_rows$TSVAL[ts_rows$TSPARMCD == "SDTMVER"] ||
      !"3.4" %in% ts_rows$TSVAL[ts_rows$TSPARMCD == "SDTIGVER"]) {
    stop("TS must contain SDTMVER 2.0 and SDTIGVER 3.4.")
  }
  ts <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, nrow(ts_rows)),
    DOMAIN = rep("TS", nrow(ts_rows)),
    TSSEQ = rep(1, nrow(ts_rows)),
    TSGRPID = rep("", nrow(ts_rows)),
    TSPARMCD = ts_rows$TSPARMCD,
    TSPARM = ts_rows$TSPARM,
    TSVAL = ts_rows$TSVAL,
    TSVALNF = rep("", nrow(ts_rows)),
    TSVALCD = rep("", nrow(ts_rows)),
    TSVCDREF = rep("", nrow(ts_rows)),
    TSVCDVER = rep("", nrow(ts_rows))
  ))
  ts <- ts[c_locale_order(ts, c("TSPARMCD", "TSSEQ")), , drop = FALSE]
  rownames(ts) <- NULL

  list(TA = ta, TE = te, TV = tv, TI = ti, TS = ts)
}
