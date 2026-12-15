# EC retains every collected administration. EX keeps ECOCCUR == Y only.

if (!exists("load_virtual_metadata", mode = "function")) {
  source(file.path(get_project_root(), "R", "03_common_sdtm_framework.R"), encoding = "UTF-8")
}

convert_ec_ex <- function(meta, raw, dm_df, issues) {
  ec <- raw$EC_raw
  n <- nrow(ec)
  usubjid <- make_usubjid(ec$STUDYID, ec$SITEID, ec$SUBJID)
  key <- record_key(usubjid, ec$ECSPID, ec$VISITNUM)
  visit <- annotate_visit(ec$VISITNUM, meta)
  dose <- suppressWarnings(as.numeric(blank_chr(ec$ECDOSE)))
  dostxt <- blank_chr(ec$ECDOSTXT)
  both <- !is.na(dose) & nzchar(dostxt)
  if (any(both)) {
    log_msg(
      "WARN", "EC",
      "ECDOSE and ECDOSTXT are both populated. Both values are retained for QC."
    )
  }
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("EC", n),
    USUBJID = usubjid,
    ECGRPID = blank_chr(ec$ECGRPID),
    ECSPID = blank_chr(ec$ECSPID),
    ECLNKID = blank_chr(ec$ECLNKID),
    ECTRT = blank_chr(ec$ECTRT),
    ECCAT = blank_chr(ec$ECCAT),
    ECPRESP = apply_codelist(ec$ECPRESP, "EC", "ECPRESP", meta, usubjid, key, issues),
    ECOCCUR = apply_codelist(ec$ECOCCUR, "EC", "ECOCCUR", meta, usubjid, key, issues),
    ECDOSE = dose,
    ECDOSTXT = dostxt,
    ECDOSU = apply_codelist(ec$ECDOSU, "EC", "ECDOSU", meta, usubjid, key, issues),
    ECDOSFRM = apply_codelist(ec$ECDOSFRM, "EC", "ECDOSFRM", meta, usubjid, key, issues),
    ECDOSFRQ = apply_codelist(ec$ECDOSFRQ, "EC", "ECDOSFRQ", meta, usubjid, key, issues),
    ECROUTE = apply_codelist(ec$ECROUTE, "EC", "ECROUTE", meta, usubjid, key, issues),
    ECADJ = apply_codelist(ec$ECADJ, "EC", "ECADJ", meta, usubjid, key, issues),
    EPOCH = visit$EPOCH,
    ECSTDTC = apply_iso(ec$ECSTDTC, ec$ECSTTM, "EC", "ECSTDTC", usubjid, key, issues),
    ECENDTC = apply_iso(ec$ECENDTC, ec$ECENTM, "EC", "ECENDTC", usubjid, key, issues),
    VISITNUM = visit$VISITNUM,
    VISIT = ifelse(nzchar(visit$VISIT), visit$VISIT, blank_chr(ec$VISIT)),
    .REASON = blank_chr(ec$ECREASND),
    .LOT = blank_chr(ec$LOT)
  ))
  out$ECSTDY <- apply_study_day(out$ECSTDTC, out$USUBJID, dm_df)
  out$ECENDY <- apply_study_day(out$ECENDTC, out$USUBJID, dm_df)
  out <- assign_deterministic_seq(out, "ECSEQ", c("ECSTDTC", "ECTRT", "VISITNUM"))

  not_given <- out$ECOCCUR == "N" & nzchar(out$.REASON)
  suppec <- build_supp_dataset(
    out,
    "EC",
    "ECSEQ",
    data.frame(
      USUBJID = out$USUBJID[not_given],
      IDVARVAL = seq_id_text(out$ECSEQ[not_given]),
      QNAM = "ECREASND",
      QVAL = out$.REASON[not_given],
      stringsAsFactors = FALSE
    ),
    meta
  )

  given <- out$ECOCCUR == "Y"
  ex <- as_sdtm_df(list(
    STUDYID = out$STUDYID[given],
    DOMAIN = rep("EX", sum(given)),
    USUBJID = out$USUBJID[given],
    EXGRPID = out$ECGRPID[given],
    EXSPID = out$ECSPID[given],
    EXLNKID = out$ECLNKID[given],
    EXTRT = out$ECTRT[given],
    EXCAT = out$ECCAT[given],
    EXDOSE = out$ECDOSE[given],
    EXDOSTXT = out$ECDOSTXT[given],
    EXDOSU = out$ECDOSU[given],
    EXDOSFRM = out$ECDOSFRM[given],
    EXDOSFRQ = out$ECDOSFRQ[given],
    EXROUTE = out$ECROUTE[given],
    EPOCH = out$EPOCH[given],
    EXSTDTC = out$ECSTDTC[given],
    EXENDTC = out$ECENDTC[given],
    EXSTDY = out$ECSTDY[given],
    EXENDY = out$ECENDY[given],
    VISITNUM = out$VISITNUM[given],
    VISIT = out$VISIT[given],
    .LOT = out$.LOT[given]
  ))
  ex <- assign_deterministic_seq(ex, "EXSEQ", c("EXSTDTC", "EXTRT", "VISITNUM"))
  suppex <- build_supp_dataset(
    ex,
    "EX",
    "EXSEQ",
    data.frame(
      USUBJID = ex$USUBJID,
      IDVARVAL = seq_id_text(ex$EXSEQ),
      QNAM = "EXLOT",
      QVAL = ex$.LOT,
      stringsAsFactors = FALSE
    ),
    meta
  )
  out$.REASON <- NULL
  out$.LOT <- NULL
  ex$.LOT <- NULL
  list(EC = out, EX = ex, SUPPEC = suppec, SUPPEX = suppex)
}
