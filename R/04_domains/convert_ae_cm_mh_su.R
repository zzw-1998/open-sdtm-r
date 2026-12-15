# AE, CM, MH, SU and their supplemental qualifiers.
# Verbatim terms are preserved. MedDRA coded fields stay blank unless the source supplies them.
# Ongoing status and an end date are both retained when the raw row contains both.

if (!exists("load_virtual_metadata", mode = "function")) {
  source(file.path(get_project_root(), "R", "03_common_sdtm_framework.R"), encoding = "UTF-8")
}

note_ongoing_conflict <- function(issues, domain, variable, usubjid, record_key, end_dtc, enrtpt) {
  hit <- enrtpt == "ONGOING" & nzchar(end_dtc)
  if (!any(hit)) {
    return(invisible(issues))
  }
  log_msg(
    "WARN", domain,
    paste("Ongoing status and an end date are both populated on", sum(hit), "row(s). Both are retained for QC.")
  )
  flag_contradiction(
    issues,
    "TIME-ONGO-END-001",
    domain,
    variable,
    usubjid[hit],
    record_key[hit],
    end_dtc[hit],
    "ONGOING is populated together with an end date. Both values are retained."
  )
}

append_suppae_orphan <- function(supp, orphan, meta) {
  supp <- enforce_master_spec(supp, "SUPPAE", meta)
  if (is.null(orphan) || !nrow(orphan)) {
    return(supp)
  }
  extra_cols <- lapply(names(supp), function(col) {
    if (col %in% names(orphan)) blank_chr(orphan[[col]]) else rep("", nrow(orphan))
  })
  extra <- as.data.frame(stats::setNames(extra_cols, names(supp)), stringsAsFactors = FALSE)
  base_cols <- lapply(supp, blank_chr)
  base <- as.data.frame(stats::setNames(base_cols, names(supp)), stringsAsFactors = FALSE)
  out <- rbind(base, extra)
  rownames(out) <- NULL
  out
}

convert_ae <- function(meta, raw, dm_df, issues) {
  ae <- raw$AE_raw
  n <- nrow(ae)
  usubjid <- make_usubjid(ae$STUDYID, ae$SITEID, ae$SUBJID)
  key <- record_key(usubjid, ae$AESPID)
  visit <- annotate_visit(ae$VISITNUM, meta)
  endtc <- apply_iso(ae$AEENDTC, ae$AEENTM, "AE", "AEENDTC", usubjid, key, issues)
  enrtpt <- apply_codelist(ae$AEENRTPT, "AE", "AEENRTPT", meta, usubjid, key, issues)
  entpt <- blank_chr(ae$AEENTPT)
  entpt[!nzchar(enrtpt)] <- ""
  note_ongoing_conflict(issues, "AE", "AEENDTC", usubjid, key, endtc, enrtpt)
  ny <- function(values, variable) {
    apply_codelist(values, "AE", variable, meta, usubjid, key, issues)
  }
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("AE", n),
    USUBJID = usubjid,
    AESPID = blank_chr(ae$AESPID),
    AETERM = blank_chr(ae$AETERM),
    AEDECOD = blank_chr(ae$AEDECOD),
    AEBODSYS = blank_chr(ae$AEBODSYS),
    AESEV = apply_codelist(ae$AESEV, "AE", "AESEV", meta, usubjid, key, issues),
    AESER = ny(ae$AESER, "AESER"),
    AEACN = apply_codelist(ae$AEACN, "AE", "AEACN", meta, usubjid, key, issues),
    AEREL = apply_codelist(ae$AEREL, "AE", "AEREL", meta, usubjid, key, issues),
    AEOUT = apply_codelist(ae$AEOUT, "AE", "AEOUT", meta, usubjid, key, issues),
    AESCONG = ny(ae$AESCONG, "AESCONG"),
    AESDISAB = ny(ae$AESDISAB, "AESDISAB"),
    AESDTH = ny(ae$AESDTH, "AESDTH"),
    AESHOSP = ny(ae$AESHOSP, "AESHOSP"),
    AESLIFE = ny(ae$AESLIFE, "AESLIFE"),
    AESMIE = ny(ae$AESMIE, "AESMIE"),
    AECONTRT = ny(ae$AECONTRT, "AECONTRT"),
    EPOCH = visit$EPOCH,
    AESTDTC = apply_iso(ae$AESTDTC, ae$AESTTM, "AE", "AESTDTC", usubjid, key, issues),
    AEENDTC = endtc,
    AEENRTPT = enrtpt,
    AEENTPT = entpt,
    AEDIS_SRC = map_named_codelist(ae$AEDIS, "NY", "SUPPAE", "AEDIS", meta, usubjid, key, issues)
  ))
  out$AESTDY <- apply_study_day(out$AESTDTC, out$USUBJID, dm_df)
  out$AEENDY <- apply_study_day(out$AEENDTC, out$USUBJID, dm_df)
  out <- assign_deterministic_seq(out, "AESEQ", c("AESTDTC", "AETERM"))
  suppae <- build_supp_dataset(
    out, "AE", "AESEQ",
    data.frame(
      USUBJID = out$USUBJID,
      IDVARVAL = seq_id_text(out$AESEQ),
      QNAM = "AEDIS",
      QVAL = out$AEDIS_SRC,
      stringsAsFactors = FALSE
    ),
    meta
  )
  out$AEDIS_SRC <- NULL
  suppae <- append_suppae_orphan(suppae, raw$SUPPAE_orphan_stress, meta)
  list(AE = out, SUPPAE = suppae)
}

convert_cm <- function(meta, raw, dm_df, issues) {
  cm <- raw$CM_raw
  n <- nrow(cm)
  usubjid <- make_usubjid(cm$STUDYID, cm$SITEID, cm$SUBJID)
  key <- record_key(usubjid, cm$CMSPID)
  visit <- annotate_visit(cm$VISITNUM, meta)
  dose <- suppressWarnings(as.numeric(blank_chr(cm$CMDOSE)))
  dostxt <- blank_chr(cm$CMDOSTXT)
  both <- !is.na(dose) & nzchar(dostxt)
  if (any(both)) {
    log_msg("WARN", "CM", "CMDOSE and CMDOSTXT are both populated. Both values are retained for QC.")
    flag_contradiction(
      issues, "LOGIC-DOSE-001", "CM", "CMDOSE", usubjid[both], key[both],
      paste(blank_chr(cm$CMDOSE[both]), dostxt[both], sep = "|"),
      "Numeric dose and dose text are both populated. Both values are retained."
    )
  }
  endtc <- apply_iso(cm$CMENDTC, NULL, "CM", "CMENDTC", usubjid, key, issues)
  enrtpt <- apply_codelist(cm$CMENRTPT, "CM", "CMENRTPT", meta, usubjid, key, issues)
  entpt <- blank_chr(cm$CMENTPT)
  entpt[!nzchar(enrtpt)] <- ""
  note_ongoing_conflict(issues, "CM", "CMENDTC", usubjid, key, endtc, enrtpt)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("CM", n),
    USUBJID = usubjid,
    CMSPID = blank_chr(cm$CMSPID),
    CMTRT = blank_chr(cm$CMTRT),
    CMDECOD = blank_chr(cm$CMDECOD),
    CMCAT = blank_chr(cm$CMCAT),
    CMINDC = blank_chr(cm$CMINDC),
    CMDOSE = dose,
    CMDOSTXT = dostxt,
    CMDOSU = apply_codelist(cm$CMDOSU, "CM", "CMDOSU", meta, usubjid, key, issues),
    CMDOSFRM = apply_codelist(cm$CMDOSFRM, "CM", "CMDOSFRM", meta, usubjid, key, issues),
    CMDOSFRQ = apply_codelist(cm$CMDOSFRQ, "CM", "CMDOSFRQ", meta, usubjid, key, issues),
    CMROUTE = apply_codelist(cm$CMROUTE, "CM", "CMROUTE", meta, usubjid, key, issues),
    EPOCH = visit$EPOCH,
    CMSTDTC = apply_iso(cm$CMSTDTC, NULL, "CM", "CMSTDTC", usubjid, key, issues),
    CMENDTC = endtc,
    CMENRTPT = enrtpt,
    CMENTPT = entpt,
    CMRELAE_SRC = map_named_codelist(cm$CMRELAE, "NY", "SUPPCM", "CMRELAE", meta, usubjid, key, issues)
  ))
  out$CMSTDY <- apply_study_day(out$CMSTDTC, out$USUBJID, dm_df)
  out$CMENDY <- apply_study_day(out$CMENDTC, out$USUBJID, dm_df)
  out <- assign_deterministic_seq(out, "CMSEQ", c("CMSTDTC", "CMTRT"))
  suppcm <- build_supp_dataset(
    out, "CM", "CMSEQ",
    data.frame(
      USUBJID = out$USUBJID,
      IDVARVAL = seq_id_text(out$CMSEQ),
      QNAM = "CMRELAE",
      QVAL = out$CMRELAE_SRC,
      stringsAsFactors = FALSE
    ),
    meta
  )
  out$CMRELAE_SRC <- NULL
  list(CM = out, SUPPCM = suppcm)
}

convert_mh <- function(meta, raw, dm_df, issues) {
  mh <- raw$MH_raw
  n <- nrow(mh)
  usubjid <- make_usubjid(mh$STUDYID, mh$SITEID, mh$SUBJID)
  key <- record_key(usubjid, mh$VISITNUM, mh$RECREP, mh$MHTERM)
  visit <- annotate_visit(mh$VISITNUM, meta)
  endtc <- apply_iso(mh$MHENDTC, NULL, "MH", "MHENDTC", usubjid, key, issues)
  enrtpt <- apply_codelist(mh$MHENRTPT, "MH", "MHENRTPT", meta, usubjid, key, issues)
  entpt <- blank_chr(mh$MHENTPT)
  entpt[!nzchar(enrtpt)] <- ""
  note_ongoing_conflict(issues, "MH", "MHENDTC", usubjid, key, endtc, enrtpt)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("MH", n),
    USUBJID = usubjid,
    MHTERM = blank_chr(mh$MHTERM),
    MHDECOD = blank_chr(mh$MHDECOD),
    MHCAT = blank_chr(mh$MHCAT),
    MHBODSYS = blank_chr(mh$MHBODSYS),
    EPOCH = visit$EPOCH,
    MHSTDTC = apply_iso(mh$MHSTDTC, NULL, "MH", "MHSTDTC", usubjid, key, issues),
    MHENDTC = endtc,
    MHENRTPT = enrtpt,
    MHENTPT = entpt,
    MHNOTE_SRC = blank_chr(mh$MHNOTE)
  ))
  out$MHSTDY <- apply_study_day(out$MHSTDTC, out$USUBJID, dm_df)
  out$MHENDY <- apply_study_day(out$MHENDTC, out$USUBJID, dm_df)
  out <- assign_deterministic_seq(out, "MHSEQ", c("MHSTDTC", "MHTERM"))
  suppmh <- build_supp_dataset(
    out, "MH", "MHSEQ",
    data.frame(
      USUBJID = out$USUBJID,
      IDVARVAL = seq_id_text(out$MHSEQ),
      QNAM = "MHNOTE",
      QVAL = out$MHNOTE_SRC,
      stringsAsFactors = FALSE
    ),
    meta
  )
  out$MHNOTE_SRC <- NULL
  list(MH = out, SUPPMH = suppmh)
}

convert_su <- function(meta, raw, dm_df, issues) {
  su <- raw$SU_raw
  n <- nrow(su)
  usubjid <- make_usubjid(su$STUDYID, su$SITEID, su$SUBJID)
  key <- record_key(usubjid, su$SUSPID)
  visit <- annotate_visit(su$VISITNUM, meta)
  occur <- apply_codelist(su$SUOCCUR, "SU", "SUOCCUR", meta, usubjid, key, issues)
  endtc <- apply_iso(su$SUENDTC, NULL, "SU", "SUENDTC", usubjid, key, issues)
  stdtc <- apply_iso(su$SUSTDTC, NULL, "SU", "SUSTDTC", usubjid, key, issues)
  enrtpt <- apply_codelist(su$SUENRTPT, "SU", "SUENRTPT", meta, usubjid, key, issues)
  entpt <- blank_chr(su$SUENTPT)
  entpt[!nzchar(enrtpt)] <- ""
  active <- occur != "N"
  note_ongoing_conflict(issues, "SU", "SUENDTC", usubjid[active], key[active], endtc[active], enrtpt[active])
  dostxt <- blank_chr(su$SUDOSTXT)
  dur <- iso_duration_years(su$SUDUR)
  absent <- occur == "N"
  dostxt[absent] <- ""
  dur[absent] <- ""
  stdtc[absent] <- ""
  endtc[absent] <- ""
  enrtpt[absent] <- ""
  entpt[absent] <- ""
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("SU", n),
    USUBJID = usubjid,
    SUSPID = blank_chr(su$SUSPID),
    SUTRT = blank_chr(su$SUTRT),
    SUDECOD = blank_chr(su$SUDECOD),
    SUCAT = blank_chr(su$SUCAT),
    SUPRESP = apply_codelist(su$SUPRESP, "SU", "SUPRESP", meta, usubjid, key, issues),
    SUOCCUR = occur,
    SUDOSTXT = dostxt,
    SUDUR = dur,
    EPOCH = visit$EPOCH,
    SUSTDTC = stdtc,
    SUENDTC = endtc,
    SUENRTPT = enrtpt,
    SUENTPT = entpt
  ))
  out$SUSTDY <- apply_study_day(out$SUSTDTC, out$USUBJID, dm_df)
  out$SUENDY <- apply_study_day(out$SUENDTC, out$USUBJID, dm_df)
  assign_deterministic_seq(out, "SUSEQ", c("SUSTDTC", "SUTRT"))
}

convert_ae_cm_mh_su <- function(meta, raw, dm_df, issues) {
  ae <- convert_ae(meta, raw, dm_df, issues)
  cm <- convert_cm(meta, raw, dm_df, issues)
  mh <- convert_mh(meta, raw, dm_df, issues)
  c(
    ae, cm, mh,
    list(SU = convert_su(meta, raw, dm_df, issues))
  )
}
