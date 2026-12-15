# DS and IE. Verbatim disposition text is preserved for QC.

if (!exists("load_virtual_metadata", mode = "function")) {
  source(file.path(get_project_root(), "R", "03_common_sdtm_framework.R"), encoding = "UTF-8")
}

convert_ds <- function(meta, raw, dm_df, issues) {
  ds <- raw$DS_raw
  n <- nrow(ds)
  usubjid <- make_usubjid(ds$STUDYID, ds$SITEID, ds$SUBJID)
  key <- record_key(usubjid, ds$VISITNUM, ds$RECREP, ds$DSSCAT)
  visit <- annotate_visit(ds$VISITNUM, meta)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("DS", n),
    USUBJID = usubjid,
    DSTERM = blank_chr(ds$DSTERM),
    DSDECOD = apply_codelist(ds$DSDECOD, "DS", "DSDECOD", meta, usubjid, key, issues),
    DSCAT = apply_codelist(ds$DSCAT, "DS", "DSCAT", meta, usubjid, key, issues),
    DSSCAT = blank_chr(ds$DSSCAT),
    EPOCH = visit$EPOCH,
    DSSTDTC = apply_iso(ds$DSSTDTC, NULL, "DS", "DSSTDTC", usubjid, key, issues)
  ))
  out$DSSTDY <- apply_study_day(out$DSSTDTC, out$USUBJID, dm_df)
  assign_deterministic_seq(out, "DSSEQ", c("DSCAT", "DSDECOD", "DSSTDTC"))
}

convert_ie <- function(meta, raw, dm_df, ti_df, issues) {
  ie <- raw$IE_raw
  n <- nrow(ie)
  if (!n) {
    return(enforce_master_spec(data.frame(), "IE", meta))
  }
  usubjid <- make_usubjid(ie$STUDYID, ie$SITEID, ie$SUBJID)
  key <- record_key(usubjid, ie$IETESTCD)
  visit <- annotate_visit(ie$VISITNUM, meta)
  code <- blank_chr(ie$IETESTCD)
  ti_hit <- match(code, ti_df$IETESTCD)
  test <- ifelse(is.na(ti_hit), "", blank_chr(ti_df$IETEST)[ti_hit])
  scat <- ifelse(is.na(ti_hit), "", blank_chr(ti_df$IESCAT)[ti_hit])
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("IE", n),
    USUBJID = usubjid,
    IESPID = blank_chr(ie$IESPID),
    IETESTCD = code,
    IETEST = test,
    IECAT = apply_codelist(ie$IECAT, "IE", "IECAT", meta, usubjid, key, issues),
    IESCAT = scat,
    IEORRES = blank_chr(ie$IEORRES),
    IESTRESC = apply_codelist(ie$IEORRES, "IE", "IESTRESC", meta, usubjid, key, issues),
    VISITNUM = visit$VISITNUM,
    VISIT = ifelse(nzchar(visit$VISIT), visit$VISIT, blank_chr(ie$VISIT)),
    EPOCH = visit$EPOCH,
    IEDTC = apply_iso(ie$IEDTC, NULL, "IE", "IEDTC", usubjid, key, issues)
  ))
  out$IEDY <- apply_study_day(out$IEDTC, out$USUBJID, dm_df)
  assign_deterministic_seq(out, "IESEQ", c("IECAT", "IETESTCD"))
}

convert_ds_ie <- function(meta, raw, dm_df, ti_df, issues) {
  list(
    DS = convert_ds(meta, raw, dm_df, issues),
    IE = convert_ie(meta, raw, dm_df, ti_df, issues)
  )
}
