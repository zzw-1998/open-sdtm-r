# DM, SV, SE, and SUPPDM for SDTMIG 3.4.

if (!exists("load_virtual_metadata", mode = "function")) {
  source(file.path(get_project_root(), "R", "03_common_sdtm_framework.R"), encoding = "UTF-8")
}

exposure_bounds <- function(ec, usubjid) {
  occur <- blank_chr(ec$ECOCCUR) %in% c("1", "Y")
  start <- apply_iso(
    ec$ECSTDTC, ec$ECSTTM, "EC", "ECSTDTC",
    make_usubjid(ec$STUDYID, ec$SITEID, ec$SUBJID),
    record_key(ec$ECSPID),
    new_issue_log()
  )
  end <- apply_iso(
    ec$ECENDTC, ec$ECENTM, "EC", "ECENDTC",
    make_usubjid(ec$STUDYID, ec$SITEID, ec$SUBJID),
    record_key(ec$ECSPID),
    new_issue_log()
  )
  # Reference dates use the same ISO values that EC will submit. Issues for
  # time-only values are logged once when EC itself is converted.
  subj <- make_usubjid(ec$STUDYID, ec$SITEID, ec$SUBJID)
  start_y <- start
  end_y <- end
  start_y[!occur] <- ""
  end_y[!occur] <- ""
  end_y[!nzchar(end_y)] <- start_y[!nzchar(end_y)]
  list(
    rfxst = dtc_by_subject(subj, start_y, min_dtc),
    rfxen = dtc_by_subject(subj, end_y, max_dtc)
  )
}

participation_end <- function(raw) {
  pieces <- list()
  sv <- raw$SV_raw
  sv_id <- make_usubjid(sv$STUDYID, sv$SITEID, sv$SUBJID)
  sv_start <- apply_iso(sv$SVSTDTC, sv$SVSTTM, "SV", "SVSTDTC", sv_id, sv_id, new_issue_log())
  sv_end <- apply_iso(sv$SVENDTC, sv$SVENTM, "SV", "SVENDTC", sv_id, sv_id, new_issue_log())
  sv_when <- ifelse(nzchar(sv_end), sv_end, sv_start)
  pieces[[1L]] <- data.frame(USUBJID = sv_id, DTC = sv_when, stringsAsFactors = FALSE)

  ds <- raw$DS_raw
  ds_id <- make_usubjid(ds$STUDYID, ds$SITEID, ds$SUBJID)
  pieces[[2L]] <- data.frame(
    USUBJID = ds_id,
    DTC = apply_iso(ds$DSSTDTC, NULL, "DS", "DSSTDTC", ds_id, ds_id, new_issue_log()),
    stringsAsFactors = FALSE
  )

  ec <- raw$EC_raw
  ec_id <- make_usubjid(ec$STUDYID, ec$SITEID, ec$SUBJID)
  ec_start <- apply_iso(ec$ECSTDTC, ec$ECSTTM, "EC", "ECSTDTC", ec_id, ec_id, new_issue_log())
  ec_end <- apply_iso(ec$ECENDTC, ec$ECENTM, "EC", "ECENDTC", ec_id, ec_id, new_issue_log())
  pieces[[3L]] <- data.frame(
    USUBJID = ec_id,
    DTC = ifelse(nzchar(ec_end), ec_end, ec_start),
    stringsAsFactors = FALSE
  )
  all_rows <- do.call(rbind, pieces)
  dtc_by_subject(all_rows$USUBJID, all_rows$DTC, max_dtc)
}

lookup_named <- function(map, ids) {
  out <- unname(map[blank_chr(ids)])
  out[is.na(out)] <- ""
  out
}

convert_dm <- function(meta, raw, issues) {
  dm <- raw$DM_raw
  n <- nrow(dm)
  usubjid <- make_usubjid(dm$STUDYID, dm$SITEID, dm$SUBJID)
  key <- record_key(usubjid, "DM")
  screen_fail <- toupper(blank_chr(dm$SUBJSTA)) == "SCREEN FAILURE"
  bounds <- exposure_bounds(raw$EC_raw, usubjid)
  rfpend <- participation_end(raw)
  rfxst <- lookup_named(bounds$rfxst, usubjid)
  rfxen <- lookup_named(bounds$rfxen, usubjid)
  rfpendtc <- lookup_named(rfpend, usubjid)
  rficdtc <- apply_iso(dm$RFICDAT, dm$RFICTIM, "DM", "RFICDTC", usubjid, key, issues)
  # Treated subjects use first exposure. Untreated subjects who are not screen
  # failures keep informed consent. Screen failures have no reference start.
  has_dose <- nzchar(rfxst)
  rfstdtc <- ifelse(has_dose, rfxst, rficdtc)
  rfstdtc[screen_fail] <- ""
  rfendtc <- ifelse(has_dose, rfxen, rfpendtc)
  brth <- apply_iso(dm$BRTHDTC, NULL, "DM", "BRTHDTC", usubjid, key, issues)
  age <- completed_age(brth, rfstdtc)
  age_missing <- is.na(age)
  if (any(age_missing)) {
    fallback <- suppressWarnings(as.numeric(blank_chr(dm$AGE)))
    age[age_missing] <- fallback[age_missing]
  }
  ageu <- apply_codelist(dm$AGEU, "DM", "AGEU", meta, usubjid, key, issues)
  ageu[is.na(age)] <- ""
  sex <- apply_codelist(dm$SEX, "DM", "SEX", meta, usubjid, key, issues)
  race <- apply_codelist(dm$RACE, "DM", "RACE", meta, usubjid, key, issues)
  ethnic <- apply_codelist(dm$ETHNIC, "DM", "ETHNIC", meta, usubjid, key, issues)
  arms <- arm_catalog(meta)
  armcd <- blank_chr(dm$ARMCD)
  arm <- blank_chr(dm$ARM)
  known <- match(armcd, arms$ARMCD)
  arm[!is.na(known)] <- arms$ARM[known[!is.na(known)]]
  actarmcd <- ifelse(has_dose & !screen_fail, armcd, "")
  actarm <- ifelse(nzchar(actarmcd), arm, "")
  armcd[screen_fail] <- ""
  arm[screen_fail] <- ""
  actarmcd[screen_fail] <- ""
  actarm[screen_fail] <- ""
  armnrs <- ifelse(screen_fail, "SCREEN FAILURE", "")
  armnrs[!screen_fail & !nzchar(armcd) & !nzchar(actarmcd)] <- "NOT ASSIGNED"
  dthdtc <- apply_iso(dm$DTHDTC, NULL, "DM", "DTHDTC", usubjid, key, issues)
  dmdtc <- apply_iso(dm$DMDTC, NULL, "DM", "DMDTC", usubjid, key, issues)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("DM", n),
    USUBJID = usubjid,
    SUBJID = blank_chr(dm$SUBJID),
    RFSTDTC = rfstdtc,
    RFENDTC = rfendtc,
    RFXSTDTC = rfxst,
    RFXENDTC = rfxen,
    RFICDTC = rficdtc,
    RFPENDTC = rfpendtc,
    DTHDTC = dthdtc,
    DTHFL = ifelse(nzchar(dthdtc), "Y", ""),
    SITEID = blank_chr(dm$SITEID),
    BRTHDTC = brth,
    AGE = age,
    AGEU = ageu,
    SEX = sex,
    RACE = race,
    ETHNIC = ethnic,
    ARMCD = armcd,
    ARM = arm,
    ACTARMCD = actarmcd,
    ACTARM = actarm,
    ARMNRS = armnrs,
    ACTARMUD = rep("", n),
    COUNTRY = ifelse(nzchar(blank_chr(dm$COUNTRY)), blank_chr(dm$COUNTRY), "CHN"),
    DMDTC = dmdtc
  ))
  out$DMDY <- apply_study_day(out$DMDTC, out$USUBJID, out)
  out <- out[c_locale_order(out, "USUBJID"), , drop = FALSE]
  rownames(out) <- NULL

  supp <- data.frame(
    USUBJID = rep(usubjid, 2L),
    IDVARVAL = "",
    QNAM = rep(c("ETHNGRP", "EDULVL"), each = n),
    QVAL = c(blank_chr(dm$ETHNGRP), blank_chr(dm$EDULVL)),
    stringsAsFactors = FALSE
  )
  suppdm <- build_supp_dataset(out, "DM", "", supp, meta)
  list(DM = out, SUPPDM = suppdm)
}

convert_sv <- function(meta, raw, dm_df, issues) {
  sv <- raw$SV_raw
  n <- nrow(sv)
  usubjid <- make_usubjid(sv$STUDYID, sv$SITEID, sv$SUBJID)
  key <- record_key(usubjid, sv$VISITNUM, sv$RECREP)
  occur <- apply_codelist(sv$SVOCCUR, "SV", "SVOCCUR", meta, usubjid, key, issues)
  presp <- apply_codelist(sv$SVPRESP, "SV", "SVPRESP", meta, usubjid, key, issues)
  contact <- apply_codelist(sv$SVCNTMOD, "SV", "SVCNTMOD", meta, usubjid, key, issues)
  visit <- annotate_visit(sv$VISITNUM, meta)
  planned <- !is.na(visit$VISITNUM) & nzchar(visit$VISIT)
  presp[planned] <- "Y"
  stdtc <- apply_iso(sv$SVSTDTC, sv$SVSTTM, "SV", "SVSTDTC", usubjid, key, issues)
  endtc <- apply_iso(sv$SVENDTC, sv$SVENTM, "SV", "SVENDTC", usubjid, key, issues)
  missed <- occur == "N"
  stdtc[missed] <- ""
  endtc[missed] <- ""
  contact[missed] <- ""
  reason <- blank_chr(sv$SVREASOC)
  reason[!missed] <- ""
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("SV", n),
    USUBJID = usubjid,
    VISITNUM = visit$VISITNUM,
    VISIT = ifelse(nzchar(visit$VISIT), visit$VISIT, blank_chr(sv$VISIT)),
    VISITDY = visit$VISITDY,
    TAETORD = visit$TAETORD,
    EPOCH = visit$EPOCH,
    SVPRESP = presp,
    SVOCCUR = occur,
    SVREASOC = reason,
    SVCNTMOD = contact,
    SVSTDTC = stdtc,
    SVENDTC = endtc,
    SVUPDES = blank_chr(sv$SVUPDES)
  ))
  out$SVSTDY <- apply_study_day(out$SVSTDTC, out$USUBJID, dm_df)
  out$SVENDY <- apply_study_day(out$SVENDTC, out$USUBJID, dm_df)
  assign_deterministic_seq(out, "SVSEQ", c("VISITNUM", "SVSTDTC"))
}

convert_se <- function(meta, raw, dm_df, issues) {
  se <- raw$SE_raw
  n <- nrow(se)
  usubjid <- make_usubjid(se$STUDYID, se$SITEID, se$SUBJID)
  key <- record_key(usubjid, se$ETCD, se$TAETORD)
  epoch <- apply_codelist(se$EPOCH, "SE", "EPOCH", meta, usubjid, key, issues)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("SE", n),
    USUBJID = usubjid,
    ETCD = blank_chr(se$ETCD),
    ELEMENT = blank_chr(se$ELEMENT),
    SESTDTC = apply_iso(se$SESTDTC, NULL, "SE", "SESTDTC", usubjid, key, issues),
    SEENDTC = apply_iso(se$SEENDTC, NULL, "SE", "SEENDTC", usubjid, key, issues),
    TAETORD = suppressWarnings(as.numeric(blank_chr(se$TAETORD))),
    EPOCH = epoch,
    SEUPDES = rep("", n)
  ))
  out$SESTDY <- apply_study_day(out$SESTDTC, out$USUBJID, dm_df)
  out$SEENDY <- apply_study_day(out$SEENDTC, out$USUBJID, dm_df)
  assign_deterministic_seq(out, "SESEQ", c("TAETORD", "SESTDTC"))
}

convert_dm_sv_se <- function(meta, raw, issues) {
  dm_bundle <- convert_dm(meta, raw, issues)
  dm_df <- dm_bundle$DM
  list(
    DM = dm_df,
    SUPPDM = dm_bundle$SUPPDM,
    SV = convert_sv(meta, raw, dm_df, issues),
    SE = convert_se(meta, raw, dm_df, issues)
  )
}
