# VS, EG, LB, and PE. Clinical significance is routed to SUPPxx after --SEQ is final.
# Page-level not-done assessments collapse to EGALL or PEALL.
# A not-done row that also has a result keeps both values.

if (!exists("load_virtual_metadata", mode = "function")) {
  source(file.path(get_project_root(), "R", "03_common_sdtm_framework.R"), encoding = "UTF-8")
}

collapse_not_done_pages <- function(df, stat_col, result_col, reason_col) {
  stat_v <- toupper(blank_chr(df[[stat_col]]))
  res_v <- blank_chr(df[[result_col]])
  nd_empty <- stat_v %in% c("1", "NOT DONE") & !nzchar(res_v)
  grp <- paste(blank_chr(df$USUBJID), blank_chr(df$VISITNUM), sep = "\r")
  page <- tapply(nd_empty, grp, all)
  page_names <- names(page)[!is.na(page) & page]
  df$PAGE_ND <- rep("", nrow(df))
  if (!length(page_names)) {
    return(df)
  }
  kept <- df[!grp %in% page_names, , drop = FALSE]
  collapsed <- lapply(page_names, function(gname) {
    ix <- which(grp == gname)
    row <- df[ix[[1L]], , drop = FALSE]
    row[[result_col]] <- ""
    row[[stat_col]] <- "1"
    reasons <- blank_chr(df[[reason_col]][ix])
    reasons <- reasons[nzchar(reasons)]
    row[[reason_col]] <- if (length(reasons)) reasons[[1L]] else ""
    row$PAGE_ND <- "Y"
    row
  })
  out <- rbind(kept, do.call(rbind, collapsed))
  rownames(out) <- NULL
  out
}

standard_results <- function(orres, quantitative) {
  orres <- blank_chr(orres)
  parsed <- numeric_or_blank(orres)
  use_num <- quantitative & parsed$numeric
  list(
    orres = orres,
    stresc = ifelse(use_num, parsed$stresc, orres),
    stresn = ifelse(use_num, parsed$stresn, NA_real_)
  )
}

convert_vs <- function(meta, raw, dm_df, issues) {
  vs <- raw$VS_raw
  vs$USUBJID <- make_usubjid(vs$STUDYID, vs$SITEID, vs$SUBJID)
  n0 <- nrow(vs)
  key <- record_key(vs$USUBJID, vs$VISITNUM, vs$VSTESTCD, vs$RECREP)
  tests <- lookup_tests(vs$VSTESTCD, "VS", meta)
  unknown <- !tests$FOUND & nzchar(blank_chr(vs$VSTESTCD))
  if (any(unknown)) {
    flag_contradiction(
      issues, "CT-UNMAPPED-001", "VS", "VSTESTCD", vs$USUBJID[unknown], key[unknown],
      blank_chr(vs$VSTESTCD[unknown]),
      "Vital-signs test code is not in Finding_Test_Map."
    )
  }
  visit <- annotate_visit(vs$VISITNUM, meta)
  results <- standard_results(vs$VSORRES, tests$RESULT_TYPE == "Numeric")
  stat <- apply_codelist(vs$VSSTAT, "VS", "VSSTAT", meta, vs$USUBJID, key, issues)
  empty_nd <- stat == "NOT DONE" & !nzchar(results$orres)
  results$stresc[empty_nd] <- ""
  results$stresn[empty_nd] <- NA_real_
  orresu <- apply_codelist(vs$VSORRESU, "VS", "VSORRESU", meta, vs$USUBJID, key, issues)
  orresu[!nzchar(results$orres)] <- ""
  stresu <- ifelse(!is.na(results$stresn) & nzchar(tests$UNIT), tests$UNIT, "")
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n0),
    DOMAIN = rep("VS", n0),
    USUBJID = vs$USUBJID,
    VSTESTCD = tests$TESTCD,
    VSTEST = tests$TEST,
    VSCAT = tests$CAT,
    VSORRES = results$orres,
    VSORRESU = orresu,
    VSSTRESC = results$stresc,
    VSSTRESN = results$stresn,
    VSSTRESU = stresu,
    VSSTAT = stat,
    VSREASND = blank_chr(vs$VSREASND),
    VSPOS = apply_codelist(vs$VSPOS, "VS", "VSPOS", meta, vs$USUBJID, key, issues),
    VSLOC = apply_codelist(vs$VSLOC, "VS", "VSLOC", meta, vs$USUBJID, key, issues),
    VISITNUM = visit$VISITNUM,
    VISIT = ifelse(nzchar(visit$VISIT), visit$VISIT, blank_chr(vs$VISIT)),
    EPOCH = visit$EPOCH,
    VSDTC = apply_iso(vs$VSDTC, vs$VSTM, "VS", "VSDTC", vs$USUBJID, key, issues)
  ))
  out$VSDY <- apply_study_day(out$VSDTC, out$USUBJID, dm_df)
  out <- derive_lobxfl(out, "VSDTC", dm_df, "VSTESTCD", "VSORRES", "VSSTAT", "VSLOBXFL")
  assign_deterministic_seq(out, "VSSEQ", c("VISITNUM", "VSTESTCD", "VSDTC"))
}

convert_eg <- function(meta, raw, dm_df, issues) {
  eg <- raw$EG_raw
  eg$USUBJID <- make_usubjid(eg$STUDYID, eg$SITEID, eg$SUBJID)
  eg <- collapse_not_done_pages(eg, "EGSTAT", "EGORRES", "EGREASND")
  n <- nrow(eg)
  key <- record_key(eg$USUBJID, eg$VISITNUM, eg$EGTESTCD, eg$RECREP, eg$PAGE_ND)
  page <- eg$PAGE_ND == "Y"
  codes <- blank_chr(eg$EGTESTCD)
  codes[page] <- "EGALL"
  tests <- lookup_tests(ifelse(page, "", codes), "EG", meta)
  tests$TESTCD[page] <- "EGALL"
  tests$TEST[page] <- "ECG"
  tests$CAT[page] <- ""
  tests$RESULT_TYPE[page] <- "Character"
  tests$UNIT[page] <- ""
  unknown <- !page & !tests$FOUND & nzchar(codes)
  if (any(unknown)) {
    flag_contradiction(
      issues, "CT-UNMAPPED-001", "EG", "EGTESTCD", eg$USUBJID[unknown], key[unknown],
      codes[unknown], "ECG test code is not in Finding_Test_Map."
    )
  }
  quantitative <- !page & tests$RESULT_TYPE == "Numeric"
  results <- standard_results(eg$EGORRES, quantitative)
  interp <- !page & tests$TESTCD == "INTP" & nzchar(results$orres)
  if (any(interp)) {
    results$stresc[interp] <- apply_codelist(
      results$orres[interp], "EG", "EGSTRESC", meta,
      eg$USUBJID[interp], key[interp], issues
    )
    results$stresn[interp] <- NA_real_
  }
  stat <- apply_codelist(eg$EGSTAT, "EG", "EGSTAT", meta, eg$USUBJID, key, issues)
  empty_nd <- stat == "NOT DONE" & !nzchar(results$orres)
  results$orres[empty_nd] <- ""
  results$stresc[empty_nd] <- ""
  results$stresn[empty_nd] <- NA_real_
  orresu <- apply_codelist(eg$EGORRESU, "EG", "EGORRESU", meta, eg$USUBJID, key, issues)
  orresu[!nzchar(results$orres)] <- ""
  stresu <- ifelse(!is.na(results$stresn) & nzchar(tests$UNIT), tests$UNIT, "")
  visit <- annotate_visit(eg$VISITNUM, meta)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("EG", n),
    USUBJID = eg$USUBJID,
    EGTESTCD = tests$TESTCD,
    EGTEST = tests$TEST,
    EGCAT = tests$CAT,
    EGORRES = results$orres,
    EGORRESU = orresu,
    EGSTRESC = results$stresc,
    EGSTRESN = results$stresn,
    EGSTRESU = stresu,
    EGSTAT = stat,
    EGREASND = blank_chr(eg$EGREASND),
    EGMETHOD = apply_codelist(eg$EGMETHOD, "EG", "EGMETHOD", meta, eg$USUBJID, key, issues),
    VISITNUM = visit$VISITNUM,
    VISIT = ifelse(nzchar(visit$VISIT), visit$VISIT, blank_chr(eg$VISIT)),
    EPOCH = visit$EPOCH,
    EGDTC = apply_iso(eg$EGDTC, eg$EGTM, "EG", "EGDTC", eg$USUBJID, key, issues),
    CLSIG_SRC = map_named_codelist(eg$EGCLSIG, "NY", "SUPPEG", "EGCLSIG", meta, eg$USUBJID, key, issues)
  ))
  out$EGDY <- apply_study_day(out$EGDTC, out$USUBJID, dm_df)
  out <- derive_lobxfl(out, "EGDTC", dm_df, "EGTESTCD", "EGORRES", "EGSTAT", "EGLOBXFL")
  out <- assign_deterministic_seq(out, "EGSEQ", c("VISITNUM", "EGTESTCD", "EGDTC"))
  suppeg <- build_supp_dataset(
    out, "EG", "EGSEQ",
    data.frame(
      USUBJID = out$USUBJID,
      IDVARVAL = seq_id_text(out$EGSEQ),
      QNAM = "EGCLSIG",
      QVAL = out$CLSIG_SRC,
      stringsAsFactors = FALSE
    ),
    meta
  )
  out$CLSIG_SRC <- NULL
  list(EG = out, SUPPEG = suppeg)
}

convert_lb <- function(meta, raw, dm_df, issues) {
  lb <- raw$LB_raw
  lb$USUBJID <- make_usubjid(lb$STUDYID, lb$SITEID, lb$SUBJID)
  n <- nrow(lb)
  key <- record_key(lb$USUBJID, lb$VISITNUM, lb$LBTESTCD, lb$RECREP)
  tests <- lookup_tests(lb$LBTESTCD, "LB", meta)
  unknown <- !tests$FOUND & nzchar(blank_chr(lb$LBTESTCD))
  if (any(unknown)) {
    flag_contradiction(
      issues, "CT-UNMAPPED-001", "LB", "LBTESTCD", lb$USUBJID[unknown], key[unknown],
      blank_chr(lb$LBTESTCD[unknown]), "Laboratory test code is not in Finding_Test_Map."
    )
  }
  quantitative <- tests$RESULT_TYPE == "Numeric"
  results <- standard_results(lb$LBORRES, quantitative)
  stat <- apply_codelist(lb$LBSTAT, "LB", "LBSTAT", meta, lb$USUBJID, key, issues)
  empty_nd <- stat == "NOT DONE" & !nzchar(results$orres)
  results$orres[empty_nd] <- ""
  results$stresc[empty_nd] <- ""
  results$stresn[empty_nd] <- NA_real_
  orresu <- apply_codelist(lb$LBORRESU, "LB", "LBORRESU", meta, lb$USUBJID, key, issues)
  orresu[!nzchar(results$orres)] <- ""
  stresu <- ifelse(!is.na(results$stresn) & nzchar(tests$UNIT), tests$UNIT, "")
  ornrlo <- blank_chr(lb$LBORNRLO)
  ornrhi <- blank_chr(lb$LBORNRHI)
  stnrlo <- ifelse(quantitative, ifelse(nzchar(ornrlo), ornrlo, tests$REF_LOW), "")
  stnrhi <- ifelse(quantitative, ifelse(nzchar(ornrhi), ornrhi, tests$REF_HIGH), "")
  visit <- annotate_visit(lb$VISITNUM, meta)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("LB", n),
    USUBJID = lb$USUBJID,
    LBTESTCD = tests$TESTCD,
    LBTEST = tests$TEST,
    LBCAT = tests$CAT,
    LBORRES = results$orres,
    LBORRESU = orresu,
    LBORNRLO = ornrlo,
    LBORNRHI = ornrhi,
    LBSTRESC = results$stresc,
    LBSTRESN = results$stresn,
    LBSTRESU = stresu,
    LBSTNRLO = stnrlo,
    LBSTNRHI = stnrhi,
    LBNRIND = apply_codelist(lb$LBNRIND, "LB", "LBNRIND", meta, lb$USUBJID, key, issues),
    LBSTAT = stat,
    LBREASND = blank_chr(lb$LBREASND),
    VISITNUM = visit$VISITNUM,
    VISIT = ifelse(nzchar(visit$VISIT), visit$VISIT, blank_chr(lb$VISIT)),
    EPOCH = visit$EPOCH,
    LBDTC = apply_iso(lb$LBDTC, lb$LBTM, "LB", "LBDTC", lb$USUBJID, key, issues),
    CLSIG_SRC = map_named_codelist(lb$LBCLSIG, "NY", "SUPPLB", "LBCLSIG", meta, lb$USUBJID, key, issues)
  ))
  out$LBDY <- apply_study_day(out$LBDTC, out$USUBJID, dm_df)
  out <- derive_lobxfl(out, "LBDTC", dm_df, "LBTESTCD", "LBORRES", "LBSTAT", "LBLOBXFL")
  out <- assign_deterministic_seq(out, "LBSEQ", c("VISITNUM", "LBTESTCD", "LBDTC"))
  supplb <- build_supp_dataset(
    out, "LB", "LBSEQ",
    data.frame(
      USUBJID = out$USUBJID,
      IDVARVAL = seq_id_text(out$LBSEQ),
      QNAM = "LBCLSIG",
      QVAL = out$CLSIG_SRC,
      stringsAsFactors = FALSE
    ),
    meta
  )
  out$CLSIG_SRC <- NULL
  list(LB = out, SUPPLB = supplb)
}

convert_pe <- function(meta, raw, dm_df, issues) {
  pe <- raw$PE_raw
  pe$USUBJID <- make_usubjid(pe$STUDYID, pe$SITEID, pe$SUBJID)
  pe <- collapse_not_done_pages(pe, "PESTAT", "PEORRES", "PEREASND")
  n <- nrow(pe)
  key <- record_key(pe$USUBJID, pe$VISITNUM, pe$PETESTCD, pe$RECREP, pe$PAGE_ND)
  page <- pe$PAGE_ND == "Y"
  codes <- blank_chr(pe$PETESTCD)
  tests <- lookup_tests(ifelse(page, "", codes), "PE", meta)
  tests$TESTCD[page] <- "PEALL"
  tests$TEST[page] <- "Physical Examination"
  tests$CAT[page] <- "PHYSICAL EXAMINATION"
  tests$RESULT_TYPE[page] <- "Character"
  unknown <- !page & !tests$FOUND & nzchar(codes)
  if (any(unknown)) {
    flag_contradiction(
      issues, "CT-UNMAPPED-001", "PE", "PETESTCD", pe$USUBJID[unknown], key[unknown],
      codes[unknown], "Body-system code is not in Finding_Test_Map."
    )
  }
  orres <- blank_chr(pe$PEORRES)
  stresc <- orres
  mapped <- !page & nzchar(orres)
  if (any(mapped)) {
    stresc[mapped] <- apply_codelist(
      orres[mapped], "PE", "PESTRESC", meta, pe$USUBJID[mapped], key[mapped], issues
    )
  }
  stat <- apply_codelist(pe$PESTAT, "PE", "PESTAT", meta, pe$USUBJID, key, issues)
  empty_nd <- stat == "NOT DONE" & !nzchar(orres)
  orres[empty_nd] <- ""
  stresc[empty_nd] <- ""
  orresu <- apply_codelist(pe$PEORRESU, "PE", "PEORRESU", meta, pe$USUBJID, key, issues)
  orresu[!nzchar(orres)] <- ""
  visit <- annotate_visit(pe$VISITNUM, meta)
  out <- as_sdtm_df(list(
    STUDYID = rep(STUDY_ID_VALUE, n),
    DOMAIN = rep("PE", n),
    USUBJID = pe$USUBJID,
    PETESTCD = tests$TESTCD,
    PETEST = tests$TEST,
    PECAT = tests$CAT,
    PEORRES = orres,
    PEORRESU = orresu,
    PESTRESC = stresc,
    PESTRESN = rep(NA_real_, n),
    PESTRESU = rep("", n),
    PESTAT = stat,
    PEREASND = blank_chr(pe$PEREASND),
    PEMETHOD = apply_codelist(pe$PEMETHOD, "PE", "PEMETHOD", meta, pe$USUBJID, key, issues),
    VISITNUM = visit$VISITNUM,
    VISIT = ifelse(nzchar(visit$VISIT), visit$VISIT, blank_chr(pe$VISIT)),
    EPOCH = visit$EPOCH,
    PEDTC = apply_iso(pe$PEDTC, pe$PETM, "PE", "PEDTC", pe$USUBJID, key, issues),
    CLSIG_SRC = map_named_codelist(pe$PECLSIG, "NY", "SUPPPE", "PECLSIG", meta, pe$USUBJID, key, issues),
    COMM_SRC = blank_chr(pe$PECOMM)
  ))
  out$PEDY <- apply_study_day(out$PEDTC, out$USUBJID, dm_df)
  out <- derive_lobxfl(out, "PEDTC", dm_df, "PETESTCD", "PEORRES", "PESTAT", "PELOBXFL")
  out <- assign_deterministic_seq(out, "PESEQ", c("VISITNUM", "PETESTCD", "PEDTC"))
  supppe <- build_supp_dataset(
    out, "PE", "PESEQ",
    rbind(
      data.frame(
        USUBJID = out$USUBJID,
        IDVARVAL = seq_id_text(out$PESEQ),
        QNAM = "PECLSIG",
        QVAL = out$CLSIG_SRC,
        stringsAsFactors = FALSE
      ),
      data.frame(
        USUBJID = out$USUBJID,
        IDVARVAL = seq_id_text(out$PESEQ),
        QNAM = "PECOMM",
        QVAL = out$COMM_SRC,
        stringsAsFactors = FALSE
      )
    ),
    meta
  )
  out$CLSIG_SRC <- NULL
  out$COMM_SRC <- NULL
  list(PE = out, SUPPPE = supppe)
}

convert_vs_eg_lb_pe <- function(meta, raw, dm_df, issues) {
  c(
    list(VS = convert_vs(meta, raw, dm_df, issues)),
    convert_eg(meta, raw, dm_df, issues),
    convert_lb(meta, raw, dm_df, issues),
    convert_pe(meta, raw, dm_df, issues)
  )
}
