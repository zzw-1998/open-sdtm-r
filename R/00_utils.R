# OpenSDTM-R core utilities (SDTMIG 3.4 / SDTM 2.0).
# No absolute paths. Project location is resolved at runtime.

.opensdtm_env <- new.env(parent = emptyenv())

.find_project_root_from <- function(start) {
  if (is.null(start) || length(start) != 1L || is.na(start) || !nzchar(start)) {
    return(NA_character_)
  }
  cur <- tryCatch(
    normalizePath(start, winslash = "/", mustWork = FALSE),
    error = function(e) NA_character_
  )
  if (is.na(cur) || !nzchar(cur)) {
    return(NA_character_)
  }
  for (i in seq_len(15L)) {
    has_arch <- file.exists(file.path(cur, "docs", "ARCHITECTURE.md"))
    has_util <- file.exists(file.path(cur, "R", "00_utils.R"))
    if (isTRUE(has_arch) || isTRUE(has_util)) {
      return(cur)
    }
    parent <- dirname(cur)
    if (identical(parent, cur)) {
      break
    }
    cur <- parent
  }
  NA_character_
}

.collect_start_dirs <- function() {
  starts <- character(0)
  if (exists("hint", envir = .opensdtm_env, inherits = FALSE)) {
    hint <- get("hint", envir = .opensdtm_env, inherits = FALSE)
    if (is.character(hint) && length(hint) == 1L && !is.na(hint) && nzchar(hint)) {
      starts <- c(starts, hint)
    }
  }
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (length(file_args)) {
    script <- sub("^--file=", "", file_args[[1L]])
    if (nzchar(script)) {
      starts <- c(starts, dirname(script))
    }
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
  unique(starts)
}

get_project_root <- function() {
  starts <- .collect_start_dirs()
  for (start in starts) {
    found <- .find_project_root_from(start)
    if (!is.na(found)) {
      assign("hint", found, envir = .opensdtm_env)
      return(found)
    }
  }
  stop(
    "Cannot locate the project root. Expected docs/ARCHITECTURE.md or R/00_utils.R ",
    "above the working directory or the running script."
  )
}

ensure_dir <- function(path) {
  if (length(path) != 1L || is.na(path) || !nzchar(as.character(path))) {
    stop("path must be a single non-empty string.")
  }
  path <- as.character(path)
  if (!dir.exists(path)) {
    ok <- dir.create(path, recursive = TRUE, showWarnings = FALSE)
    if (!isTRUE(ok) && !dir.exists(path)) {
      stop("Failed to create directory: ", path)
    }
  }
  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}

contains_non_ascii <- function(x) {
  if (!length(x)) {
    return(FALSE)
  }
  x <- x[!is.na(x)]
  if (!length(x)) {
    return(FALSE)
  }
  any(grepl("[^\001-\177]", as.character(x), perl = TRUE))
}

log_msg <- function(level, module, msg) {
  level <- toupper(gsub("[^A-Za-z0-9]+", "", as.character(level)))
  if (!nzchar(level)) {
    level <- "INFO"
  }
  module <- gsub("[\r\n]+", " ", as.character(module))
  msg <- gsub("[\r\n]+", " ", as.character(msg))
  ts <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
  line <- sprintf("[%s] [%-5s] [%s] %s", ts, level, module, msg)
  cat(line, "\n", sep = "")
  invisible(line)
}

.xml_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

.read_xml_text <- function(path) {
  size <- file.info(path)$size
  if (is.na(size) || size <= 0) {
    return("")
  }
  raw <- readBin(path, what = "raw", n = size)
  if (length(raw) >= 3L && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw <- raw[-c(1, 2, 3)]
  }
  if (!length(raw)) {
    return("")
  }
  rawToChar(raw)
}

.write_xml_text <- function(path, text) {
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(text)), con)
  invisible(path)
}

.replace_xml_text_tag <- function(xml, tag, value) {
  escaped <- .xml_escape(value)
  replacement <- sprintf("<%s>%s</%s>", tag, escaped, tag)
  pair_pat <- sprintf("<%s(\\s[^>]*)?>[\\s\\S]*?</%s>", tag, tag)
  self_pat <- sprintf("<%s\\s*/>", tag)
  if (grepl(pair_pat, xml, perl = TRUE)) {
    return(gsub(pair_pat, replacement, xml, perl = TRUE))
  }
  if (grepl(self_pat, xml, perl = TRUE)) {
    return(gsub(self_pat, replacement, xml, perl = TRUE))
  }
  if (grepl("</cp:coreProperties>", xml, fixed = TRUE)) {
    return(sub(
      "</cp:coreProperties>",
      paste0(replacement, "</cp:coreProperties>"),
      xml,
      fixed = TRUE
    ))
  }
  if (grepl("</coreProperties>", xml, fixed = TRUE)) {
    return(sub(
      "</coreProperties>",
      paste0(replacement, "</coreProperties>"),
      xml,
      fixed = TRUE
    ))
  }
  stop("docProps/core.xml does not contain a coreProperties root element.")
}

# Fixed workbook clock so regenerated .xlsx archives do not change only because
# the wall clock moved. This is not a real creation time.
XLSX_FIXED_STAMP <- "2026-01-01T00:00:00Z"

.minimal_core_xml <- function(creator) {
  sprintf(
    paste0(
      "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
      "<cp:coreProperties ",
      "xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" ",
      "xmlns:dc=\"http://purl.org/dc/elements/1.1/\" ",
      "xmlns:dcterms=\"http://purl.org/dc/terms/\" ",
      "xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\">",
      "<dc:creator>%s</dc:creator>",
      "<cp:lastModifiedBy>%s</cp:lastModifiedBy>",
      "<cp:revision>1</cp:revision>",
      "<dcterms:created xsi:type=\"dcterms:W3CDTF\">%s</dcterms:created>",
      "<dcterms:modified xsi:type=\"dcterms:W3CDTF\">%s</dcterms:modified>",
      "</cp:coreProperties>"
    ),
    .xml_escape(creator),
    .xml_escape(creator),
    XLSX_FIXED_STAMP,
    XLSX_FIXED_STAMP
  )
}

.replace_xml_text_tag_if_present <- function(xml, tag, value) {
  pair_pat <- sprintf("<%s(\\s[^>]*)?>[\\s\\S]*?</%s>", tag, tag)
  if (!grepl(pair_pat, xml, perl = TRUE)) {
    return(xml)
  }
  replacement <- sprintf("<%s>%s</%s>", tag, .xml_escape(value), tag)
  gsub(pair_pat, replacement, xml, perl = TRUE)
}

.tag_value <- function(xml, tag) {
  pat <- sprintf("<%s(?:\\s[^>]*)?>([\\s\\S]*?)</%s>", tag, tag)
  m <- regexec(pat, xml, perl = TRUE)
  hit <- regmatches(xml, m)[[1L]]
  if (length(hit) < 2L) {
    return(NA_character_)
  }
  hit[[2L]]
}

sanitize_xlsx_metadata <- function(path, creator = "OpenSDTM-R") {
  if (length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("path must be a single .xlsx path.")
  }
  if (!file.exists(path)) {
    stop("Workbook not found: ", path)
  }
  if (!grepl("\\.xlsx$", path, ignore.case = TRUE)) {
    stop("sanitize_xlsx_metadata() expects an .xlsx workbook.")
  }
  if (length(creator) != 1L || is.na(creator) || !nzchar(creator)) {
    stop("creator must be a single non-empty string.")
  }

  stage <- tempfile(pattern = "opensdtm_xlsx_")
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)

  unzip(path, exdir = stage)
  core_path <- file.path(stage, "docProps", "core.xml")
  if (!file.exists(core_path)) {
    dir.create(file.path(stage, "docProps"), recursive = TRUE, showWarnings = FALSE)
    .write_xml_text(core_path, .minimal_core_xml(creator))
    ctype <- file.path(stage, "[Content_Types].xml")
    if (file.exists(ctype)) {
      ctype_txt <- .read_xml_text(ctype)
      part <- "PartName=\"/docProps/core.xml\""
      if (!grepl(part, ctype_txt, fixed = TRUE)) {
        override <- paste0(
          "<Override PartName=\"/docProps/core.xml\" ",
          "ContentType=\"application/vnd.openxmlformats-package.core-properties+xml\"/>"
        )
        ctype_txt <- sub("</Types>", paste0(override, "</Types>"), ctype_txt, fixed = TRUE)
        .write_xml_text(ctype, ctype_txt)
      }
    }
  } else {
    xml <- .read_xml_text(core_path)
    xml <- .replace_xml_text_tag(xml, "dc:creator", creator)
    xml <- .replace_xml_text_tag(xml, "cp:lastModifiedBy", creator)
    xml <- .replace_xml_text_tag(xml, "cp:revision", "1")
    xml <- .replace_xml_text_tag(xml, "dcterms:created", XLSX_FIXED_STAMP)
    xml <- .replace_xml_text_tag(xml, "dcterms:modified", XLSX_FIXED_STAMP)
    .write_xml_text(core_path, xml)
  }
  app_path <- file.path(stage, "docProps", "app.xml")
  if (file.exists(app_path)) {
    app_xml <- .read_xml_text(app_path)
    app_xml <- .replace_xml_text_tag_if_present(app_xml, "Company", creator)
    app_xml <- .replace_xml_text_tag_if_present(app_xml, "Manager", creator)
    .write_xml_text(app_path, app_xml)
  }

  files <- list.files(stage, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  files <- gsub("\\\\", "/", files)
  files <- sort(files)
  if (!length(files)) {
    stop("The workbook archive did not contain any files.")
  }
  staged <- file.path(stage, files)
  Sys.setFileTime(staged, as.POSIXct("2026-01-01 00:00:00", tz = "UTC"))

  rebuilt <- tempfile(fileext = ".xlsx")
  on.exit(unlink(rebuilt, force = TRUE), add = TRUE)
  zip::zip(
    zipfile = rebuilt,
    files = files,
    root = stage,
    mode = "mirror",
    include_directories = FALSE,
    compression_level = 9
  )
  ok <- file.copy(rebuilt, path, overwrite = TRUE)
  if (!isTRUE(ok)) {
    stop("Failed to replace workbook metadata: ", path)
  }

  check_dir <- tempfile(pattern = "opensdtm_xlsx_check_")
  dir.create(check_dir, showWarnings = FALSE)
  on.exit(unlink(check_dir, recursive = TRUE, force = TRUE), add = TRUE)
  unzip(path, files = "docProps/core.xml", exdir = check_dir)
  check_xml <- .read_xml_text(file.path(check_dir, "docProps", "core.xml"))
  got_creator <- .tag_value(check_xml, "dc:creator")
  got_modified <- .tag_value(check_xml, "cp:lastModifiedBy")
  if (!identical(got_creator, creator) || !identical(got_modified, creator)) {
    stop("Workbook metadata sanitization did not set creator and lastModifiedBy.")
  }
  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}

.display_width <- function(values, header) {
  vals <- c(header, as.character(values))
  vals <- vals[!is.na(vals)]
  if (!length(vals)) {
    return(12)
  }
  if (length(vals) > 300L) {
    vals <- vals[seq_len(300L)]
  }
  widths <- nchar(vals, type = "chars", allowNA = TRUE)
  widths[is.na(widths)] <- 0L
  # CJK characters need a wider Excel column than nchar() reports.
  wide <- gsub("[\001-\177]", "", vals, perl = TRUE)
  extra <- nchar(wide, type = "chars", allowNA = TRUE)
  extra[is.na(extra)] <- 0L
  w <- max(widths + extra) + 2L
  as.numeric(max(10L, min(48L, w)))
}

write_clean_xlsx <- function(sheets_list, path, header_style = TRUE) {
  if (!is.list(sheets_list) || is.null(names(sheets_list)) || any(!nzchar(names(sheets_list)))) {
    stop("sheets_list must be a named list of data.frames.")
  }
  if (any(duplicated(names(sheets_list)))) {
    stop("Sheet names must be unique.")
  }
  if (length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("path must be a single .xlsx path.")
  }
  bad_names <- names(sheets_list)[nchar(names(sheets_list)) > 31L]
  if (length(bad_names)) {
    stop("Sheet names must be 31 characters or fewer.")
  }
  if (any(grepl("[:\\\\/?*\\[\\]]", names(sheets_list)))) {
    stop("Sheet names contain characters that Excel does not allow.")
  }

  ensure_dir(dirname(path))
  wb <- openxlsx::createWorkbook(
    creator = "OpenSDTM-R",
    title = "OpenSDTM-R",
    subject = "OPEN-SDTM-001 SDTMIG 3.4 / SDTM 2.0"
  )
  header <- openxlsx::createStyle(
    fontColour = "#FFFFFF",
    fgFill = "#1F4E79",
    halign = "center",
    valign = "center",
    textDecoration = "bold",
    border = "Bottom",
    borderColour = "#1F4E79"
  )

  for (nm in names(sheets_list)) {
    df <- as.data.frame(sheets_list[[nm]], stringsAsFactors = FALSE, optional = TRUE)
    if (any(vapply(df, function(col) is.list(col) && !is.data.frame(col), logical(1)))) {
      stop("Sheet ", nm, " contains a list column, which cannot be written to xlsx.")
    }
    openxlsx::addWorksheet(wb, nm)
    if (isTRUE(header_style)) {
      openxlsx::writeData(wb, nm, df, headerStyle = header, withFilter = FALSE, keepNA = TRUE)
    } else {
      openxlsx::writeData(wb, nm, df, withFilter = FALSE, keepNA = TRUE)
    }
    openxlsx::freezePane(wb, nm, firstRow = TRUE)
    if (ncol(df) > 0L) {
      openxlsx::addFilter(wb, nm, rows = 1L, cols = seq_len(ncol(df)))
      widths <- vapply(seq_len(ncol(df)), function(j) {
        .display_width(df[[j]], names(df)[[j]])
      }, numeric(1))
      openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(df)), widths = widths)
    }
    openxlsx::setRowHeights(wb, nm, rows = 1L, heights = 22)
  }

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  sanitize_xlsx_metadata(path, creator = "OpenSDTM-R")
  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}

.empty_dtc_issues <- function() {
  data.frame(
    index = integer(0),
    input_date = character(0),
    input_time = character(0),
    code = character(0),
    message = character(0),
    stringsAsFactors = FALSE
  )
}

.recycle_pair <- function(date_vec, time_vec) {
  n_date <- length(date_vec)
  n_time <- length(time_vec)
  if (n_date == n_time) {
    return(list(date = date_vec, time = time_vec))
  }
  if (n_date == 1L) {
    return(list(date = rep(date_vec, n_time), time = time_vec))
  }
  if (n_time == 1L) {
    return(list(date = date_vec, time = rep(time_vec, n_date)))
  }
  stop("time_vec must be NULL, length 1, or the same length as date_vec.")
}

.input_text <- function(x) {
  if (length(x) != 1L || is.na(x)) {
    return("")
  }
  paste(as.character(x), collapse = " ")
}

.leap_year <- function(year) {
  (year %% 4L == 0L & year %% 100L != 0L) | (year %% 400L == 0L)
}

.valid_calendar_date <- function(year, month, day) {
  year <- as.integer(year)
  month <- as.integer(month)
  day <- as.integer(day)
  ok <- !is.na(year) & !is.na(month) & !is.na(day) &
    year >= 1L & year <= 9999L & month >= 1L & month <= 12L & day >= 1L
  if (!any(ok)) {
    return(ok)
  }
  dim <- c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)
  max_day <- dim[month]
  feb <- ok & month == 2L & .leap_year(year)
  max_day[feb] <- 29L
  ok & day <= max_day
}

.normalize_clock <- function(text, keep_zero_seconds) {
  if (length(text) != 1L || is.na(text) || !nzchar(text)) {
    return(list(ok = FALSE, hms = NA_character_, empty = TRUE))
  }
  m <- regexec("^(\\d{1,2}):(\\d{2})(?::(\\d{2}))?$", text, perl = TRUE)
  hit <- regmatches(text, m)[[1L]]
  if (length(hit) < 3L) {
    return(list(ok = FALSE, hms = NA_character_, empty = FALSE))
  }
  hh <- as.integer(hit[[2L]])
  mm <- as.integer(hit[[3L]])
  ss_txt <- if (length(hit) >= 4L) hit[[4L]] else ""
  has_seconds <- nzchar(ss_txt)
  ss <- if (has_seconds) as.integer(ss_txt) else 0L
  if (is.na(hh) || is.na(mm) || is.na(ss) || hh > 23L || mm > 59L || ss > 59L) {
    return(list(ok = FALSE, hms = NA_character_, empty = FALSE))
  }
  if (has_seconds && (keep_zero_seconds || ss != 0L)) {
    hms <- sprintf("%02d:%02d:%02d", hh, mm, ss)
  } else {
    hms <- sprintf("%02d:%02d", hh, mm)
  }
  list(ok = TRUE, hms = hms, empty = FALSE)
}

.excel_to_parts <- function(serial, use_fraction) {
  if (length(serial) != 1L || is.na(serial) || !is.finite(serial) || serial < 1 || serial > 80000) {
    return(list(ok = FALSE, date = NA_character_, time = NA_character_))
  }
  day_num <- floor(serial)
  day <- as.Date(day_num, origin = "1899-12-30")
  if (is.na(day)) {
    return(list(ok = FALSE, date = NA_character_, time = NA_character_))
  }
  time <- NA_character_
  if (isTRUE(use_fraction)) {
    secs <- as.integer(round((serial - day_num) * 86400))
    if (!is.na(secs) && secs >= 86400L) {
      day <- day + 1
      secs <- secs - 86400L
    }
    if (!is.na(secs) && secs > 0L) {
      hh <- secs %/% 3600L
      mm <- (secs %% 3600L) %/% 60L
      ss <- secs %% 60L
      if (ss == 0L) {
        time <- sprintf("%02d:%02d", hh, mm)
      } else {
        time <- sprintf("%02d:%02d:%02d", hh, mm, ss)
      }
    }
  }
  list(ok = TRUE, date = format(day, "%Y-%m-%d"), time = time)
}

.blank_to_na <- function(x) {
  if (length(x) != 1L || is.na(x)) {
    return(NA_character_)
  }
  x <- trimws(as.character(x))
  if (!nzchar(x)) NA_character_ else x
}

.parse_date_input <- function(x) {
  # status: missing, ok, timeonly, bad
  if (length(x) != 1L || is.na(x)) {
    return(list(status = "missing", date = NA_character_, time = NA_character_, precision = NA_character_))
  }
  if (is.numeric(x)) {
    parsed <- .excel_to_parts(x, use_fraction = TRUE)
    if (!isTRUE(parsed$ok)) {
      return(list(status = "bad", date = NA_character_, time = NA_character_, precision = NA_character_))
    }
    return(list(status = "ok", date = parsed$date, time = parsed$time, precision = "YMD"))
  }
  text <- trimws(as.character(x))
  if (!nzchar(text)) {
    return(list(status = "missing", date = NA_character_, time = NA_character_, precision = NA_character_))
  }
  if (grepl("^[T ]?\\d{1,2}:\\d{2}(:\\d{2})?$", text, perl = TRUE)) {
    clock <- sub("^[T ]", "", text)
    return(list(status = "timeonly", date = NA_character_, time = clock, precision = NA_character_))
  }
  m <- regexec(
    "^(\\d{4})(?:-(\\d{2})(?:-(\\d{2})(?:[T ](\\d{1,2}:\\d{2}(?::\\d{2})?))?)?)?$",
    text,
    perl = TRUE
  )
  hit <- regmatches(text, m)[[1L]]
  if (length(hit) >= 2L) {
    year <- as.integer(hit[[2L]])
    month <- if (length(hit) >= 3L && nzchar(hit[[3L]])) as.integer(hit[[3L]]) else NA_integer_
    day <- if (length(hit) >= 4L && nzchar(hit[[4L]])) as.integer(hit[[4L]]) else NA_integer_
    embedded <- if (length(hit) >= 5L && nzchar(hit[[5L]])) hit[[5L]] else NA_character_
    if (is.na(month)) {
      if (is.na(year) || year < 1L || year > 9999L) {
        return(list(status = "bad", date = NA_character_, time = NA_character_, precision = NA_character_))
      }
      return(list(
        status = "ok",
        date = sprintf("%04d", year),
        time = NA_character_,
        precision = "Y"
      ))
    }
    if (month < 1L || month > 12L) {
      return(list(status = "bad", date = NA_character_, time = NA_character_, precision = NA_character_))
    }
    if (is.na(day)) {
      return(list(
        status = "ok",
        date = sprintf("%04d-%02d", year, month),
        time = NA_character_,
        precision = "YM"
      ))
    }
    if (!isTRUE(.valid_calendar_date(year, month, day))) {
      return(list(status = "bad", date = NA_character_, time = NA_character_, precision = NA_character_))
    }
    return(list(
      status = "ok",
      date = sprintf("%04d-%02d-%02d", year, month, day),
      time = embedded,
      precision = "YMD"
    ))
  }
  if (grepl("^\\d{5,}(?:\\.\\d+)?$", text, perl = TRUE) || grepl("^\\d+\\.\\d+$", text, perl = TRUE)) {
    parsed <- .excel_to_parts(as.numeric(text), use_fraction = TRUE)
    if (!isTRUE(parsed$ok)) {
      return(list(status = "bad", date = NA_character_, time = NA_character_, precision = NA_character_))
    }
    return(list(status = "ok", date = parsed$date, time = parsed$time, precision = "YMD"))
  }
  list(status = "bad", date = NA_character_, time = NA_character_, precision = NA_character_)
}

normalize_iso_dtc <- function(date_vec, time_vec = NULL) {
  if (inherits(date_vec, "POSIXt")) {
    date_vec <- format(date_vec, "%Y-%m-%dT%H:%M:%S")
  } else if (inherits(date_vec, "Date")) {
    date_vec <- format(date_vec, "%Y-%m-%d")
  }
  if (is.null(date_vec)) {
    date_vec <- character(0)
  }
  if (is.null(time_vec)) {
    time_vec <- rep(NA_character_, length(date_vec))
  } else if (inherits(time_vec, "POSIXt")) {
    time_vec <- format(time_vec, "%H:%M:%S")
  }
  pair <- .recycle_pair(date_vec, time_vec)
  date_vec <- pair$date
  time_vec <- pair$time
  n <- length(date_vec)
  dtc <- character(n)
  idx <- integer(0)
  in_date <- character(0)
  in_time <- character(0)
  codes <- character(0)
  messages <- character(0)

  add_issue <- function(i, code, message) {
    idx <<- c(idx, i)
    in_date <<- c(in_date, .input_text(date_vec[[i]]))
    in_time <<- c(in_time, .input_text(time_vec[[i]]))
    codes <<- c(codes, code)
    messages <<- c(messages, message)
  }

  if (n == 0L) {
    return(list(dtc = dtc, issues = .empty_dtc_issues()))
  }

  for (i in seq_len(n)) {
    parsed <- .parse_date_input(date_vec[[i]])
    time_text <- .blank_to_na(time_vec[[i]])
    explicit_time <- NA_character_
    time_bad <- FALSE
    if (!is.na(time_text)) {
      clock <- .normalize_clock(time_text, keep_zero_seconds = TRUE)
      if (!isTRUE(clock$ok)) {
        time_bad <- TRUE
      } else {
        explicit_time <- clock$hms
      }
    }

    if (identical(parsed$status, "timeonly")) {
      add_issue(
        i,
        "DTC-TIMEONLY-001",
        "Time is present without a calendar date. The result is blank and is not stored as a time-only value."
      )
      dtc[[i]] <- ""
      next
    }
    if (identical(parsed$status, "missing") && !is.na(time_text)) {
      add_issue(
        i,
        "DTC-TIMEONLY-001",
        "Time is present without a calendar date. The result is blank and is not stored as a time-only value."
      )
      dtc[[i]] <- ""
      next
    }
    if (identical(parsed$status, "bad")) {
      add_issue(i, "DTC-ISO-001", "Value cannot be parsed as an ISO 8601 date or date-time.")
      dtc[[i]] <- ""
      next
    }
    if (identical(parsed$status, "missing")) {
      dtc[[i]] <- ""
      next
    }
    if (time_bad) {
      add_issue(i, "DTC-ISO-001", "Time cannot be parsed as H:MM, HH:MM, or HH:MM:SS.")
      dtc[[i]] <- ""
      next
    }

    embedded <- parsed$time
    embedded_norm <- NA_character_
    if (!is.na(embedded) && nzchar(embedded)) {
      clock <- .normalize_clock(embedded, keep_zero_seconds = TRUE)
      if (!isTRUE(clock$ok)) {
        add_issue(i, "DTC-ISO-001", "Embedded time cannot be parsed as H:MM, HH:MM, or HH:MM:SS.")
        dtc[[i]] <- ""
        next
      }
      embedded_norm <- clock$hms
    }
    chosen <- explicit_time
    if (is.na(chosen)) {
      chosen <- embedded_norm
    } else if (!is.na(embedded_norm) && !identical(chosen, embedded_norm)) {
      add_issue(i, "DTC-ISO-001", "Date-embedded time and time_vec disagree.")
      dtc[[i]] <- ""
      next
    }

    if (!is.na(chosen) && !identical(parsed$precision, "YMD")) {
      add_issue(
        i,
        "DTC-ISO-001",
        "Time requires a complete YYYY-MM-DD date. The partial date is preserved and the time is not attached."
      )
      dtc[[i]] <- parsed$date
      next
    }
    if (is.na(chosen)) {
      dtc[[i]] <- parsed$date
    } else {
      dtc[[i]] <- paste0(parsed$date, "T", chosen)
    }
  }

  issues <- .empty_dtc_issues()
  if (length(idx)) {
    issues <- data.frame(
      index = idx,
      input_date = in_date,
      input_time = in_time,
      code = codes,
      message = messages,
      stringsAsFactors = FALSE
    )
  }
  list(dtc = dtc, issues = issues)
}

.iso_dtc_parts <- function(x) {
  x <- as.character(x)
  out <- data.frame(
    year = rep(NA_integer_, length(x)),
    month = rep(NA_integer_, length(x)),
    day = rep(NA_integer_, length(x)),
    has_day = rep(FALSE, length(x)),
    stringsAsFactors = FALSE
  )
  m <- regexec(
    "^(\\d{4})(?:-(\\d{2})(?:-(\\d{2})(?:T(?:[01]\\d|2[0-3]):[0-5]\\d(?::[0-5]\\d)?)?)?)?$",
    x,
    perl = TRUE
  )
  hits <- regmatches(x, m)
  for (i in seq_along(hits)) {
    hit <- hits[[i]]
    if (length(hit) < 2L) {
      next
    }
    out$year[[i]] <- as.integer(hit[[2L]])
    if (length(hit) >= 3L && nzchar(hit[[3L]])) {
      out$month[[i]] <- as.integer(hit[[3L]])
    }
    if (length(hit) >= 4L && nzchar(hit[[4L]])) {
      out$day[[i]] <- as.integer(hit[[4L]])
      out$has_day[[i]] <- TRUE
    }
  }
  out
}

is_valid_iso_dtc <- function(x) {
  if (is.null(x) || !length(x)) {
    return(logical(0))
  }
  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    x <- as.character(x)
  }
  ok <- rep(FALSE, length(x))
  present <- !is.na(x)
  text <- rep("", length(x))
  text[present] <- trimws(as.character(x[present]))
  pat <- paste0(
    "^\\d{4}$|",
    "^\\d{4}-(?:0[1-9]|1[0-2])$|",
    "^\\d{4}-(?:0[1-9]|1[0-2])-(?:0[1-9]|[12]\\d|3[01])$|",
    "^\\d{4}-(?:0[1-9]|1[0-2])-(?:0[1-9]|[12]\\d|3[01])T(?:[01]\\d|2[0-3]):[0-5]\\d(?::[0-5]\\d)?$"
  )
  shape <- present & grepl(pat, text, perl = TRUE)
  if (!any(shape)) {
    return(ok)
  }
  parts <- .iso_dtc_parts(text)
  calendar <- !parts$has_day | .valid_calendar_date(parts$year, parts$month, parts$day)
  month_ok <- is.na(parts$month) | (parts$month >= 1L & parts$month <= 12L)
  year_ok <- !is.na(parts$year) & parts$year >= 1L & parts$year <= 9999L
  ok[shape] <- calendar[shape] & month_ok[shape] & year_ok[shape]
  ok
}

is_valid_iso_duration <- function(x) {
  if (is.null(x) || !length(x)) {
    return(logical(0))
  }
  ok <- rep(FALSE, length(x))
  present <- !is.na(x)
  text <- rep("", length(x))
  text[present] <- trimws(as.character(x[present]))
  week <- grepl("^P\\d+W$", text, perl = TRUE)
  shape <- grepl(
    "^P(?:\\d+Y)?(?:\\d+M)?(?:\\d+D)?(?:T(?:\\d+H)?(?:\\d+M)?(?:\\d+(?:\\.\\d+)?S)?)?$",
    text,
    perl = TRUE
  )
  has_date <- grepl("^P(?:\\d+Y|\\d+M|\\d+D)", text, perl = TRUE)
  has_time <- grepl("T(?:\\d+H|\\d+M|\\d+(?:\\.\\d+)?S)", text, perl = TRUE)
  has_t <- grepl("T", text, fixed = TRUE)
  ok <- present & (week | (shape & (has_date | has_time) & (!has_t | has_time)))
  ok
}

.full_iso_date <- function(x) {
  if (inherits(x, "POSIXt")) {
    x <- format(x, "%Y-%m-%d")
  } else if (inherits(x, "Date")) {
    x <- format(x, "%Y-%m-%d")
  }
  out <- as.Date(rep(NA_character_, length(x)))
  present <- !is.na(x)
  if (!any(present)) {
    return(out)
  }
  text <- trimws(as.character(x[present]))
  date_part <- sub("T.*$", "", text)
  keep <- grepl("^\\d{4}-\\d{2}-\\d{2}$", date_part, perl = TRUE) &
    (nchar(text) == 10L | substr(text, 11L, 11L) == "T")
  if (!any(keep)) {
    return(out)
  }
  years <- as.integer(substr(date_part[keep], 1L, 4L))
  months <- as.integer(substr(date_part[keep], 6L, 7L))
  days <- as.integer(substr(date_part[keep], 9L, 10L))
  good <- .valid_calendar_date(years, months, days)
  idx <- which(present)[which(keep)[good]]
  if (length(idx)) {
    out[idx] <- as.Date(date_part[keep][good])
  }
  out
}

calc_study_day <- function(event_dtc, ref_dtc) {
  if (is.null(event_dtc)) {
    event_dtc <- character(0)
  }
  if (is.null(ref_dtc)) {
    ref_dtc <- character(0)
  }
  pair <- .recycle_pair(event_dtc, ref_dtc)
  event_dtc <- pair$date
  ref_dtc <- pair$time
  event <- .full_iso_date(event_dtc)
  ref <- .full_iso_date(ref_dtc)
  out <- rep(NA_integer_, length(event))
  ok <- !is.na(event) & !is.na(ref)
  if (any(ok)) {
    diff <- as.integer(event[ok] - ref[ok])
    diff[diff >= 0L] <- diff[diff >= 0L] + 1L
    out[ok] <- diff
  }
  out
}

.capture_root_hint <- function() {
  nframe <- sys.nframe()
  if (nframe < 1L) {
    return(invisible(NA_character_))
  }
  for (i in seq_len(nframe)) {
    fr <- sys.frame(i)
    if (!exists("ofile", envir = fr, inherits = FALSE)) {
      next
    }
    of <- get("ofile", envir = fr, inherits = FALSE)
    if (!is.character(of) || length(of) != 1L || is.na(of) || !nzchar(of)) {
      next
    }
    if (!grepl("00_utils\\.R$", of)) {
      next
    }
    found <- .find_project_root_from(dirname(of))
    if (!is.na(found)) {
      assign("hint", found, envir = .opensdtm_env)
      return(invisible(found))
    }
  }
  invisible(NA_character_)
}

.capture_root_hint()
