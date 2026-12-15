# De-identification and sanitization auditor.
# Pattern pieces are split so this file does not contain the tokens it searches for.

if (!exists("get_project_root", mode = "function")) {
  .deid_source_utils <- function() {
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
        cand <- file.path(cur, "R", "00_utils.R")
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
    stop("Cannot locate R/00_utils.R.")
  }
  .deid_source_utils()
  rm(.deid_source_utils)
}

deid_empty <- function() {
  data.frame(
    File = character(0),
    Line = integer(0),
    Rule = character(0),
    Excerpt = character(0),
    Message = character(0),
    stringsAsFactors = FALSE
  )
}

deid_rel <- function(path, root) {
  path <- tryCatch(normalizePath(path, winslash = "/", mustWork = TRUE), error = function(e) "")
  root <- tryCatch(normalizePath(root, winslash = "/", mustWork = TRUE), error = function(e) "")
  if (!nzchar(path) || !nzchar(root)) {
    return(basename(path))
  }
  prefix <- if (endsWith(root, "/")) root else paste0(root, "/")
  if (startsWith(path, prefix)) {
    return(substring(path, nchar(prefix) + 1L))
  }
  basename(path)
}

deid_denylist_default <- function(root) {
  file.path(root, "local", "deid-denylist.txt")
}

deid_parse_denylist_lines <- function(lines) {
  literals <- character(0)
  patterns <- character(0)
  if (!length(lines)) {
    return(list(literals = literals, patterns = patterns))
  }
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  for (line in lines) {
    if (startsWith(line, "re:")) {
      pat <- trimws(substring(line, 4L))
      if (!nzchar(pat)) {
        next
      }
      ok <- tryCatch({
        regexpr(pat, "", perl = TRUE)
        TRUE
      }, error = function(e) FALSE)
      if (!isTRUE(ok)) {
        stop("A private denylist regular expression is not valid.")
      }
      patterns <- c(patterns, pat)
    } else if (nchar(line) >= 3L) {
      literals <- c(literals, line)
    }
  }
  list(literals = unique(literals), patterns = unique(patterns))
}

deid_read_denylist_file <- function(path) {
  empty <- list(literals = character(0), patterns = character(0))
  if (length(path) != 1L || is.na(path) || !nzchar(path) || !file.exists(path) || dir.exists(path)) {
    return(empty)
  }
  lines <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
  if (is.null(lines)) {
    stop("The private denylist file could not be read.")
  }
  deid_parse_denylist_lines(lines)
}

deid_load_denylist <- function(root = get_project_root()) {
  literals <- character(0)
  patterns <- character(0)
  local_file <- deid_denylist_default(root)
  if (file.exists(local_file)) {
    got <- deid_read_denylist_file(local_file)
    literals <- c(literals, got$literals)
    patterns <- c(patterns, got$patterns)
  }
  env <- Sys.getenv("OPENSDTM_DEID_DENYLIST", unset = "")
  if (nzchar(env)) {
    if (file.exists(env) && !dir.exists(env)) {
      got <- deid_read_denylist_file(env)
      literals <- c(literals, got$literals)
      patterns <- c(patterns, got$patterns)
    } else {
      chunks <- unlist(strsplit(env, "[\r\n|]", perl = TRUE), use.names = FALSE)
      got <- deid_parse_denylist_lines(chunks)
      literals <- c(literals, got$literals)
      patterns <- c(patterns, got$patterns)
    }
  }
  list(literals = unique(literals), patterns = unique(patterns))
}

deid_skip_path <- function(path, root) {
  rel <- gsub("\\\\", "/", deid_rel(path, root))
  if (identical(basename(rel), "deid-denylist.txt")) {
    return(TRUE)
  }
  env <- Sys.getenv("OPENSDTM_DEID_DENYLIST", unset = "")
  if (nzchar(env) && file.exists(env) && !dir.exists(env)) {
    norm_env <- tryCatch(normalizePath(env, winslash = "/", mustWork = TRUE), error = function(e) "")
    norm_path <- tryCatch(normalizePath(path, winslash = "/", mustWork = TRUE), error = function(e) "")
    if (nzchar(norm_env) && identical(norm_env, norm_path)) {
      return(TRUE)
    }
  }
  FALSE
}

deid_rules <- function() {
  # Generic checks only. Do not store project-specific names or study codes here.
  # Optional tokens are loaded at runtime from a gitignored file or OPENSDTM_DEID_DENYLIST.
  drive <- paste0(
    "(?<![A-Za-z])[A-Za-z]:",
    "[", "/", "\\\\", "]",
    "(?!/)"
  )
  email <- paste0(
    "(?<![A-Za-z0-9._%+-])",
    "[A-Za-z0-9._%+-]+",
    "@",
    "[A-Za-z0-9.-]+",
    "\\.",
    "[A-Za-z]{2,}",
    "(?![A-Za-z])"
  )
  paths <- c(
    paste0("C:", "/", "Users", "/"),
    paste0("C:", "\\", "Users", "\\"),
    paste0("D:", "/", "Users", "/"),
    paste0("D:", "\\", "Users", "\\"),
    paste0("/", "home", "/"),
    paste0("/", "Users", "/")
  )
  deny <- deid_load_denylist()
  list(
    drive = drive,
    email = email,
    names = deny$literals,
    patterns = deny$patterns,
    paths = paths,
    denylist_literals = length(deny$literals),
    denylist_patterns = length(deny$patterns)
  )
}

deid_escape <- function(text) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", text, perl = TRUE)
}

deid_excerpt <- function(text, start, end) {
  n <- nchar(text)
  if (!n || is.na(start)) {
    return("")
  }
  left <- max(1L, start - 24L)
  right <- min(n, end + 24L)
  piece <- substr(text, left, right)
  piece <- gsub("[[:space:]]+", " ", piece)
  if (nchar(piece) > 160L) {
    piece <- paste0(substr(piece, 1L, 157L), "...")
  }
  piece
}

deid_extend_token <- function(text, start) {
  chars <- strsplit(substr(text, start, nchar(text)), "", fixed = TRUE)[[1L]]
  if (!length(chars)) {
    return("")
  }
  keep <- grepl("^[A-Za-z0-9._:/\\\\-]$", chars)
  if (!any(keep)) {
    return(chars[[1L]])
  }
  last <- which(!keep)
  if (!length(last)) {
    return(paste(chars, collapse = ""))
  }
  if (last[[1L]] == 1L) {
    return(chars[[1L]])
  }
  paste(chars[seq_len(last[[1L]] - 1L)], collapse = "")
}

deid_placeholder <- function(token) {
  grepl("...", token, fixed = TRUE)
}

deid_scan_line <- function(line, rules) {
  hits <- list()
  if (!nzchar(line)) {
    return(hits)
  }
  drive_pos <- gregexpr(rules$drive, line, perl = TRUE)[[1L]]
  if (drive_pos[[1L]] != -1L) {
    lens <- attr(drive_pos, "match.length")
    for (i in seq_along(drive_pos)) {
      token <- deid_extend_token(line, drive_pos[[i]])
      if (!nzchar(token) || deid_placeholder(token)) {
        next
      }
      hits[[length(hits) + 1L]] <- list(
        rule = "DRIVE-PATH",
        start = drive_pos[[i]],
        end = drive_pos[[i]] + lens[[i]] - 1L,
        message = "Hardcoded local drive path."
      )
    }
  }
  if (!is.null(rules$email) && nzchar(rules$email)) {
    email_pos <- gregexpr(rules$email, line, perl = TRUE)[[1L]]
    if (email_pos[[1L]] != -1L) {
      lens <- attr(email_pos, "match.length")
      for (i in seq_along(email_pos)) {
        hits[[length(hits) + 1L]] <- list(
          rule = "EMAIL",
          start = email_pos[[i]],
          end = email_pos[[i]] + lens[[i]] - 1L,
          message = "Email address."
        )
      }
    }
  }
  patterns <- rules$patterns
  if (is.null(patterns)) {
    patterns <- character(0)
  }
  for (pat in patterns) {
    if (!nzchar(pat)) {
      next
    }
    pos <- regexpr(pat, line, perl = TRUE, ignore.case = TRUE)
    if (pos[[1L]] == -1L) {
      next
    }
    hits[[length(hits) + 1L]] <- list(
      rule = "PROHIBITED-TOKEN",
      start = as.integer(pos),
      end = as.integer(pos) + attr(pos, "match.length") - 1L,
      message = "Prohibited pattern from the private denylist."
    )
  }
  name_tokens <- rules$names
  path_tokens <- rules$paths
  if (is.null(name_tokens)) {
    name_tokens <- character(0)
  }
  if (is.null(path_tokens)) {
    path_tokens <- character(0)
  }
  for (token in c(name_tokens, path_tokens)) {
    re <- paste0("(?<![A-Za-z0-9])", deid_escape(token))
    pos <- regexpr(re, line, perl = TRUE, ignore.case = TRUE)
    if (pos[[1L]] == -1L) {
      next
    }
    extended <- deid_extend_token(line, as.integer(pos))
    if (token %in% rules$paths && deid_placeholder(extended)) {
      next
    }
    hits[[length(hits) + 1L]] <- list(
      rule = "PROHIBITED-TOKEN",
      start = as.integer(pos),
      end = as.integer(pos) + attr(pos, "match.length") - 1L,
      message = "Prohibited sensitive token."
    )
  }
  hits
}

deid_read_lines <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  raw <- readBin(con, "raw", file.info(path)$size)
  if (!length(raw)) {
    return(character(0))
  }
  if (length(raw) >= 3L && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw <- raw[-c(1, 2, 3)]
  }
  if (!length(raw)) {
    return(character(0))
  }
  text <- rawToChar(raw)
  Encoding(text) <- "UTF-8"
  strsplit(text, "\r\n|\n|\r", perl = TRUE)[[1L]]
}

deid_text_files <- function(root) {
  files <- list.files(root, recursive = TRUE, all.files = TRUE, full.names = TRUE, no.. = TRUE)
  files <- files[file.info(files)$isdir %in% FALSE]
  rel <- vapply(files, deid_rel, character(1), root = root)
  rel <- gsub("\\\\", "/", rel)
  skip <- grepl("(^|/)\\.git(/|$)", rel) | grepl("(^|/)\\.Rproj\\.user(/|$)", rel)
  if (length(files)) {
    skip <- skip | vapply(files, deid_skip_path, logical(1), root = root)
  }
  keep_name <- grepl("\\.(R|md|ps1|csv|json|html|css)$", rel, ignore.case = TRUE) |
    grepl("(^|/)\\.gitignore$", rel)
  files[keep_name & !skip]
}

deid_compile <- function(rules) {
  name_tokens <- rules$names
  path_tokens <- rules$paths
  if (is.null(name_tokens)) {
    name_tokens <- character(0)
  }
  if (is.null(path_tokens)) {
    path_tokens <- character(0)
  }
  tokens <- c(name_tokens, path_tokens)
  tokens <- tokens[nzchar(tokens)]
  escaped <- if (length(tokens)) vapply(tokens, deid_escape, character(1)) else character(0)
  pieces <- c(rules$drive, rules$email)
  patterns <- rules$patterns
  if (is.null(patterns)) {
    patterns <- character(0)
  }
  patterns <- patterns[nzchar(patterns)]
  if (length(patterns)) {
    pieces <- c(pieces, paste0("(?:", patterns, ")"))
  }
  if (length(escaped)) {
    pieces <- c(pieces, paste0("(?<![A-Za-z0-9])(?:", paste(escaped, collapse = "|"), ")"))
  }
  pieces <- pieces[!is.na(pieces) & nzchar(pieces)]
  paste(pieces, collapse = "|")
}

deid_candidate_index <- function(lines, rules) {
  if (!length(lines)) {
    return(integer(0))
  }
  pattern <- rules$any
  if (is.null(pattern) || !nzchar(pattern)) {
    pattern <- deid_compile(rules)
  }
  grep(pattern, lines, perl = TRUE, ignore.case = TRUE)
}

deid_frame_from_lines <- function(lines, numbers, rules) {
  idx <- deid_candidate_index(lines, rules)
  if (!length(idx)) {
    return(deid_empty())
  }
  rows <- list()
  for (j in idx) {
    hits <- deid_scan_line(lines[[j]], rules)
    if (!length(hits)) {
      next
    }
    line <- lines[[j]]
    line_no <- as.integer(numbers[[j]])
    for (hit in hits) {
      rows[[length(rows) + 1L]] <- data.frame(
        File = "",
        Line = line_no,
        Rule = hit$rule,
        Excerpt = deid_excerpt(line, hit$start, hit$end),
        Message = hit$message,
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) {
    return(deid_empty())
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

deid_scan_text <- function(path, root, rules) {
  rel <- deid_rel(path, root)
  lines <- tryCatch(deid_read_lines(path), error = function(e) e)
  if (inherits(lines, "error")) {
    return(data.frame(
      File = rel, Line = NA_integer_, Rule = "READ-ERROR", Excerpt = "",
      Message = "Text file could not be read.",
      stringsAsFactors = FALSE
    ))
  }
  if (!length(lines)) {
    return(deid_empty())
  }
  numbers <- seq_along(lines)
  if (!length(lines)) {
    return(deid_empty())
  }
  hits <- deid_frame_from_lines(lines, numbers, rules)
  if (!nrow(hits)) {
    return(deid_empty())
  }
  hits$File <- rel
  hits
}

deid_read_zip_entry <- function(path, entry) {
  con <- unz(path, entry, open = "rb")
  on.exit(close(con), add = TRUE)
  raw <- readBin(con, "raw", n = 8000000L)
  if (!length(raw)) {
    return("")
  }
  if (length(raw) >= 3L && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw <- raw[-c(1, 2, 3)]
  }
  if (!length(raw)) {
    return("")
  }
  text <- rawToChar(raw)
  Encoding(text) <- "UTF-8"
  text
}

deid_core_xml <- function(path) {
  direct <- tryCatch(deid_read_zip_entry(path, "docProps/core.xml"), error = function(e) NULL)
  if (is.character(direct)) {
    return(direct)
  }
  listing <- tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL)
  if (is.null(listing) || !nrow(listing)) {
    return(NULL)
  }
  normalized <- gsub("\\\\", "/", listing$Name)
  hit <- which(tolower(normalized) == "docprops/core.xml")
  if (!length(hit)) {
    return(NULL)
  }
  tryCatch(deid_read_zip_entry(path, listing$Name[[hit[[1L]]]]), error = function(e) NULL)
}

deid_tag <- function(xml, tag) {
  pat <- paste0("<", tag, "(?:\\s[^>]*)?>([\\s\\S]*?)</", tag, ">")
  m <- regexec(pat, xml, perl = TRUE)
  hit <- regmatches(xml, m)[[1L]]
  if (length(hit) < 2L) {
    return(NA_character_)
  }
  hit[[2L]]
}

deid_scan_xlsx <- function(path, root, rules) {
  rel <- deid_rel(path, root)
  xml <- deid_core_xml(path)
  if (!is.character(xml)) {
    return(data.frame(
      File = rel, Line = NA_integer_, Rule = "XLSX-CORE", Excerpt = "",
      Message = "Workbook is missing docProps/core.xml.",
      stringsAsFactors = FALSE
    ))
  }
  creator <- deid_tag(xml, "dc:creator")
  modified <- deid_tag(xml, "cp:lastModifiedBy")
  rows <- list()
  if (!identical(creator, "OpenSDTM-R")) {
    rows[[length(rows) + 1L]] <- data.frame(
      File = rel, Line = NA_integer_, Rule = "XLSX-CREATOR",
      Excerpt = if (is.na(creator)) "" else creator,
      Message = "Workbook creator must be OpenSDTM-R.",
      stringsAsFactors = FALSE
    )
  }
  if (!identical(modified, "OpenSDTM-R")) {
    rows[[length(rows) + 1L]] <- data.frame(
      File = rel, Line = NA_integer_, Rule = "XLSX-MODIFIED",
      Excerpt = if (is.na(modified)) "" else modified,
      Message = "Workbook lastModifiedBy must be OpenSDTM-R.",
      stringsAsFactors = FALSE
    )
  }
  lines <- strsplit(xml, "\r\n|\n|\r", perl = TRUE)[[1L]]
  content_hits <- deid_frame_from_lines(lines, seq_along(lines), rules)
  if (nrow(content_hits)) {
    content_hits$File <- rel
    content_hits$Message <- paste("Workbook core.xml:", content_hits$Message)
    rows[[length(rows) + 1L]] <- content_hits
  }
  if (!length(rows)) {
    return(deid_empty())
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

deid_xlsx_files <- function(root) {
  roots <- file.path(root, c("metadata", "data", "output"))
  roots <- roots[dir.exists(roots)]
  files <- unlist(lapply(roots, function(dir) {
    list.files(dir, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  }), use.names = FALSE)
  if (is.null(files) || !length(files)) {
    return(character(0))
  }
  files <- as.character(files)
  files <- files[!grepl("(^|[\\\\/])~\\$", basename(files))]
  files[file.exists(files)]
}

deid_bind <- function(parts) {
  parts <- parts[vapply(parts, function(df) is.data.frame(df) && nrow(df) > 0L, logical(1))]
  if (!length(parts)) {
    return(deid_empty())
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  key <- paste(out$File, out$Line, out$Rule, out$Excerpt, sep = "\r")
  out <- out[!duplicated(key), , drop = FALSE]
  out <- out[order(out$File, out$Line, out$Rule), , drop = FALSE]
  rownames(out) <- NULL
  out
}

deid_report <- function(result) {
  status <- if (isTRUE(result$passed)) "PASS" else "FAIL"
  literals <- result$denylist_literals
  patterns <- result$denylist_patterns
  if (is.null(literals) || length(literals) != 1L || is.na(literals)) {
    literals <- 0L
  }
  if (is.null(patterns) || length(patterns) != 1L || is.na(patterns)) {
    patterns <- 0L
  }
  cat(
    "De-identification audit: ", status, "\n",
    "Text files scanned: ", result$files_scanned, "\n",
    "Workbooks scanned: ", result$xlsx_scanned, "\n",
    "Private denylist literals: ", literals, "\n",
    "Private denylist patterns: ", patterns, "\n",
    "Findings: ", nrow(result$findings), "\n",
    sep = ""
  )
  if (nrow(result$findings)) {
    show <- utils::head(result$findings, 20L)
    for (i in seq_len(nrow(show))) {
      cat(
        show$File[[i]], ":", show$Line[[i]], " ", show$Rule[[i]], " ",
        show$Message[[i]], "\n",
        sep = ""
      )
    }
  }
  invisible(result)
}

run_deid_audit <- function(root = get_project_root()) {
  if (length(root) != 1L || is.na(root) || !nzchar(root) || !dir.exists(root)) {
    stop("root must be an existing project directory.")
  }
  rules <- deid_rules()
  rules$any <- deid_compile(rules)
  text_files <- deid_text_files(root)
  xlsx_files <- deid_xlsx_files(root)
  text_hits <- lapply(text_files, deid_scan_text, root = root, rules = rules)
  xlsx_hits <- lapply(xlsx_files, deid_scan_xlsx, root = root, rules = rules)
  findings <- deid_bind(c(text_hits, xlsx_hits))
  result <- list(
    passed = nrow(findings) == 0L,
    files_scanned = length(text_files),
    xlsx_scanned = length(xlsx_files),
    denylist_literals = if (is.null(rules$denylist_literals)) 0L else rules$denylist_literals,
    denylist_patterns = if (is.null(rules$denylist_patterns)) 0L else rules$denylist_patterns,
    findings = findings
  )
  deid_report(result)
  result
}

.is_direct_deid <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (!length(file_args)) {
    return(FALSE)
  }
  grepl("08_deid_audit\\.R$", sub("^--file=", "", file_args[[1L]]))
}

if (.is_direct_deid()) {
  options(warn = 1)
  audit <- run_deid_audit()
  quit(save = "no", status = if (isTRUE(audit$passed)) 0L else 1L)
}
