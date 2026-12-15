# Portable launcher for the OpenSDTM-R Shiny studio.
# Rscript scripts/launch_shiny.R --port 3838 --host 127.0.0.1 --launch-browser true

.find_launch_root <- function() {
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
      if (file.exists(file.path(cur, "app", "app.R")) &&
          file.exists(file.path(cur, "R", "00_utils.R"))) {
        return(cur)
      }
      parent <- dirname(cur)
      if (identical(parent, cur)) {
        break
      }
      cur <- parent
    }
  }
  stop("Cannot locate the project root.")
}

.parse_launch_bool <- function(value, flag) {
  token <- tolower(trimws(as.character(value)))
  if (token %in% c("true", "t", "yes", "y", "1")) {
    return(TRUE)
  }
  if (token %in% c("false", "f", "no", "n", "0")) {
    return(FALSE)
  }
  stop(flag, " expects true or false.")
}

parse_launch_args <- function(args) {
  out <- list(
    port = 3838L,
    host = "127.0.0.1",
    launch_browser = TRUE
  )
  if (!length(args)) {
    return(out)
  }
  flags <- c("--port", "--host", "--launch-browser")
  i <- 1L
  while (i <= length(args)) {
    key <- args[[i]]
    if (!key %in% flags) {
      stop("Unknown argument: ", key)
    }
    if (i == length(args) || startsWith(args[[i + 1L]], "--")) {
      stop("Missing value for ", key)
    }
    value <- args[[i + 1L]]
    if (key == "--port") {
      port <- suppressWarnings(as.integer(value))
      if (length(port) != 1L || is.na(port) || port < 1L || port > 65535L) {
        stop("--port expects an integer from 1 to 65535.")
      }
      out$port <- port
    } else if (key == "--host") {
      host <- trimws(value)
      if (!nzchar(host)) {
        stop("--host expects a non-empty address.")
      }
      out$host <- host
    } else if (key == "--launch-browser") {
      out$launch_browser <- .parse_launch_bool(value, "--launch-browser")
    }
    i <- i + 2L
  }
  out
}

launch_shiny_studio <- function(port = 3838L, host = "127.0.0.1",
                                launch_browser = TRUE, root = .find_launch_root()) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("The shiny package is required to launch the studio.")
  }
  app_dir <- file.path(root, "app")
  if (!file.exists(file.path(app_dir, "app.R"))) {
    stop("Cannot find app/app.R under the project root.")
  }
  shiny::runApp(
    appDir = app_dir,
    host = host,
    port = as.integer(port),
    launch.browser = isTRUE(launch_browser)
  )
}

.is_direct_launch <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  if (!length(file_args)) {
    return(FALSE)
  }
  grepl("launch_shiny\\.R$", sub("^--file=", "", file_args[[1L]]))
}

if (.is_direct_launch()) {
  options(warn = 1)
  opts <- parse_launch_args(commandArgs(trailingOnly = TRUE))
  launch_shiny_studio(
    port = opts$port,
    host = opts$host,
    launch_browser = opts$launch_browser
  )
}
