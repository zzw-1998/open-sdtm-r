# Install the packages listed in DESCRIPTION, then start the Shiny studio.
# R >= 4.3.0
#   Rscript scripts/setup_and_launch.R
#   Rscript scripts/setup_and_launch.R --port 3838 --host 127.0.0.1 --launch-browser true

.find_setup_root <- function() {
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
      if (file.exists(file.path(cur, "DESCRIPTION")) &&
          file.exists(file.path(cur, "app", "app.R"))) {
        return(cur)
      }
      parent <- dirname(cur)
      if (identical(parent, cur)) {
        break
      }
      cur <- parent
    }
  }
  stop("Cannot locate DESCRIPTION and app/app.R.")
}

.parse_dep_field <- function(text) {
  if (length(text) != 1L || is.na(text) || !nzchar(text)) {
    return(list())
  }
  parts <- strsplit(text, ",", fixed = TRUE)[[1L]]
  out <- list()
  for (part in parts) {
    part <- trimws(part)
    if (!nzchar(part)) {
      next
    }
    pkg <- sub("\\s*\\(.*$", "", part)
    pkg <- trimws(pkg)
    ver <- NA_character_
    hit <- regexec("\\(>=\\s*([0-9][^)]*)\\)", part)
    m <- regmatches(part, hit)[[1L]]
    if (length(m) >= 2L) {
      ver <- trimws(m[[2L]])
    }
    out[[length(out) + 1L]] <- list(package = pkg, version = ver)
  }
  out
}

.ensure_user_lib <- function() {
  lib <- Sys.getenv("R_LIBS_USER", unset = "")
  if (!nzchar(lib)) {
    lib <- path.expand(file.path("~", "R", paste0(R.version$platform, "-library"), paste(getRversion()[, 1:2], collapse = ".")))
  }
  if (!dir.exists(lib)) {
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  }
  if (dir.exists(lib)) {
    .libPaths(c(lib, .libPaths()))
  }
  libs <- .libPaths()
  writable <- libs[file.access(libs, 2L) == 0L]
  if (!length(writable)) {
    stop("No writable R library. Set R_LIBS_USER to a directory you can write.")
  }
  writable[[1L]]
}

opensdtm_system_packages <- function() {
  c(
    "build-essential",
    "libcurl4-openssl-dev",
    "libssl-dev",
    "libxml2-dev",
    "libuv1-dev"
  )
}

opensdtm_has_libuv <- function() {
  if (!nzchar(Sys.which("pkg-config"))) {
    return(FALSE)
  }
  status <- suppressWarnings(system2(
    "pkg-config",
    c("--exists", "libuv"),
    stdout = FALSE,
    stderr = FALSE
  ))
  identical(as.integer(status), 0L)
}

opensdtm_has_cmake <- function() {
  nzchar(Sys.which("cmake"))
}

# Bundled libuv is only for a machine with no libuv headers and with cmake.
# Setting the variable whenever cmake is missing, or whenever headers exist,
# makes fs try to compile its own libuv and fail.
opensdtm_configure_libuv <- function() {
  use_bundled <- !opensdtm_has_libuv() && opensdtm_has_cmake()
  if (use_bundled) {
    Sys.setenv(USE_BUNDLED_LIBUV = "1")
    message("pkg-config did not find libuv. USE_BUNDLED_LIBUV=1 because cmake is on PATH.")
  } else {
    Sys.unsetenv("USE_BUNDLED_LIBUV")
  }
  use_bundled
}

.pkg_too_old <- function(pkg, version) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    return(TRUE)
  }
  if (is.na(version) || !nzchar(version)) {
    return(FALSE)
  }
  packageVersion(pkg) < package_version(version)
}

install_opensdtm_deps <- function(root = .find_setup_root()) {
  if (getRversion() < "4.3.0") {
    stop("OpenSDTM-R requires R 4.3.0 or newer. This session is ", getRversion(), ".")
  }
  desc <- read.dcf(file.path(root, "DESCRIPTION"))
  deps <- c(.parse_dep_field(desc[1, "Imports"]), .parse_dep_field(desc[1, "Depends"]))
  deps <- Filter(function(dep) !identical(dep$package, "R"), deps)
  lib <- .ensure_user_lib()
  missing <- Filter(function(dep) .pkg_too_old(dep$package, dep$version), deps)
  if (!length(missing)) {
    message("R packages already satisfy DESCRIPTION.")
    return(invisible(TRUE))
  }
  pkgs <- vapply(missing, function(dep) dep$package, character(1))
  message("Installing: ", paste(pkgs, collapse = ", "))
  opensdtm_configure_libuv()
  notes <- character(0)
  withCallingHandlers(
    install.packages(pkgs, lib = lib, repos = "https://cloud.r-project.org"),
    warning = function(w) {
      notes <<- c(notes, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  still <- Filter(function(dep) .pkg_too_old(dep$package, dep$version), deps)
  if (length(still)) {
    libs <- paste(opensdtm_system_packages(), collapse = " ")
    detail <- if (length(notes)) paste(utils::head(notes, 4L), collapse = "\n") else ""
    stop(
      "Package installation failed for: ",
      paste(vapply(still, function(dep) dep$package, character(1)), collapse = ", "),
      ".\n",
      "On Debian or Ubuntu, install the system libraries and rerun this script:\n",
      "  sudo apt-get install -y ", libs, "\n",
      "fs uses libuv1-dev when pkg-config can find libuv. ",
      "The bundled libuv fallback is used only when those headers are missing and cmake is on PATH. ",
      "Install libuv1-dev, or install cmake if you cannot install libuv1-dev:\n",
      "  sudo apt-get install -y cmake\n",
      "curl needs libcurl4-openssl-dev. ",
      "A failed fs build also stops sass, bslib, shiny, DT, and plotly.\n",
      detail,
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.setup_direct <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_args <- grep("^--file=", args, value = TRUE)
  length(file_args) && grepl("setup_and_launch\\.R$", sub("^--file=", "", file_args[[1L]]))
}

if (.setup_direct()) {
  options(warn = 1)
  root <- .find_setup_root()
  install_opensdtm_deps(root)
  source(file.path(root, "scripts", "launch_shiny.R"), encoding = "UTF-8")
  launch_args <- commandArgs(trailingOnly = TRUE)
  if (!any(launch_args == "--launch-browser")) {
    launch_args <- c(launch_args, "--launch-browser", "false")
  }
  opts <- parse_launch_args(launch_args)
  message(sprintf(
    "OpenSDTM-R studio: http://%s:%s/?lang=en",
    opts$host, opts$port
  ))
  launch_shiny_studio(
    port = opts$port,
    host = opts$host,
    launch_browser = opts$launch_browser,
    root = root
  )
}
