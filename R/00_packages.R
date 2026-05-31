# 00_packages.R

source("R/00_config.R")

missing_packages <- REQUIRED_PACKAGES[
  !vapply(REQUIRED_PACKAGES, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Install missing packages, then rerun: install.packages(c(",
    paste(sprintf('"%s"', missing_packages), collapse = ", "),
    "))",
    call. = FALSE
  )
}

invisible(lapply(REQUIRED_PACKAGES, library, character.only = TRUE))

if (!file.exists("run_all.R") || !dir.exists("R") || !dir.exists("data/raw")) {
  stop("Run scripts from the repository root: population_downscaling/", call. = FALSE)
}

path <- function(...) file.path(...)

ensure_dir <- function(x) {
  dir.create(x, showWarnings = FALSE, recursive = TRUE)
  invisible(x)
}

ensure_dir("data/intermediate")
ensure_dir("data/output")
ensure_dir("data/external/wpp")

message("Packages loaded. Working directory: ", normalizePath(".", winslash = "/"))
