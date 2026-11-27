#' Install a set of R packages safely
#'
#' Checks which packages are already installed, checks whether the remaining
#' ones are available, shows the plan, asks for confirmation, and then
#' installs only the available packages with `pak`. If the combined
#' installation fails (e.g. because one package does not build), the packages
#' are retried one by one, so a single broken package does not block the rest.
#'
#' @section When to use (and when not to):
#' This function is for **restoring a personal R library after upgrading R**.
#' A new minor version of R (e.g. 4.5 -> 4.6) starts with an empty package
#' library, and you want as many of your usual packages back as possible,
#' fast. In that situation, 150 installed packages plus a list of 6 failures
#' to deal with later is better than nothing installed at all.
#'
#' It deliberately **trades consistency for completeness**: packages that
#' are unavailable or fail to build are skipped, and the rest are installed
#' anyway. This is the opposite of what [pak::pkg_install()] does on purpose.
#' pak resolves the whole request as one consistent set of versions and
#' installs nothing if any part of it fails, so you never end up with a
#' silently incomplete or mixed library.
#'
#' **Do not use this function for projects or deployments.** There, a
#' missing package should be an error, not a skipped line in a report, and
#' package versions should be recorded and reproducible. Use [pak::pkg_install()]
#' directly, `renv`, or [pak::lockfile_create()] / [pak::lockfile_install()]
#' instead.
#'
#' Availability means: CRAN packages are listed in the configured CRAN
#' repository, and GitHub packages point to a reachable repository. A package
#' can be available and still fail to install (e.g. missing system
#' requirements); it is then reported as `"failed"`.
#'
#' @param pkgs Character vector of packages. Use plain names for CRAN packages
#'   (`"dplyr"`) and `"owner/repo"` for GitHub packages (`"ddauber/r4np"`).
#'   For GitHub packages, the repository name is assumed to be the package
#'   name.
#' @param ask Logical. If `TRUE`, shows the plan and asks for confirmation
#'   before installing. Defaults to `TRUE` in interactive sessions. Answering
#'   "no" installs nothing, which makes it a dry run.
#' @param upgrade Logical. Passed to [pak::pkg_install()]. If `FALSE`
#'   (default), already installed dependencies are not upgraded.
#'
#' @return Invisibly, a list with three character vectors, each containing
#'   only packages from `pkgs`:
#'   * `installed`: packages newly installed by this call.
#'   * `already_installed`: packages that were installed before the call.
#'   * `not_installed`: packages that are not installed, named by the reason:
#'     `"unavailable"`, `"failed"`, or `"declined"` (you answered "no").
#'
#' @seealso [install_essentials()] and [install_favourites()] for my
#'   personal package catalogue.
#'
#' @examples
#' \dontrun{
#' res <- install_pkgs(c("dplyr", "ggplot2", "ddauber/r4np"))
#' res$not_installed
#' }
#'
#' @export
install_pkgs <- function(pkgs, ask = interactive(), upgrade = FALSE) {
  if (!is.character(pkgs) || length(pkgs) == 0 || anyNA(pkgs)) {
    stop("`pkgs` must be a non-empty character vector.", call. = FALSE)
  }
  stopifnot(is.logical(ask), length(ask) == 1, !is.na(ask))
  pkgs <- unique(trimws(pkgs))

  # 1. Plan: what is already there, what can be installed --------------------
  message("Checking ", length(pkgs), " packages...")
  present <- is_installed(pkgs)
  missing <- pkgs[!present]
  available <- check_availability(missing)
  to_install <- missing[available]
  unavailable <- missing[!available]

  message("  Already installed: ", sum(present))
  message("  Will install:      ", length(to_install), format_list(to_install))
  message("  Unavailable:       ", length(unavailable), format_list(unavailable))

  result <- function(installed = character(), failed = character(),
                     declined = character()) {
    not_installed <- c(
      label(unavailable, "unavailable"),
      label(failed, "failed"),
      label(declined, "declined")
    )
    invisible(list(
      installed = pkg_name(installed),
      already_installed = pkg_name(pkgs[present]),
      not_installed = not_installed
    ))
  }

  if (length(to_install) == 0) {
    message("Nothing to install.")
    return(result())
  }

  # 2. Confirm ------------------------------------------------------------------
  if (ask) {
    answer <- confirm(paste0("Install ", length(to_install), " package(s)?"))
    if (!isTRUE(answer)) {
      message("Nothing installed.")
      return(result(declined = to_install))
    }
  }

  # 3. Install ------------------------------------------------------------------
  ok <- try_install(to_install, upgrade)

  # A single failing package makes pak abort the whole set, so fall back to
  # installing packages one at a time.
  if (!ok && length(to_install) > 1) {
    message("Batch installation failed. Retrying packages individually...")
    for (ref in to_install[!is_installed(to_install)]) {
      try_install(ref, upgrade)
    }
  }

  # 4. Report -------------------------------------------------------------------
  done <- is_installed(to_install)
  res <- result(installed = to_install[done], failed = to_install[!done])

  message(
    "Done: ", length(res$installed), " installed, ",
    length(res$already_installed), " already installed, ",
    length(res$not_installed), " not installed."
  )
  if (any(!done)) {
    message("Failed to install: ", paste(to_install[!done], collapse = ", "))
  }

  res
}

# Helpers -------------------------------------------------------------------

# Package name from a pak reference, e.g. "ddauber/aop" -> "aop".
pkg_name <- function(refs) {
  sub("@.*$", "", sub("^.*/", "", refs))
}

confirm <- function(question) {
  utils::askYesNo(question)
}

label <- function(refs, reason) {
  stats::setNames(pkg_name(refs), rep(reason, length(refs)))
}

format_list <- function(refs) {
  if (length(refs) == 0) "" else paste0(" (", paste(refs, collapse = ", "), ")")
}

is_github_ref <- function(refs) {
  grepl("/", refs, fixed = TRUE)
}

is_installed <- function(refs) {
  vapply(
    pkg_name(refs),
    function(p) nzchar(system.file(package = p)),
    logical(1),
    USE.NAMES = FALSE
  )
}

try_install <- function(refs, upgrade = FALSE) {
  tryCatch(
    {
      pak::pkg_install(refs, upgrade = upgrade, ask = FALSE)
      TRUE
    },
    error = function(e) {
      message("  Installation error: ", conditionMessage(e))
      FALSE
    }
  )
}

# Returns a logical vector: is each reference installable?
check_availability <- function(refs) {
  available <- logical(length(refs))
  gh <- is_github_ref(refs)

  # CRAN packages: look them up in the configured repositories.
  if (any(!gh)) {
    repos <- getOption("repos")
    if (is.null(repos) || any(repos == "@CRAN@")) {
      repos <- c(CRAN = "https://cloud.r-project.org")
    }
    cran_pkgs <- tryCatch(
      rownames(utils::available.packages(repos = repos)),
      error = function(e) character()
    )
    if (length(cran_pkgs) == 0) {
      stop(
        "Could not reach CRAN (", paste(repos, collapse = ", "), "). ",
        "Check your internet connection and try again.",
        call. = FALSE
      )
    }
    available[!gh] <- refs[!gh] %in% cran_pkgs
  }

  # GitHub packages: check that the repository exists (follows redirects for
  # renamed or transferred repositories).
  if (any(gh)) {
    available[gh] <- vapply(refs[gh], github_repo_exists, logical(1))
  }

  available
}

github_repo_exists <- function(ref) {
  repo <- sub("@.*$", "", ref)
  status <- tryCatch(
    attr(curlGetHeaders(paste0("https://github.com/", repo)), "status"),
    error = function(e) NA_integer_
  )
  isTRUE(status == 200L)
}
