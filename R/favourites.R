#' Search my catalogue of favourite R packages
#'
#' My package catalogue is both the list of packages I install after
#' upgrading R and a memory aid for packages I use rarely (e.g. that one
#' visualisation package for a conference poster). `favourites()` searches
#' and filters it.
#'
#' The catalogue lives in `inst/extdata/favourites.csv` with the columns:
#' * `package`: CRAN name or `"owner/repo"` for GitHub packages.
#' * `group`: the heading the package is listed under.
#' * `install`: one of three tiers:
#'   * `"essential"`: installed by [install_essentials()] right after
#'     upgrading R.
#'   * `"favourite"`: installed on demand with [install_favourites()].
#'   * `"remember"`: kept in the catalogue only, never installed by these
#'     functions.
#' * `keywords`: a few keywords separated by `"; "`. See
#'   [favourite_keywords()] for the full list.
#' * `note`: what the package does or why I liked it.
#'
#' @param search Optional character vector of search terms. Each term is
#'   matched, ignoring case, against all text columns (`package`, `group`,
#'   `keywords`, `note`).
#' @param match `"all"` (default): a package must match every search term.
#'   `"any"`: a package must match at least one.
#' @param group Optional. Keep only packages whose group contains one of
#'   these strings (ignoring case), e.g. `"vis"`.
#' @param keyword Optional. Keep only packages that have all of these
#'   keywords (exact match, ignoring case), e.g. `c("maps", "interactive")`.
#' @param install Optional. Keep only packages with one of these install
#'   values: `"essential"`, `"favourite"`, `"remember"`.
#' @param installed Optional logical. `TRUE` keeps only packages installed on
#'   this machine, `FALSE` only those that are not.
#'
#' @return A data frame with the columns `package`, `group`, `keywords`,
#'   `install`, `installed`, and `note`, one row per matching package.
#'
#' @seealso [favourite_keywords()], [install_essentials()],
#'   [install_favourites()]
#'
#' @examples
#' favourites("sankey")
#' favourites(c("map", "interactive"))
#' favourites(c("waffle", "mosaic"), match = "any")
#' favourites(keyword = "ggplot2", installed = FALSE)
#' favourites(group = "missing")
#'
#' @export
favourites <- function(search = NULL, match = c("all", "any"), group = NULL,
                       keyword = NULL, install = NULL, installed = NULL) {
  match <- match.arg(match)
  d <- favourites_data()
  keep <- rep(TRUE, nrow(d))

  if (length(search) > 0) {
    text <- tolower(paste(d$package, d$group, d$keywords, d$note, sep = " | "))
    hits <- vapply(
      tolower(search),
      function(term) grepl(term, text, fixed = TRUE),
      logical(nrow(d))
    )
    hits <- matrix(hits, nrow = nrow(d))
    keep <- keep & if (match == "all") rowSums(hits) == ncol(hits) else rowSums(hits) > 0
  }

  if (length(group) > 0) {
    keep <- keep & Reduce(`|`, lapply(tolower(group), function(g) {
      grepl(g, tolower(d$group), fixed = TRUE)
    }))
  }

  if (length(keyword) > 0) {
    kws <- split_keywords(d$keywords)
    keep <- keep & vapply(kws, function(k) all(tolower(keyword) %in% k), logical(1))
  }

  if (length(install) > 0) {
    keep <- keep & d$install %in% install
  }

  d <- d[keep, , drop = FALSE]
  d$installed <- is_installed(d$package)

  if (!is.null(installed)) {
    stopifnot(is.logical(installed), length(installed) == 1, !is.na(installed))
    d <- d[d$installed == installed, , drop = FALSE]
  }

  rownames(d) <- NULL
  d[, c("package", "group", "keywords", "install", "installed", "note")]
}

#' List the keywords used in my package catalogue
#'
#' Shows every keyword in the catalogue and how many packages use it, so
#' you can browse by category with `favourites(keyword = ...)`.
#'
#' @return A data frame with the columns `keyword` and `n`, sorted by `n`.
#'
#' @seealso [favourites()]
#'
#' @examples
#' favourite_keywords()
#' favourites(keyword = "generative-art")
#'
#' @export
favourite_keywords <- function() {
  counts <- table(unlist(split_keywords(favourites_data()$keywords)))
  d <- data.frame(keyword = names(counts), n = as.integer(counts))
  d <- d[order(-d$n, d$keyword), , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' Install my essential R packages
#'
#' Installs the packages marked `"essential"` in my catalogue (see
#' [favourites()]): the ones I need right after upgrading R. A thin wrapper
#' around [install_pkgs()], so packages are checked for availability first,
#' you are asked to confirm, and failures do not block the rest.
#'
#' This is for restoring my personal library after an R upgrade. Do not use
#' it for projects or deployments (see [install_pkgs()]).
#'
#' @inheritParams install_pkgs
#' @inherit install_pkgs return
#'
#' @seealso [install_favourites()] to install further packages on demand.
#'
#' @examples
#' \dontrun{
#' res <- install_essentials()
#' res$not_installed
#' }
#'
#' @export
install_essentials <- function(ask = interactive(), upgrade = FALSE) {
  d <- favourites_data()
  install_pkgs(d$package[d$install == "essential"], ask = ask, upgrade = upgrade)
}

#' Install favourite R packages on demand
#'
#' Installs packages from my catalogue that match a search, e.g. all
#' generative art packages before making a poster. Takes the same search
#' and filter arguments as [favourites()]. Packages marked `"remember"` are
#' never installed. Without any search or filter, installs every
#' `"essential"` and `"favourite"` package.
#'
#' A thin wrapper around [install_pkgs()], so packages are checked for
#' availability first, you are asked to confirm, and failures do not block
#' the rest. Do not use it for projects or deployments (see
#' [install_pkgs()]).
#'
#' @inheritParams favourites
#' @inheritParams install_pkgs
#' @inherit install_pkgs return
#'
#' @seealso [favourites()] to preview what would be installed,
#'   [install_essentials()].
#'
#' @examples
#' \dontrun{
#' install_favourites(keyword = "generative-art")
#' install_favourites(group = "maps")
#' install_favourites("sankey")
#' install_favourites() # everything except "remember"
#' }
#'
#' @export
install_favourites <- function(search = NULL, match = c("all", "any"),
                               group = NULL, keyword = NULL,
                               ask = interactive(), upgrade = FALSE) {
  d <- favourites(search = search, match = match, group = group,
                  keyword = keyword, install = c("essential", "favourite"))
  if (nrow(d) == 0) {
    message("No packages in the catalogue match your search.")
    return(invisible(list(
      installed = character(),
      already_installed = character(),
      not_installed = character()
    )))
  }
  install_pkgs(d$package, ask = ask, upgrade = upgrade)
}

# Helpers -------------------------------------------------------------------

favourites_data <- function() {
  path <- system.file("extdata", "favourites.csv", package = "dadau",
                      mustWork = TRUE)
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = character(),
                  encoding = "UTF-8")
}

split_keywords <- function(x) {
  lapply(strsplit(tolower(x), ";", fixed = TRUE), trimws)
}
