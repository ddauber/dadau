
<!-- README.md is generated from README.Rmd. Please edit that file -->

# dadau

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

This is my personal R package toolbox with random functions, half-baked
ideas and experiments. Use it with caution if you must.

## Installation

You can install the development version of `dadau` like so:

``` r
remotes::install_github("ddauber/dadau")
# or
pak::pkg_install("ddauber/dadau")
```

## Usage

Restore my package library after upgrading R (checks availability first and
asks before installing):

``` r
dadau::install_essentials()                      # right after upgrading R
dadau::install_favourites(keyword = "generative-art") # on demand
dadau::install_pkgs(c("dplyr", "ddauber/r4np"))  # any list of packages
```

Search my catalogue of favourite packages (stored in
`inst/extdata/favourites.csv`):

``` r
dadau::favourites("sankey")                      # search all columns
dadau::favourites(c("map", "interactive"))       # all terms must match
dadau::favourites(keyword = "ggplot2", installed = FALSE)
dadau::favourite_keywords()                      # browse categories
```
