#' Install My Favourite R Packages
#'
#' This function installs a curated list of R packages that support my
#' work in teaching, statistical modelling, data visualisation, reproducible
#' research, package development, and generative art. It uses the `pak`
#' package for fast, dependency-aware installation.
#'
#' If `full = FALSE` (default), it installs only a minimal core set of packages
#' needed for most of my day-to-day workflows. If `full = TRUE`, it
#' installs the entire extended library, including visualisation extensions,
#' advanced modelling tools, and creative packages.
#'
#' The list includes both CRAN and GitHub packages, including my own
#' packages: `r4np`, `aop`, `tidycomp`, and `pkginspectr`.
#'
#' @param full Logical. If `TRUE`, installs the full library (including
#'   experimental and rarely used packages). If `FALSE`, installs only the
#'   core packages. Defaults to `FALSE`.
#'
#' @return Invisibly returns the list of packages installed.
#'
#' @examples
#' \dontrun{
#' # Install core packages only
#' install_favourites()
#'
#' # Install full environment
#' install_favourites(full = TRUE)
#' }
#'
#' @export
install_favourites <- function(all = FALSE) {
  # Install pak to run next steps
  utils::install.packages("pak", repos = "https://cloud.r-project.org")

  core_pkgs <- c(
    # R package development
    "cli", # Command line interfaces
    "covr", # Code coverage for packages
    "devtools", # Package development tools
    "gtExtras", # Extras for beautiful 'gt' tables
    "roxygen2", # Roxygen documentation
    "testthat", # Unit testing framework
    "bench", # Benchmark R expressions
    "microbenchmark", # High precision benchmarking

    # Data analysis
    "correlation", # Compute and visualise correlations
    "effectsize", # Effect sizes for statistical models
    "janitor", # Data cleaning
    "lavaan", # SEM and CFA
    "naniar", # Missing data visualisation
    "performance", # Model quality assessment
    "psych", # Psychometrics: Cronbach’s alpha, descriptives
    "pwr", # Power analysis
    "sem", # Structural equation modelling
    "semPlot", # Visualise SEM/CFA
    "semTools", # SEM helpers (e.g. parceling)
    "skimr", # Quick summary statistics
    "stopwords", # Stopword lists
    "tidymodels", # Machine learning using tidy principles
    "tidytext", # Text mining with tidy tools
    "tidyverse", # Core tidyverse packages
    "UpSetR", # Visualise set intersections

    # Data visualisation
    "ggdist", # Distributions in ggplot2
    "ggforce", # Extended ggplot2 geoms
    "ggmosaic", # Mosaic plots
    "ggraph", # Graph/network ggplot interface
    "ggridges", # Ridge density plots
    "scales", # Control ggplot axis scales
    "tidytuesdayR", # Load TidyTuesday data

    # Teaching / Reporting
    "gt", # Grammar of tables
    "gtExtras", # Add-ons for gt tables
    "learnr", # Interactive R tutorials
    "quarto", # Publishing system
    "qrcode", # QR code generation
    "remedy", # RStudio add-ins for markdown
    "reprex", # Reproducible examples

    # Utils
    "here", # Relative paths

    # Daniel's packages
    "ddauber/r4np", # R for Non-programmers book
    "ddauber/tidycomp", # Group comparisons
    "ddauber/aop", # Colour palettes
    "ddauber/pkginspectr" # R package structure diagnostics
  )

  additional_pkgs <- c(
    # Generative art and visualisation
    "ambient", # Generative Art package to create noise patterns
    "djnavarro/jasmines", # Versatile generative art package
    "paezha/truchet", # Generative Art, Mosaics
    "nrennie/aRt", # Generative Art, all different kinds of shapes
    "coolbutuseless/ggblur", # Blur effect for geoms in ggplot2
    "particles", # Generative art to create particles
    "figpatch", # Allows adding pictures to plots. Works like 'patchwork'

    # Missing data handling
    "Amelia", # Imputation of missing data
    "mi", # Imputation of missing data
    "mice", # Multiple imputation via chained equations
    "missForest", # Imputation using random forest
    "simputation", # Imputation of missing data
    "VIM", # Visualisation of missing/imputed values

    # Statistical modelling and diagnostics
    "bmem", # Power analysis for mediation models
    "caret", # Classification and regression training
    "correlationfunnel", # EDA for machine learning and regression
    "corrplot", # Visualise correlation matrices
    "countrycode", # Convert country names/codes
    "crosstable", # Easy cross-tabulations
    "effsize", # Compute effect sizes
    "exact2x2", # McNemar exact test
    "factoextra", # Visualise factor analysis
    "FactoMineR", # Perform factor analysis
    "FSA", # Post-hoc test for Kruskal-Wallis (Dunn)
    "GPArotation", # Factor rotation (used in EFA)
    "gmodels", # Modelling utilities
    "Hmisc", # Graphics, power analysis, imputation, etc.
    "lm.beta", # Standardised coefficients
    "lmtest", # Diagnostic tests for regressions
    "MBESS", # McDonald's Omega (used by Hayes)
    "mctest", # Multicollinearity testing
    "mifa", # Imputation for factor analysis
    "MVN", # Multivariate normality tests
    "naivebayes", # Naive Bayes algorithm
    "neuralnet", # Neural network training
    "ppcor", # Partial and semi-partial correlations

    "QuantPsyc", # Standardised regression
    "rcompanion", # Effect sizes for non-parametrics
    "rstatix", # Pipe-friendly statistical tests

    # Benchmarking and profiling
    "rbenchmark", # Lightweight benchmarking
    "tictoc", # Simple benchmarking via tic()/toc()

    # Table and report creation
    "apaTables", # APA style tables
    "flextable", # Word-friendly tables
    "formattable", # Conditional formatting for tables
    "huxtable", # Markdown tables
    "reactable", # Interactive, formatted tables
    "ztable", # Conditionally formatted tables

    # Graphics and plotting
    "cowplot", # Combine ggplots
    "datapasta", # Paste data as tribble
    "DataExplorer", # Quick EDA visualisation
    "DiagrammeR", # Graph visualisation via GraphViz
    "esquisse", # ggplot GUI add-in
    "figpatch", # Image + plot composition
    "flexdashboard", # Interactive dashboards
    "GGally", # Extension of ggplot2
    "ggalluvial", # Alluvial/Sankey-style plots
    "gganimate", # Animate ggplots
    "ggbeeswarm", # Swarm-style scatter plots
    "ggbump", # Rank bump charts

    "gghalves", # Half geoms (e.g. half-violin)
    "gghighlight", # Highlight ggplot layers
    "ggiraph", # Interactive ggplots
    "ggnetwork", # Network plotting with ggplot2
    "ggpattern", # Pattern fills for geoms
    "ggrepel", # Smart label repulsion
    "ggstream", # Streamgraphs
    "ggtext", # Markdown text in ggplot2
    "ggvis", # Interactive ggplot alternative
    "googleVis", # Google Chart visualisations
    "gridExtra", # Arrange multiple ggplots
    "patchwork", # Layout for combining plots
    "plotly", # Interactive plots
    "ragg", # High-quality plot rendering
    "rayshader", # 3D/2D shaded plots
    "RColorBrewer", # Colour palettes
    "see", # Easystats visualisation
    "showtext", # Load custom fonts
    "spiralize", # Spiral-based plotting
    "visdat", # Visualise structure of datasets
    "waffle", # Waffle charts
    "wordcloud", # Basic wordclouds
    "wordcloud2", # Shaped wordclouds
    "wesanderson", # Wes Anderson colour palettes
    "liamgilbey/ggwaffle", # GitHub: square pie charts
    "davidsjoberg/ggsankey", # GitHub: Sankey with ggplot

    # Mapping and spatial
    "OpenStreetMap", # OSM access
    "osmdata", # Structured OSM data
    "leaflet", # Interactive maps
    "maps", # Map outlines
    "mapproj", # Map projections
    "RgoogleMaps", # Static Google Maps
    "sf", # Spatial features
    "tmaptools", # Tools for spatial plotting

    # Text mining
    "quanteda", # Text analysis
    "rtweet", # Twitter API
    "textrecipes", # Preprocessing steps for text
    "tidytable", # Tidyverse-like interface to data.table
    "tm", # Classical text mining
    "topicmodels", # Topic modelling (e.g. LDA)
    "syuzhet", # Sentiment and plot arc extraction

    # Web/API/Automation
    "emayili", # Email sending
    "instaR", # Instagram API
    "openai", # Access OpenAI API
    "rsconnect", # RStudio Connect publishing
    "rtodoist", # Todoist API
    "tuber", # YouTube API
    "twitteR", # Twitter API (older)
    "mlverse/chattr", # GitHub: LLM chat interface

    # Productivity & utilities
    "available", # Check availability of package names
    "gender", # Gender by first name
    "influenceR", # Network node centrality
    "insight", # Introspect model objects
    "jpeg", # JPEG support
    "jsonlite", # JSON support
    "openxlsx", # XLSX support
    "officer", # Word/PowerPoint support
    "plyr", # Split-apply-combine (legacy)
    "png", # PNG support
    "yaml", # YAML parsing
    "XML", # XML parsing
    "xlsx", # XLSX legacy
    "styler", # Format code to tidyverse style
    "waldo" # Compare R objects
  )

  pkgs_to_install <- if (all) c(core_pkgs, additional_pkgs) else core_pkgs

  pak::pak(pkgs_to_install)

  invisible(pkgs_to_install)
}
