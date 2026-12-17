# Installs the app's R dependencies at fixed versions inside the container.
#
# CRAN packages come from the dated Posit Package Manager snapshot that the
# rocker/r-ver base image is configured with. Packages that must be newer than
# that snapshot, and the GitHub-only packages, are installed from exact source
# archives. GitHub archives come from codeload.github.com, which does not use
# the GitHub API, so builds are not subject to its anonymous rate limit
# (60 requests per hour, shared by everyone behind the same network address).

options(Ncpus = max(1L, parallel::detectCores()), timeout = 600)

cran <- c(
  # app
  "shiny", "bslib", "DT", "ggplot2", "plotly", "dplyr", "tidyr", "data.table",
  "markdown", "jsonlite", "gamlss", "gamlss.dist", "gamlss.data",
  # gamlssTools imports
  "tibble", "foreach", "boot", "pracma", "purrr", "zoo", "ggrepel", "scales",
  "rlang", "ggnewscale",
  # gamlss2 / gamlss2charts imports (distributions3 is installed below)
  "Formula", "mvtnorm", "mgcv"
)

installed <- function() rownames(installed.packages())

install.packages(setdiff(cran, installed()))
failed <- setdiff(cran, installed())
if (length(failed)) stop("CRAN package(s) failed to install: ", paste(failed, collapse = ", "))

# install a source archive from the first URL that works
install_archive <- function(name, urls, label) {
  tf <- tempfile(fileext = ".tar.gz")
  ok <- FALSE
  for (u in urls) {
    for (attempt in 1:3) {
      ok <- !inherits(tryCatch(utils::download.file(u, tf, mode = "wb", quiet = TRUE),
                               error = function(e) e, warning = function(w) w), "condition") &&
        file.size(tf) > 0
      if (ok) break
      Sys.sleep(5 * attempt)
    }
    if (ok) break
  }
  if (!ok) stop("could not download ", name, " from ", paste(urls, collapse = " or "))
  src <- tempfile("src")
  utils::untar(tf, exdir = src)
  pkg_dir <- list.dirs(src, recursive = FALSE)[1]
  status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", shQuote(pkg_dir)))
  if (status != 0 || !name %in% installed()) stop(name, " failed to install from ", label)
  message(sprintf("installed %-14s %s", name, label))
}

# gamlss2 needs distributions3 >= 0.3.0 (August 2026), newer than the snapshot
install_archive("distributions3", c(
  "https://cran.r-project.org/src/contrib/Archive/distributions3/distributions3_0.3.0.tar.gz",
  "https://codeload.github.com/cran/distributions3/tar.gz/refs/tags/0.3.0"
), "0.3.0")

github <- function(name, repo, sha) {
  install_archive(name, sprintf("https://codeload.github.com/%s/tar.gz/%s", repo, sha),
                  paste0(repo, "@", substr(sha, 1, 7)))
}

github("gamlss2",       "gamlss-dev/gamlss2",    Sys.getenv("GAMLSS2_SHA"))
github("gamlss2charts", "megardn/gamlss2charts", Sys.getenv("GAMLSS2CHARTS_SHA"))
github("gamlssTools",   "BGDlab/gamlssTools",    Sys.getenv("GAMLSSTOOLS_SHA"))
