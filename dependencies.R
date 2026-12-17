# PACKAGES -------------------------------------------------------------------
#
# gamlssTools and gamlss2charts must be the dev branches: out-of-sample scoring
# (score_centiles(batch_term = ...)) is not in the released versions.
#
#   install.packages(c("shiny", "bslib", "DT", "ggplot2", "plotly", "dplyr", "tidyr",
#                      "data.table", "markdown", "gamlss", "remotes"))
#   remotes::install_github("gamlss-dev/gamlss2@f34c74275db05bc3194ebea964f009eb87ab1f4d")
#   remotes::install_github("megardn/gamlss2charts@8ce31665a4fe8ffcdd7fd4686ace96c626dbbf31")
#   remotes::install_github("BGDlab/gamlssTools@6a3793554a253f3cccbb86493c3f47c30c33ff82")

required_packages <- c("shiny", "bslib", "DT", "ggplot2", "plotly", "dplyr", "tidyr",
                       "data.table", "jsonlite", "markdown", "gamlss", "gamlssTools", "gamlss2",
                       "gamlss2charts")

missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                              logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Missing packages: ", paste(missing_packages, collapse = ", "),
       ". See the installation notes at the top of dependencies.R.", call. = FALSE)
}

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(ggplot2)
  library(plotly)
  library(gamlss)
  library(gamlssTools)
})

# gamlssTools (from 14 December 2026) removes the batch itself and hands the
# rebuilt parameters to gamlss2charts' predict_score() list method, which only
# the megardn/gamlss2charts@8ce3166 build provides. Check here rather than fail
# part-way through a run.
g2c_list <- utils::getS3method("predict_score", "list",
                               envir = asNamespace("gamlss2charts"), optional = TRUE)
if (is.null(g2c_list) || !all(c("which.params", "scale") %in% names(formals(g2c_list)))) {
  stop("The installed gamlss2charts (", as.character(utils::packageVersion("gamlss2charts")),
       ") lacks the predict_score() list method that gamlssTools now uses for new batches. ",
       "Install the build gamlssTools pins:\n",
       "  remotes::install_github('megardn/gamlss2charts@8ce31665a4fe8ffcdd7fd4686ace96c626dbbf31')",
       call. = FALSE)
}

if (!"batch_term" %in% names(formals(gamlssTools::score_centiles)) ||
    !"predict_params" %in% getNamespaceExports("gamlssTools")) {
  stop("This app needs gamlssTools with predict_params() (dev branch, December 2026 or later): ",
       "remotes::install_github('BGDlab/gamlssTools@6a3793554a253f3cccbb86493c3f47c30c33ff82', dependencies = FALSE, upgrade = 'never')", call. = FALSE)
}

# COMPATIBILITY CHECK --------------------------------------------------------
# gamlss2charts::predict_score() fits a small gamlss2 model with the population
# parameters as offsets and adds predict(type = "link") back onto them. Newer
# gamlss2 releases include the offsets in that prediction, so they are counted
# twice and every new-batch centile collapses to ~0 or ~1. Refuse to run
# rather than return wrong scores.
gamlss2_offsets_ok <- function() {
  d <- data.frame(y = c(9.2, 10.4, 9.9, 10.8, 9.5, 10.1, 10.6, 9.4, 10.2, 9.8),
                  mu = 10, sigma = 0)
  fit <- NULL
  utils::capture.output(fit <- suppressWarnings(
    gamlss2::gamlss2(y ~ offset(mu) | offset(sigma), data = d, family = "NO")))
  shift <- stats::predict(fit, newdata = d, type = "link")
  abs(mean(shift[, 1])) < 1   # a shift near 0, not the offset (10) plus a shift
}

if (!isTRUE(tryCatch(gamlss2_offsets_ok(), error = function(e) FALSE))) {
  stop("The installed gamlss2 (", as.character(utils::packageVersion("gamlss2")),
       ") is not compatible with gamlss2charts: offsets would be counted twice and ",
       "out-of-sample centiles would be wrong. Install the gamlss2 commit that ",
       "gamlss2charts was written against:\n",
       "  remotes::install_github('gamlss-dev/gamlss2@f34c74275db05bc3194ebea964f009eb87ab1f4d')\n",
       "then restart R.", call. = FALSE)
}
