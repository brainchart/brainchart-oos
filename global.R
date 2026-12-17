# BrainChart: out-of-sample centile estimation
#
# Copyright (c) 2026 the authors listed in CITATION.cff.
# Licensed under the Creative Commons Attribution-NonCommercial-NoDerivatives
# 4.0 International licence (CC BY-NC-ND 4.0); see LICENSE. Third-party R
# packages keep their own licences (THIRD_PARTY_LICENSES.txt in the container
# image), and the BrainChart models are not covered by this licence.

source("dependencies.R")
for (f in list.files("helpers", pattern = "\\.R$", full.names = TRUE)) source(f)

options(shiny.maxRequestSize = 500 * 1024^2, stringsAsFactors = FALSE)

# MODEL SOURCES --------------------------------------------------------------
# Models are listed from GitHub, a local folder or uploads (see
# helpers/sources.R). A folder of .rds files at default_local_dir, for example
# one bundled into the container, is listed automatically at start-up.

default_model_link <- Sys.getenv("BRAINCHART_MODEL_LINK",
                                 "https://github.com/BGDlab/sex_mod_braincharts/tree/main/models_to_share")
default_local_dir  <- Sys.getenv("BRAINCHART_MODEL_DIR", "models")

example_data_path <- "data/example_new_sites.csv"

# APPEARANCE -----------------------------------------------------------------

col_navy <- "#1F2A44"
col_teal <- "#1A9E95"
cmap_centile <- c("#3f7f93", "#7ba7b5", "#b8d1d9", "#f2f2f2", "#e8c0b5", "#d58a76", "#c25539")

app_theme <- bs_theme(
  version = 5,
  primary = col_teal,
  secondary = col_navy,
  base_font = font_collection("Source Sans Pro", "Helvetica Neue", "Arial", "sans-serif"),
  font_scale = 0.95
)

theme_set(
  theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0),
          legend.position = "bottom")
)

# guess which data column holds a given model variable
guess_column <- function(var, cols) {
  hit <- cols[tolower(cols) == tolower(var)]
  if (length(hit)) return(hit[1])
  aliases <- list(
    age = c("age", "age_years", "ageyears", "agetransformed", "age_days"),
    sex = c("sex", "gender"),
    study = c("study", "site", "scanner", "batch", "cohort")
  )
  for (a in names(aliases)) {
    if (tolower(var) %in% aliases[[a]]) {
      hit <- cols[tolower(cols) %in% aliases[[a]]]
      if (length(hit)) return(hit[1])
    }
  }
  ""
}

guess_id_column <- function(cols) {
  hit <- cols[grepl("^(participant|subject|sub|id|participant_id|subject_id)$", tolower(cols))]
  if (length(hit)) hit[1] else ""
}

# AGE AXIS -------------------------------------------------------------------
# Models fitted on log10(age in days) are plotted on that scale (so early
# development is not squeezed) but labelled in years. Set age_axis_years to
# FALSE to label the raw covariate instead.

age_axis_years <- TRUE
age_breaks_years <- c(0, 0.5, 1, 2, 5, 10, 20, 40, 60, 80, 100)

x_axis_spec <- function(x_var, xrange) {
  # logAge_days is log10 of post-conception age in days (birth = 280 days)
  to_x <- switch(x_var,
    logAge_days = function(y) log10(y * 365.25 + 280),
    age_days    = function(y) y * 365.25,
    NULL)
  if (!age_axis_years || is.null(to_x)) return(list(title = x_var))
  b <- to_x(age_breaks_years)
  keep <- b >= xrange[1] & b <= xrange[2]
  list(title = if (x_var == "logAge_days") "Age (years, log scale)" else "Age (years)",
       breaks = b[keep], labels = format(age_breaks_years[keep], drop0trailing = TRUE, trim = TRUE))
}

# readable panel titles for binary codes such as sexMale
facet_label <- function(var, values) {
  if (identical(var, "sexMale")) return(ifelse(values == "1", "Male", ifelse(values == "0", "Female", values)))
  if (identical(var, "sexEffect")) return(ifelse(values == "1", "Male", ifelse(values == "-1", "Female", values)))
  if (is.null(var) || !nzchar(var) || !all(values %in% c("-1", "0", "1"))) return(values)
  paste(var, "=", values)
}
