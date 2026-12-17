# DERIVED COVARIATES -------------------------------------------------------
#
# Models are often fitted on transformed covariates (log age, a 0/1 sex code,
# an age-by-sex interaction). Each entry below says how to compute one such
# covariate from columns users are more likely to have. Alternatives are tried
# in order; the first whose input columns are all present is used, and only
# when the covariate is not already a column (or mapped) in the data.
#
# Edit these to match how your models were fitted. Supply a post-conception
# age column yourself (as logAge_days) if participants were born preterm.

derived_covariates <- list(
  # log10 of post-conception age in days (postnatal age + 280 days), as in the
  # BrainChart models; ages are assumed to be from birth
  logAge_days = list(
    quote(log10(age_days + 280)),
    quote(log10(age_years * 365.25 + 280)),
    quote(log10(age * 365.25 + 280))
  ),
  sexMale = list(
    quote(sex_to_male(sex))
  ),
  # the sex-moderated BrainChart models code sex as -1 (female) / +1 (male)
  sexEffect = list(
    quote(2 * sexMale - 1)
  ),
  # earlier BrainChart sharing models used a 0/1 code and an explicit interaction
  sexMale_x_logAge = list(
    quote(sexMale * logAge_days)
  )
)

# 1 for male, 0 for female, NA otherwise (as in the pipeline's freesurfer_to_datadict.R)
sex_to_male <- function(sex) {
  s <- tolower(trimws(as.character(sex)))
  ifelse(s %in% c("male", "m", "1"), 1, ifelse(s %in% c("female", "f", "0"), 0, NA_real_))
}

# compute any needed covariate that is missing; returns data and notes
apply_derived <- function(data, needed, defs = derived_covariates) {
  notes <- character()
  # include inputs of the needed derivations (e.g. sexMale for sexEffect)
  for (pass in 1:2) {
    for (v in intersect(names(defs), needed)) {
      if (v %in% names(data)) next
      needed <- union(needed, unlist(lapply(defs[[v]], all.vars)))
    }
  }
  # repeat so that derivations can build on earlier ones
  for (pass in 1:3) {
    for (v in intersect(names(defs), needed)) {
      if (v %in% names(data)) next
      for (ex in defs[[v]]) {
        if (all(all.vars(ex) %in% names(data))) {
          data[[v]] <- eval(ex, data, globalenv())
          notes <- c(notes, sprintf("%s computed as %s", v, paste(deparse(ex, width.cutoff = 500L), collapse = " ")))
          break
        }
      }
    }
  }
  list(data = data, notes = unique(notes))
}

# re-derive covariates that are functions of other model covariates (e.g. an
# interaction), so prediction grids stay internally consistent
rederive_grid <- function(grid, predictors, defs = derived_covariates) {
  for (pass in 1:2) {
    for (v in intersect(names(defs), predictors)) {
      for (ex in defs[[v]]) {
        inputs <- all.vars(ex)
        if (length(inputs) && all(inputs %in% predictors) && all(inputs %in% names(grid))) {
          grid[[v]] <- eval(ex, grid, globalenv())
          break
        }
      }
    }
  }
  grid
}
