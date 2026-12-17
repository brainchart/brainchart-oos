# Simulates an out-of-sample dataset from the BrainChart sharing models
`%||%` <- function(a, b) if (is.null(a)) b else a
# (BGDlab/sex_mod_braincharts), so the app can be tried without real data.
#
#   Rscript scripts/make_example_data.R [model folder]
#
# With no folder the split A models are downloaded from GitHub. The data have
# three unseen sites with deliberate offsets and one site from the training
# data, raw covariates (age in years, sex), a diagnosis column, and a 3%
# smaller GMV in the "ASD" group so that group differences can be checked.

suppressPackageStartupMessages({
  library(gamlss)
  library(gamlssTools)
})
set.seed(2026)

args <- commandArgs(trailingOnly = TRUE)
model_dir <- if (length(args)) args[1] else NULL
url <- "https://raw.githubusercontent.com/BGDlab/sex_mod_braincharts/main/models_to_share/"
get_model <- function(pheno) {
  f <- sprintf("%s_splitA_totalFALSE_sharing_model.rds", pheno)
  if (!is.null(model_dir)) return(suppressWarnings(readRDS(file.path(model_dir, f))))
  tmp <- tempfile(fileext = ".rds")
  utils::download.file(paste0(url, f), tmp, mode = "wb", quiet = TRUE)
  suppressWarnings(readRDS(tmp))
}

phenos <- c("TBV", "GMV", "WMV", "sGMV", "CSF", "mean.CT", "total.SA",
            "lh.GM.bankssts", "lh.CT.bankssts", "lh.SA.bankssts", "SUBC.Left.Hippocampus")

sites <- data.frame(
  study_site = c("NEW_SiteA", "NEW_SiteB", "NEW_SiteC", "study-ABIDE_site-NYU"),
  n          = c(180, 180, 150, 90),
  offset     = c(0.06, -0.05, 0.03, 0)        # on the log scale of mu
)

d <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
  n <- sites$n[i]
  data.frame(
    participant = sprintf("%s-%03d", sub("^NEW_|^study-", "", sites$study_site[i]), seq_len(n)),
    study_site  = sites$study_site[i],
    age_years   = round(exp(runif(n, log(4), log(80))), 2),
    sex         = sample(c("Male", "Female"), n, TRUE),
    dx          = ifelse(runif(n) < 0.25, "ASD", "CN"),
    fs_version_GM = "FS7_T1", fs_version_CT = "FS7_T1", fs_version_SA = "FS7_T1",
    stringsAsFactors = FALSE
  )
}))
d <- d[d$study_site != "study-ABIDE_site-NYU" | d$age_years < 40, ]   # a plausible age range for that site
d$logAge_days <- log10(d$age_years * 365.25 + 280)
d$sexEffect <- ifelse(d$sex == "Male", 1, -1)
offset <- sites$offset[match(d$study_site, sites$study_site)]
known <- d$study_site == "study-ABIDE_site-NYU"

for (ph in phenos) {
  m <- get_model(ph)
  for (v in grep("^fs_version", gamlssTools::list_predictors(m), value = TRUE)) {
    d[[v]] <- factor(as.character(d[[v]]), levels = m$mu.xlevels[[v]] %||% m$sigma.xlevels[[v]])
  }
  d$study_site <- factor(d$study_site)
  # new sites: population parameters with their offset added; the training
  # site: its own stored effect
  pp <- predict_params(m, d, drop.term = "study_site", type = "response")
  pp$mu <- pp$mu * exp(offset)
  if (any(known)) pp[known, ] <- predict_params(m, d[known, ], type = "response")
  if (ph == "GMV") pp$mu <- pp$mu * ifelse(d$dx == "ASD", 0.97, 1)
  u <- runif(nrow(d), 0.005, 0.995)
  d[[ph]] <- do.call(get(paste0("q", m$family[1])), c(list(p = u), as.list(pp[m$parameters])))
  message("simulated ", ph)
}

d$study_site <- as.character(d$study_site)
for (v in grep("^fs_version", names(d), value = TRUE)) d[[v]] <- as.character(d[[v]])
d$logAge_days <- NULL
d$sexEffect <- NULL
dir.create("data", showWarnings = FALSE)
write.csv(d, "data/example_new_sites.csv", row.names = FALSE)
message("Wrote data/example_new_sites.csv: ", nrow(d), " rows")
