# MODEL LOADING AND INTROSPECTION -----------------------------------------
#
# A model entry is a list with
#   $model     a fitted gamlss (or gamlss2) object, ideally passed through
#              gamlssTools::sanitize_gamlss() before being shared
#   $fit_data  optional original fitting data; only required for models with
#              terms that gamlssTools cannot reconstruct data-free (e.g. fp(),
#              cs(), ps(), poly(), ns())
#   $label     display name (defaults to the response variable)
#
# An .rds file may hold a bare model, a single entry as above, or a named list
# of either (a whole model library in one file).

is_model <- function(x) inherits(x, c("gamlss", "gamlss2"))

as_model_entry <- function(x, label = NULL) {
  if (is_model(x)) x <- list(model = x)
  if (!is.list(x) || !is_model(x$model)) return(NULL)
  if (is.null(x$label)) x$label <- label %||% model_response(x$model)
  zapped <- zap_aliased(x$model)
  upgraded <- upgrade_pb(zapped$model)
  x$model <- upgraded$model
  x$info <- model_info(x)
  x$info$aliased <- zapped$aliased
  x$info$compat <- upgraded$notes
  x$info$ranges <- model_ranges(x$model)
  x
}

# Aliased (NA) parametric coefficients, e.g. a factor level confounded with
# another term, are set to 0, which is what predict() does by dropping them.
# gamlssTools does this internally, but gamlss2charts' offset estimation does
# not, and a single NA there makes every new-batch centile fail.
zap_aliased <- function(m) {
  aliased <- character()
  if (!inherits(m, "gamlss")) return(list(model = m, aliased = aliased))
  for (p in m$parameters) {
    slot <- paste0(p, ".coefficients")
    cf <- m[[slot]]
    if (is.null(cf)) next
    bad <- is.na(cf) & !grepl("^(pb|random|pvc|cs|ps|fp|pp|ga|s|lo|ri|re)\\(", names(cf))
    if (any(bad)) {
      aliased <- c(aliased, paste0(p, ": ", names(cf)[bad]))
      cf[bad] <- 0
      m[[slot]] <- cf
    }
  }
  list(model = m, aliased = aliased)
}

read_model_file <- function(path, name = basename(path)) {
  obj <- readRDS(path)
  # a single model is labelled by its file name, so that several models of the
  # same phenotype (e.g. different covariate sets) can be loaded side by side
  single <- as_model_entry(obj, label = if (is_model(obj)) tools::file_path_sans_ext(name))
  if (!is.null(single)) return(stats::setNames(list(single), single$label))

  # a named list of models or entries
  if (is.list(obj) && length(obj) > 0) {
    nms <- names(obj) %||% paste0(tools::file_path_sans_ext(name), "_", seq_along(obj))
    entries <- Map(as_model_entry, obj, nms)
    entries <- entries[!vapply(entries, is.null, logical(1))]
    if (length(entries)) return(stats::setNames(entries, vapply(entries, `[[`, "", "label")))
  }
  stop("'", name, "' does not contain a gamlss model, a model entry or a list of models.")
}

load_model_library <- function(dir) {
  files <- list.files(dir, pattern = "\\.rds$", full.names = TRUE, ignore.case = TRUE)
  out <- list()
  for (f in files) {
    res <- tryCatch(read_model_file(f), error = function(e) {
      warning("Skipping ", basename(f), ": ", conditionMessage(e), call. = FALSE)
      NULL
    })
    out <- c(out, res)
  }
  out
}

model_response <- function(m) {
  if (inherits(m, "gamlss")) return(as.character(m$mu.terms[[2]]))
  all.vars(stats::formula(m))[1]
}

model_family <- function(m) {
  if (inherits(m, "gamlss")) return(m$family[1])
  m$family$family
}

# variables entering a random() term in any parameter
random_vars <- function(m) {
  if (!inherits(m, "gamlss")) return(character())
  labs <- unlist(lapply(m$parameters, function(p) colnames(m[[paste0(p, ".s")]])))
  labs <- unique(labs[grepl("^random\\(", labs)])
  unique(unlist(lapply(labs, function(l) all.vars(str2lang(l)))))
}

# levels of fixed-effect factors, by variable
fixed_levels <- function(m) {
  if (inherits(m, "gamlss2")) return(m$xlevels %||% list())
  lv <- list()
  for (p in m$parameters) {
    xl <- m[[paste0(p, ".xlevels")]]
    for (v in names(xl)) lv[[v]] <- union(lv[[v]], xl[[v]])
  }
  lv
}

known_batch_levels <- function(m, term) {
  if (inherits(m, "gamlss")) return(gamlssTools:::.known_levels_gamlss(m, term))
  m$xlevels[[term]] %||% character()
}

model_info <- function(entry) {
  m <- entry$model
  preds <- gamlssTools::list_predictors(m)
  rv <- intersect(random_vars(m), preds)
  fl <- fixed_levels(m)
  datafree <- if (inherits(m, "gamlss")) {
    isTRUE(tryCatch(gamlssTools:::.datafree_eligible_gamlss(m), error = function(e) FALSE))
  } else TRUE
  list(
    class      = class(m)[1],
    response   = model_response(m),
    predictors = preds,
    family     = model_family(m),
    random     = rv,
    factors    = intersect(names(fl), preds),
    levels     = fl,
    numeric    = setdiff(preds, c(names(fl), rv)),
    batch_candidates = unique(c(rv, intersect(names(fl), preds))),
    datafree   = datafree,
    needs_fit_data = !datafree && is.null(entry$fit_data)
  )
}

model_table <- function(entries) {
  if (!length(entries)) return(data.frame())
  data.frame(
    Model      = names(entries),
    Response   = vapply(entries, function(e) e$info$response, ""),
    Family     = vapply(entries, function(e) e$info$family, ""),
    Covariates = vapply(entries, function(e) paste(e$info$predictors, collapse = ", "), ""),
    Prediction = vapply(entries, function(e) {
      if (e$info$datafree) "data-free"
      else if (!is.null(e$fit_data)) "uses fitting data"
      else "needs fitting data"
    }, ""),
    row.names = NULL, check.names = FALSE
  )
}
