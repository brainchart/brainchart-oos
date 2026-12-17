# OUT-OF-SAMPLE SCORING ---------------------------------------------------
#
# Follows the scoring pipeline of the sex_mod_braincharts repository
# (scoring_new_data/oos_reference_scores_helper_funs.R), so that scores match
# the published reference scores:
#   * rows from batches (sites) seen in training are scored with their stored
#     effect, from gamlssTools::predict_params();
#   * for each new batch the batch effect is dropped from every parameter with
#     predict_params(drop.term = batch) and one shift per affected parameter is
#     re-estimated from that batch's reference rows by gamlss2charts'
#     predict_score() list method;
#   * centiles of exactly 0 or 1 are clamped so z-scores stay finite;
#   * BrainChart split models of one phenotype are combined by averaging their
#     z-scores, and the centile is pnorm() of that average.
# Models that cannot be predicted data-free (and so carry their fitting data)
# go through gamlssTools::score_centiles() instead.

`%||%` <- function(a, b) if (is.null(a)) b else a

# evaluate quietly, keeping warnings for the log and dropping console chatter
run_quiet <- function(expr) {
  warns <- character()
  val <- NULL
  utils::capture.output(
    val <- withCallingHandlers(
      expr,
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    )
  )
  list(value = val, warnings = unique(warns))
}

# condition string understood by score_centiles(ref_data = ...)
ref_condition <- function(col, values) {
  if (is.null(col) || !nzchar(col) || !length(values)) return(NULL)
  sprintf("`%s` %%in%% %s", col, paste(deparse(as.character(values)), collapse = ""))
}

# coerce a dataset to the column types a model expects; returns the coerced
# rows that can be scored plus a note on anything dropped
prepare_for_model <- function(entry, data, batch_term) {
  info <- entry$info
  cols <- c(info$response, info$predictors)
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols)) {
    return(list(data = NULL, note = paste("missing column(s):", paste(missing_cols, collapse = ", "))))
  }
  d <- data
  d[[info$response]] <- suppressWarnings(as.numeric(d[[info$response]]))
  for (v in info$numeric) d[[v]] <- suppressWarnings(as.numeric(d[[v]]))
  notes <- character()
  for (v in info$factors) {
    if (identical(v, batch_term)) next
    lv <- info$levels[[v]]
    unseen <- setdiff(unique(as.character(d[[v]][!is.na(d[[v]])])), lv)
    if (length(unseen)) {
      notes <- c(notes, sprintf("%s level(s) not in model (%s) excluded",
                                v, paste(unseen, collapse = ", ")))
    }
    d[[v]] <- factor(as.character(d[[v]]), levels = lv)
  }
  for (v in unique(c(info$random, batch_term))) {
    if (v %in% names(d)) d[[v]] <- factor(as.character(d[[v]]))
  }
  ok <- stats::complete.cases(d[, cols, drop = FALSE])
  if (sum(!ok)) notes <- c(notes, sprintf("%d row(s) with missing values excluded", sum(!ok)))
  # data-free pb() smooths do not extrapolate, so rows outside a covariate's
  # fitted range would get meaningless centiles
  if (is.null(entry$fit_data)) {
    for (v in intersect(names(info$ranges), cols)) {
      r <- info$ranges[[v]]
      tol <- 1e-8 * max(1, abs(r))
      out <- ok & (d[[v]] < r[1] - tol | d[[v]] > r[2] + tol)
      if (any(out)) {
        notes <- c(notes, sprintf("%d row(s) excluded with %s outside the fitted range (%.4g to %.4g)",
                                  sum(out), v, r[1], r[2]))
        ok <- ok & !out
      }
    }
  }
  d <- d[ok, , drop = FALSE]
  if (!is.null(batch_term) && batch_term %in% names(d)) d[[batch_term]] <- droplevels(d[[batch_term]])
  list(data = d, note = paste(notes, collapse = "; "))
}

# batch handling helpers (as in the pipeline) ----------------------------------

is_random_batch <- function(lab, batch) {
  e <- tryCatch(str2lang(lab), error = function(err) NULL)
  if (is.null(e) || !is.call(e) || !identical(e[[1]], as.name("random"))) return(FALSE)
  mc <- tryCatch(match.call(gamlss::random, e), error = function(err) NULL)
  !is.null(mc) && identical(mc$x, as.name(batch))
}

# parameters whose batch effect is re-estimated for a new batch: those whose
# formula has the batch as random(batch) or a plain main effect
batch_moments <- function(m, batch) {
  out <- character(0)
  for (p in m$parameters) {
    fo <- m[[paste0(p, ".formula")]]
    if (is.null(fo) || !batch %in% all.vars(fo)) next
    labs <- attr(stats::terms(fo), "term.labels")
    labs <- labs[vapply(labs, function(l) batch %in% all.vars(str2lang(l)), logical(1))]
    bad  <- labs[!(labs == batch | vapply(labs, is_random_batch, logical(1), batch = batch))]
    if (length(bad)) stop(p, " has ", batch, " in term(s) ", paste(bad, collapse = ", "),
                          ": only random(", batch, ") or a main effect can be re-estimated", call. = FALSE)
    out <- c(out, p)
  }
  if (!length(out)) stop("no parameter of the model contains ", batch, call. = FALSE)
  out
}

check_links <- function(m) {
  fam <- utils::getFromNamespace("complete_family", "gamlss2")(m$family[1])
  for (p in m$parameters) {
    if (!identical(m[[paste0(p, ".link")]], fam$links[[p]])) {
      stop(p, " link '", m[[paste0(p, ".link")]], "' differs from gamlss2's '", fam$links[[p]],
           "' for ", m$family[1], ", so new batches cannot be re-estimated", call. = FALSE)
    }
  }
  invisible(TRUE)
}

family_centiles <- function(fam, y, par) {
  pfun <- get(paste0("p", fam), envir = asNamespace("gamlss.dist"))
  do.call(pfun, c(list(q = y), as.list(par)))
}

clamp_centiles <- function(cent) {
  cent[!is.na(cent) & cent >= 1] <- 0.99999999999999994
  cent[!is.na(cent) & cent <= 0] <- 1e-25
  cent
}

# centiles for the prepared rows `d` of a data-free gamlss model; returns the
# centiles and a status row per batch
score_rows_datafree <- function(m, d, resp, bt, is_ref, min_ref) {
  fam <- m$family[1]
  y <- d[[resp]]
  cent <- rep(NA_real_, nrow(d))
  status <- list()
  old <- options(gamlssTools.range_check = FALSE)
  on.exit(options(old), add = TRUE)

  if (is.null(bt)) {
    par <- gamlssTools::predict_params(m, d, type = "response")
    return(list(centile = family_centiles(fam, y, par), status = NULL))
  }

  site <- as.character(d[[bt]])
  known <- known_batch_levels(m, bt)
  in_idx <- which(site %in% known)
  if (length(in_idx)) {
    par <- gamlssTools::predict_params(m, d[in_idx, , drop = FALSE], type = "response")
    cent[in_idx] <- family_centiles(fam, y[in_idx], par)
    for (b in unique(site[in_idx])) {
      status[[b]] <- data.frame(batch = b, status = "in-sample", n = sum(site == b),
                                n_ref = sum(site == b & is_ref))
    }
  }

  new_batches <- setdiff(unique(site), known)
  if (length(new_batches)) {
    adj <- batch_moments(m, bt)
    check_links(m)
  }
  for (b in new_batches) {
    b_idx <- which(site == b)
    r_idx <- b_idx[is_ref[b_idx]]
    n_ref <- length(r_idx)
    if (n_ref == 0 || n_ref < min_ref) {
      status[[b]] <- data.frame(batch = b, status = "too few reference rows", n = length(b_idx), n_ref = n_ref)
      next
    }
    all_ref <- length(r_idx) == length(b_idx)
    res <- tryCatch({
      new_rows <- d[b_idx, , drop = FALSE]
      params <- list(new = gamlssTools::predict_params(m, new_rows, drop.term = bt))
      ref_rows <- NULL
      if (!all_ref) {
        ref_rows <- d[r_idx, , drop = FALSE]
        params$ref <- gamlssTools::predict_params(m, ref_rows, drop.term = bt)
      }
      cb <- gamlss2charts::predict_score(params, newdata = new_rows, refdata = ref_rows,
                                         feat = resp, family = fam, type = "cent",
                                         adjust = TRUE, which.params = adj, scale = "link")
      stopifnot("predict_score() returned the wrong number of centiles" = length(cb) == length(b_idx))
      as.numeric(cb)
    }, error = function(e) e)
    if (inherits(res, "error")) {
      status[[b]] <- data.frame(batch = b, status = paste("adjustment failed:", conditionMessage(res)),
                                n = length(b_idx), n_ref = n_ref)
    } else {
      cent[b_idx] <- res
      status[[b]] <- data.frame(batch = b, status = "re-estimated", n = length(b_idx), n_ref = n_ref)
    }
  }
  list(centile = cent, status = do.call(rbind, status))
}

# Score one model. Returns a long data.frame (one row per scored observation),
# a status table per batch and a log of notes.
score_model <- function(entry, data, batch_term = NULL, ref_col = NULL,
                        ref_values = NULL, min_ref = 100) {
  info <- entry$info
  bt <- if (!is.null(batch_term) && batch_term %in% info$predictors) batch_term else NULL
  log <- character()

  prep <- prepare_for_model(entry, data, bt)
  if (nzchar(prep$note)) log <- c(log, prep$note)
  d <- prep$data
  if (is.null(d) || !nrow(d)) return(list(scores = NULL, status = NULL, log = c(log, "nothing to score")))
  if (info$needs_fit_data) {
    return(list(scores = NULL, status = NULL, log = c(log,
      "model contains terms that cannot be predicted without its fitting data; upload them or bundle them with the model")))
  }

  use_ref <- !is.null(ref_col) && nzchar(ref_col) && length(ref_values) && !is.null(bt)
  is_ref <- if (use_ref) as.character(d[[ref_col]]) %in% ref_values else rep(TRUE, nrow(d))

  if (inherits(entry$model, "gamlss") && info$datafree) {
    res <- tryCatch(run_quiet(score_rows_datafree(entry$model, d, info$response, bt, is_ref, min_ref)),
                    error = function(e) e)
    if (inherits(res, "error")) {
      return(list(scores = NULL, status = NULL, log = c(log, paste("error:", conditionMessage(res)))))
    }
    log <- c(log, res$warnings)
    cent <- res$value$centile
    status <- res$value$status
  } else {
    ref <- if (use_ref) ref_condition(ref_col, ref_values) else NULL
    res <- tryCatch(run_quiet(gamlssTools::score_centiles(
      entry$model, d, fit_data = entry$fit_data, standardize = TRUE,
      batch_term = bt, ref_data = ref, min_ref = min_ref)), error = function(e) e)
    if (inherits(res, "error")) {
      return(list(scores = NULL, status = NULL, log = c(log, paste("error:", conditionMessage(res)))))
    }
    log <- c(log, res$warnings)
    cent <- res$value$centile
    status <- NULL
    if (!is.null(bt)) {
      site <- as.character(d[[bt]])
      known <- known_batch_levels(entry$model, bt)
      status <- do.call(rbind, lapply(unique(site), function(b) {
        st <- if (b %in% known) "in-sample" else if (all(is.na(cent[site == b]))) "too few reference rows" else "re-estimated"
        data.frame(batch = b, status = st, n = sum(site == b), n_ref = sum(site == b & is_ref))
      }))
    }
  }
  cent <- clamp_centiles(cent)

  harm <- tryCatch(run_quiet(harmonise(entry, d, cent, bt))$value,
                   error = function(e) rep(NA_real_, nrow(d)))
  batch <- if (is.null(bt)) rep(NA_character_, nrow(d)) else as.character(d[[bt]])
  known <- if (is.null(bt)) character() else known_batch_levels(entry$model, bt)
  if (!is.null(status)) status$model <- entry$label

  scores <- data.frame(
    .row = d$.row, id = d$.id, batch = batch, batch_seen = batch %in% known,
    reference = is_ref, phenotype = entry$label, value = d[[info$response]],
    centile = cent, z = stats::qnorm(cent), harmonised = harm,
    stringsAsFactors = FALSE
  )
  list(scores = scores, status = status, log = log)
}

# display name of a group of models (one phenotype, one correction setting)
group_label <- function(entry, both_totals = FALSE) {
  mt <- entry$meta
  if (is.null(mt) || is.na(mt$split)) return(entry$label)
  if (isTRUE(mt$total) && both_totals) paste0(mt$pheno, " (size-corrected)") else mt$pheno
}

# Score every model, then combine split models: z-scores are averaged over the
# splits that could score each row, and the centile is pnorm() of that average.
score_all <- function(entries, data, batch_term, ref_col, ref_values, min_ref,
                      average_splits = TRUE, progress = NULL) {
  data$.row <- seq_len(nrow(data))
  both_totals <- length(unique(stats::na.omit(vapply(entries, function(e) e$meta$total %||% NA, NA)))) > 1
  per <- list(); logs <- list(); status <- list()
  for (i in seq_along(entries)) {
    nm <- names(entries)[i]
    if (!is.null(progress)) progress(i / length(entries), detail = nm)
    r <- score_model(entries[[i]], data, batch_term, ref_col, ref_values, min_ref)
    if (!is.null(r$scores)) {
      r$scores$group <- if (average_splits) group_label(entries[[i]], both_totals) else entries[[i]]$label
      per[[nm]] <- r$scores
    }
    if (!is.null(r$status)) status[[nm]] <- r$status
    if (length(r$log)) logs[[nm]] <- r$log
  }
  if (!length(per)) return(list(scores = NULL, status = NULL, log = logs, groups = list()))

  long <- do.call(rbind, per)
  groups <- split(names(per), vapply(per, function(x) x$group[1], ""))
  scores <- do.call(rbind, lapply(names(groups), function(g) {
    x <- long[long$group == g, ]
    if (length(groups[[g]]) == 1) {
      x$phenotype <- g
      x$n_models <- as.integer(!is.na(x$z))
      return(x[, setdiff(names(x), "group")])
    }
    agg <- do.call(rbind, lapply(split(x, x$.row), function(r) {
      ok <- !is.na(r$z)
      zm <- if (any(ok)) mean(r$z[ok]) else NA_real_
      data.frame(.row = r$.row[1], id = r$id[1], batch = r$batch[1], batch_seen = r$batch_seen[1],
                 reference = r$reference[1], phenotype = g, value = r$value[1],
                 centile = stats::pnorm(zm), z = zm,
                 harmonised = if (any(ok)) mean(r$harmonised[ok], na.rm = TRUE) else NA_real_,
                 n_models = sum(ok), stringsAsFactors = FALSE)
    }))
    n_partial <- sum(agg$n_models > 0 & agg$n_models < length(groups[[g]]))
    if (n_partial) logs[[g]] <<- c(logs[[g]], sprintf("%d row(s) scored on fewer than %d split models",
                                                     n_partial, length(groups[[g]])))
    agg
  }))
  scores <- scores[order(scores$phenotype, scores$.row), ]
  rownames(scores) <- NULL
  list(scores = scores, status = do.call(rbind, status), log = logs, groups = groups)
}

# one row per batch: how its effect was handled across models
batch_summary <- function(scores, status, min_ref) {
  if (is.null(scores) || all(is.na(scores$batch)) || is.null(status)) return(NULL)
  do.call(rbind, lapply(sort(unique(status$batch)), function(b) {
    st <- status[status$batch == b, ]
    rows <- scores[scores$batch %in% b & !duplicated(scores$.row), ]
    n_ref <- max(st$n_ref)
    failed <- st$status[grepl("^adjustment failed", st$status)]
    handling <- if (all(st$status == "in-sample")) {
      "in training data: stored effect used"
    } else if (all(st$status == "too few reference rows")) {
      sprintf("too few reference rows (< %d): not scored", min_ref)
    } else if (all(st$status == "re-estimated")) {
      sprintf("new: offsets re-estimated from %d reference row(s)", n_ref)
    } else {
      tab <- table(sub(":.*$", "", st$status))
      paste(sprintf("%s for %d model(s)", names(tab), tab), collapse = "; ")
    }
    x <- scores[scores$batch %in% b & scores$reference, ]
    med <- stats::median(x$centile, na.rm = TRUE)
    if (!all(st$status == "in-sample") && is.finite(med) && (med < 0.1 || med > 0.9)) {
      handling <- paste0(handling, ". CHECK: reference centiles are implausible (median ",
                         signif(med, 2), "); see package versions in the README")
    }
    data.frame(Batch = b, Participants = length(unique(scores$.row[scores$batch %in% b])),
               Reference = n_ref, `Median centile (reference)` = round(med, 3),
               Handling = handling, check.names = FALSE)
  }))
}

wide_scores <- function(scores, what = c("centile", "z")) {
  what <- match.arg(what)
  w <- tidyr::pivot_wider(scores[, c("id", "batch", "phenotype", what)],
                          names_from = phenotype, values_from = dplyr::all_of(what))
  as.data.frame(w)
}

# POPULATION-LEVEL PREDICTION --------------------------------------------------
#
# Distribution parameters with the batch effect removed (random effects set to
# the population mean of zero, fixed batch factors to their baseline). Used to
# draw the population centile fan and to place each observation on it at its
# estimated centile, i.e. after removing its batch offset.

population_params <- function(entry, newdata, batch_term = NULL) {
  m <- entry$model
  if (!inherits(m, "gamlss")) return(NULL)
  info <- entry$info

  if (info$datafree) {
    pp <- gamlssTools::predict_params(m, newdata, drop.term = batch_term, type = "response")
    return(as.list(pp[m$parameters]))
  }

  # predictAll() path: predict at a known batch level, then remove that level's
  # random effect on the link scale
  fd <- entry$fit_data
  nd <- newdata
  if (!is.null(batch_term)) {
    lv <- levels(factor(fd[[batch_term]]))
    ref_level <- lv[1]
    nd[[batch_term]] <- factor(rep(ref_level, nrow(nd)), levels = lv)
  }
  for (v in setdiff(info$factors, batch_term)) {
    nd[[v]] <- factor(as.character(nd[[v]]), levels = levels(factor(fd[[v]])))
  }
  pr <- gamlss::predictAll(m, newdata = nd, data = fd, type = "response")
  pr <- pr[m$parameters]
  if (!is.null(batch_term) && batch_term %in% info$random) {
    for (p in m$parameters) {
      sm <- colnames(m[[paste0(p, ".s")]])
      idx <- which(grepl("^random\\(", sm) &
                     vapply(sm, function(l) batch_term %in% all.vars(str2lang(l)), logical(1)))
      if (!length(idx)) next
      link <- gamlss.dist::make.link.gamlss(m[[paste0(p, ".link")]])
      blup <- gamlss::getSmo(m, p, which = idx[1])$coef[ref_level]
      pr[[p]] <- link$linkinv(link$linkfun(pr[[p]]) - blup)
    }
  }
  pr
}

quantile_from_params <- function(entry, p, params) {
  q <- get(paste0("q", entry$info$family), mode = "function")
  args <- c(list(p), params[entry$model$parameters])
  do.call(q, args)
}

harmonise <- function(entry, d, centiles, batch_term) {
  pp <- population_params(entry, d, batch_term)
  if (is.null(pp)) return(rep(NA_real_, nrow(d)))
  out <- rep(NA_real_, nrow(d))
  ok <- !is.na(centiles)
  if (any(ok)) out[ok] <- quantile_from_params(entry, centiles[ok], lapply(pp, function(x) x[ok]))
  out
}

# grid of covariate values across x, other covariates at the sample's typical
# values, one panel per level of `facet_var`
population_fan <- function(entry, data, x_var, facet_var = NULL, batch_term = NULL,
                           centiles = c(0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99),
                           n = 200) {
  info <- entry$info
  if (!inherits(entry$model, "gamlss")) return(NULL)
  xr <- range(data[[x_var]], na.rm = TRUE)
  xs <- seq(xr[1], xr[2], length.out = n)
  typical <- function(v) {
    if (v %in% info$numeric) return(mean(as.numeric(data[[v]]), na.rm = TRUE))
    tab <- table(data[[v]])
    names(tab)[which.max(tab)]
  }
  facets <- if (is.null(facet_var)) {
    "all"
  } else if (facet_var %in% info$numeric) {
    sort(unique(as.numeric(data[[facet_var]])))
  } else {
    intersect(info$levels[[facet_var]] %||% unique(as.character(data[[facet_var]])),
              unique(as.character(data[[facet_var]])))
  }

  run_quiet({
    do.call(rbind, lapply(facets, function(f) {
      g <- data.frame(row.names = seq_len(n))
      for (v in info$predictors) g[[v]] <- typical(v)
      g[[x_var]] <- xs
      if (!is.null(facet_var)) g[[facet_var]] <- f
      if (!is.null(batch_term)) g[[batch_term]] <- "population"
      g <- rederive_grid(g, info$predictors)
      for (v in setdiff(info$factors, batch_term)) g[[v]] <- factor(g[[v]], levels = info$levels[[v]])
      if (!is.null(batch_term)) g[[batch_term]] <- factor(g[[batch_term]])
      for (v in setdiff(info$random, names(info$levels))) g[[v]] <- factor(g[[v]])
      pp <- population_params(entry, g, batch_term)
      do.call(rbind, lapply(centiles, function(cn) {
        data.frame(x = xs, centile = cn, y = quantile_from_params(entry, cn, pp), facet = as.character(f))
      }))
    }))
  })$value
}
