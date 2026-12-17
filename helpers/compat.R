# COMPATIBILITY LAYER -------------------------------------------------------
#
# gamlssTools (dev, December 2026) rebuilds pb() smooths from their B-spline
# coefficients, stored by sanitize_gamlss() as `<param>.coefSmo[[i]]$spec`.
# Two kinds of model fall between the packages:
#
#  * models sanitised with the earlier sanitize_gamlss(), which kept an
#    interpolating spline (`$fun`) but not the covariate range, so gamlssTools
#    now refuses to predict them data-free;
#  * models sanitised with the current sanitize_gamlss(), which drop `$fun`,
#    which gamlss2charts::predict_score() still calls when estimating offsets
#    for new batches.
#
# upgrade_pb() fills in whichever half is missing, so both kinds work for both
# packages. A rebuilt spec is only accepted if it reproduces the stored spline.

# A rebuilt smooth is accepted if it matches the stored spline to within 1e-3
# on the link scale (0.1% for a log link) or 0.1% of the smooth's own range.
# The old spline can overshoot in gaps without data (e.g. an age-by-sex
# interaction that is 0 for every female), so nearly flat smooths need the
# absolute criterion.
pb_rebuild_tol <- 1e-3

upgrade_pb <- function(m) {
  notes <- character()
  if (!inherits(m, "gamlss")) return(list(model = m, notes = notes))
  for (p in m$parameters) {
    # legacy sanitised models did not record factor contrasts; gamlss uses R's
    # default (treatment) coding unless told otherwise, as did older gamlssTools
    xl <- m[[paste0(p, ".xlevels")]]
    cname <- paste0(p, ".contrasts")
    if (length(xl) && is.null(m[[cname]]) && is.null(attr(m[[paste0(p, ".x")]], "contrasts"))) {
      m[[cname]] <- stats::setNames(rep(list(getOption("contrasts")[["unordered"]]), length(xl)), names(xl))
      notes <- c(notes, sprintf("%s: contrasts for %s not recorded; assumed %s", p,
                                paste(names(xl), collapse = ", "), getOption("contrasts")[["unordered"]]))
    }
    slot <- paste0(p, ".coefSmo")
    sm <- colnames(m[[paste0(p, ".s")]])
    for (i in seq_along(sm)) {
      lab <- sm[i]
      if (!grepl("^pb\\(", lab)) next
      s <- m[[slot]][[i]]
      if (is.null(s)) next

      # legacy sanitised model: derive the spec from the stored spline
      if (is.null(s$spec) && is.function(s$fun) &&
          !is.list(tryCatch(gamlssTools:::.pb_spec(m, p, i, lab), error = function(e) NULL))) {
        spec <- legacy_pb_spec(s, lab)
        if (is.list(spec)) {
          s$spec <- spec
          notes <- c(notes, sprintf("%s: %s rebuilt from a legacy sanitised spline", p, lab))
        } else {
          notes <- c(notes, sprintf("%s: %s could not be rebuilt (%s)", p, lab, spec))
        }
      }

      # current sanitised model: give gamlss2charts the evaluator it expects
      if (!is.null(s$spec) && !is.function(s$fun)) {
        s$fun <- local({
          spec <- s$spec; l <- lab
          function(x) gamlssTools:::.pb_eval(spec, x, l)
        })
      }
      m[[slot]][[i]] <- s
    }
  }
  list(model = m, notes = notes)
}

legacy_pb_spec <- function(s, lab) {
  a <- tryCatch(gamlssTools:::.smooth_ctrl_args(lab, "pb"), error = function(e) NULL)
  if (is.null(a) || !is.name(a$x)) return("term label could not be read")
  z <- environment(s$fun)$z
  zx <- if (is.list(z)) z$x else z
  if (!is.numeric(zx) || length(zx) < 10) return("no stored grid")
  cf <- as.numeric(s$coef)
  deg <- a$control$degree %||% 3
  inter <- length(cf) - deg
  if (inter < 1) return("coefficients do not match a pb() basis")
  xs <- range(zx)
  pad <- 0.01 * diff(xs)
  spec <- list(x = as.character(a$x), degree = deg, inter = inter,
               xl = xs[1] - pad, xr = xs[2] + pad, coef = cf)
  g <- seq(xs[1], xs[2], length.out = 2000)
  rebuilt <- drop(gamlssTools:::.bbase(g, spec$xl, spec$xr, inter, deg) %*% cf)
  stored <- s$fun(g)
  err <- max(abs(rebuilt - stored))
  if (!is.finite(err) || err > pb_rebuild_tol * max(1, diff(range(stored)))) {
    return(sprintf("rebuilt smooth differs from stored spline by %.2g on the link scale", err))
  }
  spec
}

# fitted covariate ranges recorded in pb() specs, by variable
model_ranges <- function(m) {
  out <- list()
  if (!inherits(m, "gamlss")) return(out)
  for (p in m$parameters) {
    for (s in m[[paste0(p, ".coefSmo")]]) {
      sp <- s$spec
      if (!is.list(sp) || is.null(sp$x)) next
      # the padded range, as stored by sanitize_gamlss(): predictions are
      # valid up to these bounds and decay towards zero beyond them. Across
      # parameters the narrowest range applies (as in the scoring pipeline)
      r <- c(sp$xl, sp$xr)
      out[[sp$x]] <- if (is.null(out[[sp$x]])) r else c(max(out[[sp$x]][1], r[1]), min(out[[sp$x]][2], r[2]))
    }
  }
  out
}

compat_summary <- function(notes) {
  out <- character()
  n_reb <- sum(grepl("rebuilt from a legacy", notes))
  if (n_reb) out <- c(out, sprintf("%d smooth(s) rebuilt from a legacy sanitised spline", n_reb))
  fail <- notes[grepl("could not be rebuilt", notes)]
  if (length(fail)) out <- c(out, paste("not rebuilt:", paste(fail, collapse = "; ")))
  if (any(grepl("contrasts", notes))) {
    out <- c(out, sprintf("factor contrasts not recorded, assumed %s", getOption("contrasts")[["unordered"]]))
  }
  paste(out, collapse = "; ")
}
