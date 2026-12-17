server <- function(input, output, session) {

  # STATE ---------------------------------------------------------------------

  catalogue   <- reactiveVal(empty_catalogue())   # model files available
  loaded      <- reactiveVal(list())              # model entries in use
  raw_data    <- reactiveVal(NULL)
  model_cache <- new.env(parent = emptyenv())     # loaded entries by catalogue id

  read_table_file <- function(path) {
    data.table::fread(path, data.table = FALSE, check.names = FALSE)
  }

  # MODEL SOURCES -------------------------------------------------------------

  add_catalogue <- function(new, label) {
    if (is.null(new) || !nrow(new)) return(invisible())
    cur <- catalogue()
    catalogue(rbind(cur[!cur$id %in% new$id, , drop = FALSE], new))
    showNotification(sprintf("%d model file(s) listed from %s", nrow(new), label), type = "message")
  }

  list_models <- function(expr, label) {
    res <- withProgress(message = paste("Listing models from", label), value = 0.3,
                        tryCatch(expr, error = function(e) {
                          showNotification(conditionMessage(e), type = "error", duration = 12)
                          NULL
                        }))
    add_catalogue(res, if (!is.null(res)) res$source[1] else label)
  }

  observeEvent(input$gh_load, list_models(github_catalogue(input$gh_link), "GitHub"))
  observeEvent(input$local_load, list_models(local_catalogue(input$local_dir), "local folder"))
  observeEvent(input$model_upload, {
    f <- input$model_upload
    add_catalogue(make_catalogue(f$datapath, "upload", f$name), "upload")
  })
  observeEvent(input$clear_models, {
    catalogue(empty_catalogue())
    loaded(list())
  })

  # a local model folder (e.g. one bundled into the container) is listed at start-up
  if (length(list.files(default_local_dir, pattern = "\\.rds$", recursive = TRUE, ignore.case = TRUE))) {
    isolate(add_catalogue(tryCatch(local_catalogue(default_local_dir), error = function(e) NULL),
                          "the local model folder"))
  }

  output$is_brainchart <- reactive(any(!is.na(catalogue()$split)))
  outputOptions(output, "is_brainchart", suspendWhenHidden = FALSE)

  filter_total <- function(cat, tot) {
    if (is.null(tot) || identical(tot, "both")) return(cat)
    cat[is.na(cat$total) | cat$total == as.logical(tot), , drop = FALSE]
  }

  observe({
    cat <- filter_total(catalogue(), input$total_set)
    ph <- sort(unique(cat$pheno))
    updateSelectizeInput(session, "phenos", choices = ph,
                         selected = intersect(isolate(input$phenos), ph), server = TRUE)
  })

  # empty phenotype selection = every phenotype that is a column of the data
  wanted_rows <- reactive({
    cat <- filter_total(catalogue(), input$total_set)
    ph <- input$phenos
    if (!length(ph)) {
      d <- raw_data()
      if (is.null(d)) return(cat[0, , drop = FALSE])
      ph <- intersect(unique(cat$pheno), names(d))
    }
    cat[cat$pheno %in% ph, , drop = FALSE]
  })

  output$catalogue_status <- renderUI({
    cat <- catalogue()
    if (!nrow(cat)) return(helpText("No models listed yet."))
    w <- wanted_rows()
    srcs <- unique(sub("^local:", "local: ", cat$source))
    tagList(
      helpText(sprintf("%d model file(s) from %s.", nrow(cat), paste(srcs, collapse = "; "))),
      helpText(if (!length(input$phenos) && is.null(raw_data())) {
        "Load data first, or choose phenotypes."
      } else {
        sprintf("%d phenotype(s), %d model file(s) selected.", length(unique(w$pheno)), nrow(w))
      })
    )
  })

  observeEvent(input$load_models, {
    rows <- wanted_rows()
    if (!nrow(rows)) {
      showNotification("No models match the data or the selected phenotypes.", type = "warning")
      return()
    }
    fails <- character()
    out <- list()
    withProgress(message = "Loading models", value = 0, {
      for (i in seq_len(nrow(rows))) {
        r <- rows[i, ]
        setProgress(i / nrow(rows), detail = r$file)
        e <- model_cache[[r$id]]
        if (is.null(e)) {
          e <- tryCatch(load_catalogue_entry(r), error = function(err) {
            fails <<- c(fails, sprintf("%s (%s)", r$file, conditionMessage(err)))
            NULL
          })
          if (!is.null(e)) assign(r$id, e, envir = model_cache)
        }
        if (!is.null(e)) out[[r$stem]] <- e
      }
    })
    loaded(attach_fit_data(out))
    if (length(fails)) {
      showNotification(paste("Could not load:", paste(head(fails, 5), collapse = "; ")),
                       type = "error", duration = 12)
    }
    showNotification(sprintf("%d model(s) ready", length(out)), type = "message")
  })

  # fitting data for models that cannot be predicted data-free
  fit_data_rv <- reactiveVal(NULL)
  attach_fit_data <- function(lib) {
    fd <- fit_data_rv()
    if (is.null(fd)) return(lib)
    for (nm in names(lib)) {
      e <- lib[[nm]]
      if (e$info$datafree || !is.null(e$fit_data)) next
      cols <- c(e$info$response, e$info$predictors)
      if (!all(cols %in% names(fd))) next
      d <- fd[, cols, drop = FALSE]
      for (v in c(e$info$factors, e$info$random)) d[[v]] <- factor(d[[v]])
      e$fit_data <- d[stats::complete.cases(d), , drop = FALSE]
      e$info <- model_info(e)
      lib[[nm]] <- e
    }
    lib
  }
  observeEvent(input$fitdata_upload, {
    fd <- tryCatch(read_table_file(input$fitdata_upload$datapath), error = function(e) NULL)
    if (is.null(fd)) {
      showNotification("Could not read the fitting data.", type = "error")
      return()
    }
    fit_data_rv(fd)
    loaded(attach_fit_data(loaded()))
    showNotification("Fitting data attached where columns match", type = "message")
  })

  # loaded models whose phenotype is a column of the current data; others
  # (e.g. loaded for an earlier dataset) are kept but not used
  selected_entries <- reactive({
    lib <- loaded()
    d <- raw_data()
    if (is.null(d)) return(lib)
    lib[vapply(lib, function(e) e$info$response %in% names(d), logical(1))]
  })
  unused_entries <- reactive(setdiff(names(loaded()), names(selected_entries())))

  entry_pheno <- function(e) if (!is.null(e$meta) && !is.na(e$meta$split)) e$meta$pheno else e$label

  output$model_status <- renderUI({
    lib <- loaded()
    if (!length(lib)) return(NULL)
    e <- selected_entries()
    need <- names(e)[vapply(e, function(x) x$info$needs_fit_data, logical(1))]
    pending <- setdiff(wanted_rows()$id, vapply(lib, function(x) x$meta$id %||% "", ""))
    tagList(
      div(class = "small mt-2", icon("circle-check"),
          sprintf("%d model(s) loaded, %d match the data.", length(lib), length(e))),
      if (length(pending)) div(class = "small text-warning", icon("circle-exclamation"),
                               sprintf("%d selected model(s) not loaded yet: press Load models.", length(pending))),
      if (length(need)) div(class = "text-danger small", icon("triangle-exclamation"),
                            sprintf("Need fitting data: %s", paste(head(need, 5), collapse = ", ")))
    )
  })

  output$model_table <- renderDT({
    lib <- selected_entries()
    validate(need(length(lib), "No models loaded yet."))
    datatable(model_table(lib), rownames = FALSE,
              options = list(dom = "ftp", pageLength = 15, scrollX = TRUE), selection = "none")
  })

  covariates <- reactive({
    unique(unlist(lapply(selected_entries(), function(e) e$info$predictors)))
  })

  # NEW DATA AND COLUMN MAPPING ----------------------------------------------

  observeEvent(input$data_upload, {
    d <- tryCatch(read_table_file(input$data_upload$datapath),
                  error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    raw_data(d)
  })

  observeEvent(input$load_example, {
    if (!file.exists(example_data_path)) {
      showNotification("No example data found; run scripts/make_example_data.R", type = "warning")
      return()
    }
    raw_data(read_table_file(example_data_path))
  })

  map_id <- function(v) paste0("map_", make.names(v))

  output$mapping_ui <- renderUI({
    d <- raw_data()
    if (is.null(d)) return(NULL)
    cols <- names(d)
    tagList(
      helpText(sprintf("%d rows, %d columns. Match model covariates to columns:", nrow(d), ncol(d))),
      selectInput("map__id", "Participant ID", c("(row number)" = "", cols), selected = guess_id_column(cols)),
      lapply(covariates(), function(v) {
        lab <- if (v %in% names(derived_covariates)) paste(v, "(computed if left empty)") else v
        selectInput(map_id(v), lab, c("(not in data)" = "", cols), selected = guess_column(v, cols))
      }),
      uiOutput("response_status")
    )
  })

  work_data <- reactive({
    d <- raw_data()
    req(d)
    w <- d
    for (v in covariates()) {
      col <- input[[map_id(v)]]
      if (!is.null(col) && nzchar(col)) w[[v]] <- d[[col]]
    }
    unmapped <- setdiff(covariates(), names(w))
    if (length(unmapped)) w <- apply_derived(w, unmapped)$data
    idc <- input$map__id
    w$.id <- if (!is.null(idc) && nzchar(idc)) as.character(d[[idc]]) else as.character(seq_len(nrow(d)))
    w$.row <- seq_len(nrow(w))
    w
  })

  # models whose response and covariates are all available after mapping
  scorable <- reactive({
    e <- selected_entries()
    if (is.null(raw_data()) || !length(e)) return(character())
    w <- work_data()
    names(e)[vapply(e, function(x) {
      all(c(x$info$response, x$info$predictors) %in% names(w)) && !x$info$needs_fit_data
    }, logical(1))]
  })

  output$response_status <- renderUI({
    e <- selected_entries()
    found <- scorable()
    missing <- setdiff(names(e), found)
    div(class = "small",
        icon(if (length(missing)) "circle-exclamation" else "circle-check"),
        sprintf("%d of %d models can be scored with these columns.", length(found), length(e)),
        if (length(missing)) div(class = "text-muted", "Missing: ", paste(missing, collapse = ", ")))
  })

  # BATCH ADJUSTMENT SETTINGS -------------------------------------------------

  observe({
    cand <- unique(unlist(lapply(selected_entries(), function(e) e$info$batch_candidates)))
    rnd  <- unique(unlist(lapply(selected_entries(), function(e) e$info$random)))
    cur  <- isolate(input$batch_term)
    sel  <- if (!is.null(cur) && cur %in% cand) cur
            else c(intersect(c("study", "site", "Study", "Site"), cand), rnd, cand)[1]
    updateSelectInput(session, "batch_term",
                      choices = c("None" = "", cand), selected = sel %||% "")
  })

  observe({
    d <- raw_data()
    req(d)
    small <- names(d)[vapply(d, function(x) length(unique(x)) <= 50, logical(1))]
    small <- setdiff(small, c(input$batch_term, covariates()))
    guess <- small[tolower(small) %in% c("dx", "diagnosis", "group", "status", "control")]
    updateSelectInput(session, "ref_col", choices = c("All participants" = "", small),
                      selected = if (length(guess)) guess[1] else "")
  })

  observeEvent(input$ref_col, {
    d <- raw_data()
    if (is.null(d) || !nzchar(input$ref_col)) return()
    vals <- sort(unique(as.character(d[[input$ref_col]])))
    guess <- vals[tolower(vals) %in% c("cn", "control", "controls", "hc", "td", "healthy", "0")]
    updateSelectizeInput(session, "ref_values", choices = vals, selected = guess)
  })

  settings <- reactive({
    list(
      batch_term = if (nzchar(input$batch_term %||% "")) input$batch_term else NULL,
      ref_col    = if (nzchar(input$ref_col %||% "")) input$ref_col else NULL,
      ref_values = input$ref_values,
      min_ref    = max(1, input$min_ref %||% 100)
    )
  })

  # CHECKS BEFORE RUNNING -----------------------------------------------------

  checks <- reactive({
    msgs <- list()
    add <- function(type, text) msgs[[length(msgs) + 1]] <<- list(type = type, text = text)
    e <- selected_entries()
    d <- raw_data()
    if (!length(e)) add("danger", "No models selected.")
    if (is.null(d)) { add("info", "Upload data or use the example data."); return(msgs) }
    w <- work_data()
    s <- settings()

    unmapped <- covariates()[vapply(covariates(), function(v) !nzchar(input[[map_id(v)]] %||% ""), logical(1))]
    unmapped <- setdiff(unmapped, names(d))
    for (n in apply_derived(d, unmapped)$notes) add("info", n)
    al <- unlist(lapply(e, function(x) if (length(x$info$aliased)) paste0(x$label, " (", paste(x$info$aliased, collapse = "; "), ")")))
    if (length(al)) add("info", paste("Aliased coefficients set to zero:", paste(al, collapse = ", ")))
    comp <- unlist(lapply(e, function(x) if (length(x$info$compat)) compat_summary(x$info$compat)))
    if (length(comp)) {
      tab <- table(comp)
      for (k in names(tab)) add("info", sprintf("%d model(s) upgraded for the current gamlssTools: %s.", tab[[k]], k))
    }
    unused <- loaded()[unused_entries()]
    if (length(unused)) {
      ph <- unique(vapply(unused, entry_pheno, ""))
      add("info", sprintf("Models loaded for %d phenotype(s) not in the data are not used: %s%s.", length(ph),
                          paste(head(ph, 6), collapse = ", "), if (length(ph) > 6) ", ..." else ""))
    }
    skipped <- list()
    for (x in e) {
      miss <- setdiff(x$info$predictors, names(w))
      if (length(miss)) {
        k <- paste(miss, collapse = ", ")
        skipped[[k]] <- union(skipped[[k]], entry_pheno(x))
      }
    }
    for (k in names(skipped)) {
      add("warning", sprintf("%d phenotype(s) skipped because %s %s not in the data: %s%s", length(skipped[[k]]), k,
                             if (grepl(",", k)) "are" else "is", paste(head(skipped[[k]], 6), collapse = ", "),
                             if (length(skipped[[k]]) > 6) ", ..." else ""))
    }
    if (!length(scorable())) add("danger", "None of the selected models can be scored with these data.")

    need <- names(e)[vapply(e, function(x) x$info$needs_fit_data, logical(1))]
    if (length(need)) add("warning", paste("These models need their fitting data and will be skipped:",
                                           paste(need, collapse = ", ")))

    # factor levels the models have not seen
    for (v in setdiff(covariates(), s$batch_term)) {
      lv <- unique(unlist(lapply(e, function(x) x$info$levels[[v]])))
      if (!length(lv) || !v %in% names(w)) next
      bad <- setdiff(unique(as.character(w[[v]][!is.na(w[[v]])])), lv)
      if (length(bad)) add("warning", sprintf("%s: value(s) %s are not model levels (%s); those rows are skipped.",
                                              v, paste(bad, collapse = ", "), paste(lv, collapse = ", ")))
    }

    # numeric ranges: fitting data where supplied, otherwise the (padded)
    # fitted range stored with each smooth; rows outside it are not scored
    oor <- list()
    for (x in e) {
      if (!x$label %in% scorable()) next
      rng <- if (!is.null(x$fit_data)) {
        lapply(stats::setNames(nm = x$info$numeric), function(v) range(x$fit_data[[v]], na.rm = TRUE))
      } else x$info$ranges
      for (v in intersect(names(rng), names(w))) {
        r <- rng[[v]]
        nv <- suppressWarnings(as.numeric(w[[v]]))
        n_out <- sum(nv < r[1] - 1e-8 | nv > r[2] + 1e-8, na.rm = TRUE)
        if (n_out) {
          k <- sprintf("%s: %d value(s) outside the fitted range (%.4g to %.4g)", v, n_out, r[1], r[2])
          oor[[k]] <- c(oor[[k]], x$label)
        }
      }
    }
    for (k in names(oor)) {
      add("warning", sprintf("%s of %d model(s)%s; those rows are not scored for them.", k, length(oor[[k]]),
                             if (length(oor[[k]]) <= 3) paste0(" (", paste(oor[[k]], collapse = ", "), ")") else ""))
    }

    if (!is.null(s$batch_term) && s$batch_term %in% names(w)) {
      known <- unique(unlist(lapply(e, function(x) {
        if (s$batch_term %in% x$info$predictors) known_batch_levels(x$model, s$batch_term)
      })))
      lv <- unique(as.character(w[[s$batch_term]]))
      add("info", sprintf("%s: %d level(s) seen in training, %d new level(s) to adjust.",
                          s$batch_term, sum(lv %in% known), sum(!lv %in% known)))
      if (!is.null(s$ref_col) && !length(s$ref_values)) {
        add("danger", "Choose the reference group, or estimate offsets from all participants.")
      }
    } else if (is.null(s$batch_term)) {
      add("warning", "No batch variable: unseen studies or sites will be scored without adjustment.")
    }
    msgs
  })

  blocking <- reactive(any(vapply(checks(), function(m) m$type == "danger", logical(1))))

  output$run_hint <- renderUI({
    if (is.null(raw_data())) return(helpText(class = "mt-2", "Load data to begin."))
    if (blocking()) return(div(class = "text-danger small mt-2", icon("circle-xmark"),
                               "Resolve the issues listed on the Summary tab."))
    NULL
  })

  # RUN ---------------------------------------------------------------------

  results <- eventReactive(input$run, {
    req(raw_data())
    if (blocking()) {
      showNotification("Some inputs need attention before scoring; see Summary.", type = "error")
      req(FALSE)
    }
    s <- settings()
    w <- work_data()
    entries <- selected_entries()[scorable()]
    r <- withProgress(message = "Estimating centiles", value = 0, {
      score_all(entries, w, s$batch_term, s$ref_col, s$ref_values, s$min_ref,
                average_splits = !isFALSE(input$average_splits),
                progress = function(v, detail) setProgress(v, detail = detail))
    })
    r$data <- w
    r$settings <- s
    r$entries <- entries
    r
  })

  observeEvent(results(), {
    sc <- results()$scores
    ph <- unique(sc$phenotype)
    updateSelectInput(session, "fan_pheno", choices = ph, selected = ph[1])
    updateSelectInput(session, "cal_pheno", choices = ph, selected = ph[1])
    ids <- sc[!duplicated(sc$.row), c(".row", "id")]
    updateSelectizeInput(session, "participant", choices = stats::setNames(ids$.row, ids$id),
                         server = TRUE)
  })

  scores <- reactive({
    r <- results()
    validate(need(!is.null(r$scores) && nrow(r$scores), "No scores were produced; see Summary."))
    r$scores
  })

  # SUMMARY -------------------------------------------------------------------

  output$value_boxes <- renderUI({
    if (!isTruthy(input$run)) {
      return(card(class = "mb-3", card_body(
        h5("Out-of-sample centile estimation"),
        p("Load a dataset, list and load the models, check the covariates, set how site offsets are estimated, then press ",
          strong("Estimate centiles"), ". Messages about the data appear below before you run.")
      )))
    }
    sc <- results()$scores
    bs <- batch_summary(sc, results()$status, results()$settings$min_ref)
    n_scored <- if (is.null(sc)) 0 else length(unique(sc$.row[!is.na(sc$centile)]))
    layout_column_wrap(
      width = 1 / 4, class = "mb-3",
      value_box(span(icon("users"), "Participants scored"), n_scored, theme = "primary"),
      value_box(span(icon("brain"), "Phenotypes"), length(unique(sc$phenotype)), theme = "secondary"),
      value_box(span(icon("sliders"), "New sites adjusted"),
                if (is.null(bs)) 0 else sum(grepl("^new", bs$Handling))),
      value_box(span(icon("ban"), "Sites not scored"),
                if (is.null(bs)) 0 else sum(grepl("too few|failed", bs$Handling)))
    )
  })

  output$batch_table <- renderDT({
    validate(need(isTruthy(input$run), "Run the estimation to see how each batch was handled."))
    bs <- batch_summary(scores(), results()$status, results()$settings$min_ref)
    validate(need(!is.null(bs), "No batch variable was used."))
    dt <- datatable(bs, rownames = FALSE, selection = "none", options = list(dom = "tp", pageLength = 10))
    bad <- unique(bs$Handling[grepl("too few|failed|CHECK", bs$Handling)])
    if (length(bad)) dt <- formatStyle(dt, "Handling", color = styleEqual(bad, rep("#c25539", length(bad))))
    dt
  })

  output$messages <- renderUI({
    icons <- c(info = "circle-info", warning = "triangle-exclamation", danger = "circle-xmark")
    pre <- lapply(checks(), function(m) {
      div(class = paste0("msg msg-", m$type), icon(icons[[m$type]]), m$text)
    })
    post <- NULL
    if (isTruthy(input$run)) {
      lg <- results()$log
      txt <- unlist(lapply(names(lg), function(nm) {
        t <- unique(gsub("\n", " ", lg[[nm]]))
        t <- t[!grepl("^New levels of|outside the fitted range|extrapolat", t)]
        if (length(t)) stats::setNames(t, rep(nm, length(t)))
      }))
      if (length(txt)) {
        by_msg <- split(names(txt), unname(txt))
        post <- lapply(names(by_msg), function(m) {
          who <- unique(by_msg[[m]])
          div(class = "msg msg-warning",
              strong(if (length(who) <= 2) paste(who, collapse = ", ") else sprintf("%d models", length(who))),
              ": ", m)
        })
      }
    }
    if (isTruthy(input$run) && !is.null(results()$status)) {
      st <- results()$status
      fail <- st[grepl("^adjustment failed", st$status), ]
      if (nrow(fail)) {
        reasons <- table(sub("^adjustment failed: ", "", fail$status))
        hint <- if (any(grepl("unused argument|which.params|scale", names(reasons)))) {
          " The installed gamlss2charts lacks the predict_score() list method; install megardn/gamlss2charts@8ce3166 (see README)."
        } else ""
        post <- c(post, lapply(names(reasons), function(k) {
          div(class = "msg msg-danger", icon("circle-xmark"),
              sprintf("Site adjustment failed for %d site-model pair(s): %s.%s", reasons[[k]], k, hint))
        }))
      }
    }
    out <- c(pre, post)
    if (!length(out)) return(p(class = "text-muted", "No issues found."))
    tagList(out)
  })

  # CENTILES ------------------------------------------------------------------

  # the models behind one displayed phenotype (e.g. split A and B)
  fan_group <- reactive({
    req(input$fan_pheno)
    r <- results()
    r$entries[r$groups[[input$fan_pheno]]]
  })

  observeEvent(fan_group(), {
    info <- fan_group()[[1]]$info
    num <- info$numeric
    xsel <- c(intersect(c("age", "logAge_days", "age_days"), num), num[grepl("age", num, ignore.case = TRUE)], num)[1]
    updateSelectInput(session, "fan_x", choices = num, selected = xsel)
    w <- results()$data
    binary <- info$numeric[vapply(info$numeric, function(v) {
      vals <- unique(stats::na.omit(suppressWarnings(as.numeric(w[[v]]))))
      v %in% names(w) && length(vals) == 2 && (all(vals %in% c(0, 1)) || all(vals %in% c(-1, 1)))
    }, logical(1))]
    fac <- c(setdiff(info$factors, results()$settings$batch_term), binary)
    fsel <- c(fac[grepl("^sexEffect$", fac)], fac[grepl("sex|gender", fac, ignore.case = TRUE)], "")[1]
    updateSelectInput(session, "fan_facet", choices = c("None" = "", fac), selected = fsel)
  })

  fan_data <- reactive({
    grp <- fan_group()
    req(input$fan_x %in% grp[[1]]$info$numeric)
    r <- results()
    facet <- if (nzchar(input$fan_facet %||% "")) input$fan_facet else NULL
    fans <- lapply(grp, function(e) {
      bt <- if (!is.null(r$settings$batch_term) && r$settings$batch_term %in% e$info$predictors) r$settings$batch_term
      d <- prepare_for_model(e, r$data, bt)$data
      population_fan(e, d, input$fan_x, facet, bt)
    })
    fans <- Filter(Negate(is.null), fans)
    # with several split models, draw the average of their centile curves
    fan <- if (length(fans)) {
      stats::aggregate(y ~ x + centile + facet, data = do.call(rbind, fans), FUN = mean)
    }
    pts <- scores()[scores()$phenotype == input$fan_pheno, ]
    w <- r$data
    pts$x <- suppressWarnings(as.numeric(w[[input$fan_x]][pts$.row]))
    pts$facet <- if (is.null(facet)) "all" else as.character(w[[facet]][pts$.row])
    list(fan = fan, pts = pts, n_models = length(fans))
  })

  output$fan_plot <- renderPlotly({
    fd <- fan_data()
    validate(need(!is.null(fd$fan), "Population centile curves are available for gamlss models only."))
    fan <- fd$fan
    pts <- fd$pts
    pts$tip <- sprintf("%s<br>%s<br>Centile: %.3f<br>z: %.2f", pts$id, pts$batch, pts$centile, pts$z)
    fan$tip <- paste0(round(100 * fan$centile), "th centile")

    p <- ggplot(fan, aes(x, y))
    if (isTRUE(input$fan_raw)) {
      p <- p + geom_point(data = pts, aes(x, value, text = paste0(tip, "<br>(before adjustment)")),
                          colour = "grey70", size = 1, alpha = 0.6)
    }
    p <- p +
      geom_point(data = pts[!is.na(pts$harmonised), ],
                 aes(x, harmonised, colour = batch, text = tip), size = 1.4, alpha = 0.7) +
      geom_line(aes(group = centile, linewidth = centile == 0.5, text = tip), colour = col_navy) +
      scale_linewidth_manual(values = c(`TRUE` = 1.1, `FALSE` = 0.45), guide = "none") +
      labs(y = input$fan_pheno, colour = NULL)

    ax <- x_axis_spec(input$fan_x, range(c(fan$x, pts$x), na.rm = TRUE))
    p <- p + labs(x = ax$title)
    if (!is.null(ax$breaks)) p <- p + scale_x_continuous(breaks = ax$breaks, labels = ax$labels)
    if (length(unique(fan$facet)) > 1) {
      p <- p + facet_wrap(~facet, labeller = labeller(facet = function(f) facet_label(input$fan_facet, f)))
    }
    if (length(unique(pts$batch)) > 12) p <- p + guides(colour = "none")

    ggplotly(p, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = -0.15)) |>
      config(displaylogo = FALSE)
  })

  output$fan_caption <- renderText({
    n <- tryCatch(fan_data()$n_models, error = function(e) 1)
    paste0("Lines: population centiles (1, 5, 25, 50, 75, 95 and 99%) with site effects removed",
           if (isTRUE(n > 1)) sprintf(", averaged over the %d split models", n) else "", ", ",
           "other covariates held at the sample mean or most common value. Points: participants placed at ",
           "their estimated centile after removing their batch offset",
           if (isTRUE(input$fan_raw)) "; grey points show the unadjusted values." else ".")
  })

  centile_colours <- function(dt, cols, metric) {
    brks <- seq(0.01, 0.99, length.out = 99)
    pal <- grDevices::colorRampPalette(cmap_centile)(100)
    if (metric == "z") brks <- stats::qnorm(brks)
    formatStyle(dt, cols, backgroundColor = styleInterval(brks, pal))
  }

  output$score_table <- renderDT({
    w <- wide_scores(scores(), input$table_metric)
    ph <- setdiff(names(w), c("id", "batch"))
    names(w)[1:2] <- c("Participant", "Batch")
    datatable(w, rownames = FALSE, selection = "none",
              options = list(pageLength = 10, scrollX = TRUE, dom = "ftip")) |>
      formatRound(ph, 3) |>
      centile_colours(ph, input$table_metric)
  })

  output$dl_long <- downloadHandler(
    filename = function() paste0("brainchart_scores_long_", Sys.Date(), ".csv"),
    content = function(file) {
      sc <- scores()
      sc$.row <- NULL
      utils::write.csv(sc, file, row.names = FALSE)
    }
  )
  output$dl_wide <- downloadHandler(
    filename = function() paste0("brainchart_", input$table_metric, "_wide_", Sys.Date(), ".csv"),
    content = function(file) utils::write.csv(wide_scores(scores(), input$table_metric), file, row.names = FALSE)
  )

  # CALIBRATION ---------------------------------------------------------------

  cal_scores <- reactive({
    req(input$cal_pheno)
    sc <- scores()
    sc <- sc[sc$phenotype == input$cal_pheno & sc$reference & !is.na(sc$centile), ]
    if (all(is.na(sc$batch))) sc$batch <- "all"
    validate(need(nrow(sc) > 0, "No scored reference participants for this phenotype."))
    sc
  })

  output$cal_cdf <- renderPlot({
    sc <- cal_scores()
    p <- ggplot(sc, aes(centile, colour = batch)) +
      geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = 2) +
      stat_ecdf(linewidth = 0.8) +
      coord_equal() +
      labs(x = "Estimated centile", y = "Cumulative proportion", colour = NULL)
    if (length(unique(sc$batch)) > 12) p <- p + guides(colour = "none")
    p
  }, res = 110)

  output$cal_hist <- renderPlot({
    sc <- cal_scores()
    exp_n <- as.data.frame(table(batch = sc$batch))
    exp_n$y <- exp_n$Freq / 10
    ggplot(sc, aes(centile)) +
      geom_histogram(breaks = seq(0, 1, 0.1), fill = col_teal, colour = "white") +
      geom_hline(data = exp_n, aes(yintercept = y), linetype = 2, colour = col_navy) +
      facet_wrap(~batch, scales = "free_y") +
      scale_x_continuous(breaks = c(0, 0.5, 1)) +
      labs(x = "Estimated centile", y = "Participants")
  }, res = 110)

  output$cal_tests <- renderDT({
    sc <- cal_scores()
    tab <- run_quiet(gamlssTools::centile_coverage(centiles = sc$centile, data = sc,
                                                   group = "batch", plot = FALSE, test = "ks"))$value
    tab <- as.data.frame(tab)
    n <- as.data.frame(table(batch = sc$batch))
    tab <- merge(n, tab, by = "batch")
    names(tab)[names(tab) == "batch"] <- "Batch"
    names(tab)[names(tab) == "Freq"] <- "n"
    datatable(tab, rownames = FALSE, selection = "none", options = list(dom = "t", scrollX = TRUE)) |>
      formatStyle("ks_p", color = styleInterval(0.05, c("#c25539", "inherit")))
  })

  # INDIVIDUAL --------------------------------------------------------------

  indiv <- reactive({
    req(input$participant)
    sc <- scores()
    sc[sc$.row == as.integer(input$participant), ]
  })

  output$indiv_plot <- renderPlotly({
    x <- indiv()
    req(nrow(x))
    x$phenotype <- factor(x$phenotype, levels = rev(sort(unique(x$phenotype))))
    x$tip <- sprintf("%s<br>Value: %s<br>Centile: %.3f<br>z: %.2f",
                     x$phenotype, format(signif(x$value, 4), big.mark = ","), x$centile, x$z)
    n <- nlevels(x$phenotype)
    x$ypos <- as.integer(x$phenotype)
    bands <- data.frame(xmin = c(0.025, 0.25), xmax = c(0.975, 0.75), ymin = 0.4, ymax = n + 0.6)
    p <- ggplot(x, aes(centile, ypos)) +
      geom_rect(data = bands[1, ], aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                fill = "#eef3f6", inherit.aes = FALSE) +
      geom_rect(data = bands[2, ], aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                fill = "#dbe6ec", inherit.aes = FALSE) +
      geom_vline(xintercept = 0.5, colour = "grey60") +
      geom_segment(aes(x = 0.5, xend = centile, yend = ypos), colour = "grey70") +
      geom_point(aes(fill = centile, text = tip), shape = 21, size = 4, colour = col_navy) +
      scale_fill_gradientn(colours = cmap_centile, limits = c(0, 1), guide = "none") +
      scale_x_continuous(limits = c(0, 1), breaks = c(0.025, 0.25, 0.5, 0.75, 0.975),
                         labels = c("2.5", "25", "50", "75", "97.5")) +
      scale_y_continuous(breaks = seq_len(n), labels = levels(x$phenotype), expand = expansion(add = 0.1)) +
      labs(x = "Centile (%)", y = NULL,
           title = paste0(x$id[1], if (!is.na(x$batch[1])) paste0("  |  ", x$batch[1]))) +
      theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
            plot.title = element_text(size = 12))
    ggplotly(p, tooltip = "text") |> config(displaylogo = FALSE)
  })

  output$indiv_table <- renderDT({
    x <- indiv()[, c("phenotype", "value", "centile", "z")]
    names(x) <- c("Phenotype", "Value", "Centile", "z")
    datatable(x, rownames = FALSE, selection = "none",
              options = list(dom = "t", pageLength = 50, scrollX = TRUE)) |>
      formatRound(c("Value", "Centile", "z"), 3)
  })
}
