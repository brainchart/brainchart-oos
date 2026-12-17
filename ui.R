ui <- page_navbar(
  title = tags$span(
    if (file.exists("www/logo_full.svg")) img(src = "logo_full.svg", height = 28, class = "me-2"),
    "BrainChart"
  ),
  window_title = "BrainChart: out-of-sample centiles",
  theme = app_theme,
  bg = col_navy,
  inverse = TRUE,
  fillable = FALSE,
  header = tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "brainchart.css")),

  # SIDEBAR: THE WORKFLOW ------------------------------------------------------
  sidebar = sidebar(
    width = 340,
    accordion(
      id = "steps",
      open = c("1  New data", "2  Models"),
      accordion_panel(
        "1  New data", icon = icon("table"),
        fileInput("data_upload", NULL, accept = c(".csv", ".tsv", ".txt"),
                  placeholder = "CSV with one row per scan"),
        actionLink("load_example", "Use example data")
      ),
      accordion_panel(
        "2  Models", icon = icon("layer-group"),
        radioButtons("model_source", NULL, inline = TRUE,
                     c("GitHub" = "github", "Local folder" = "local", "Upload" = "upload")),
        conditionalPanel(
          "input.model_source == 'github'",
          textInput("gh_link", "Repository, folder or file link", value = default_model_link),
          actionButton("gh_load", "List models", icon = icon("github"), class = "btn-sm btn-outline-secondary")
        ),
        conditionalPanel(
          "input.model_source == 'local'",
          textInput("local_dir", "Folder on the machine running the app", value = default_local_dir),
          actionButton("local_load", "List models", icon = icon("folder-open"), class = "btn-sm btn-outline-secondary")
        ),
        conditionalPanel(
          "input.model_source == 'upload'",
          fileInput("model_upload", NULL, accept = ".rds", multiple = TRUE, placeholder = ".rds model files")
        ),
        uiOutput("catalogue_status"),
        conditionalPanel(
          "output.is_brainchart",
          radioButtons("total_set", "Brain-size correction",
                       c("Uncorrected" = "FALSE", "Corrected" = "TRUE", "Both" = "both")),
          checkboxInput("average_splits", "Average the split A and B models (as published)", TRUE)
        ),
        selectizeInput("phenos", "Phenotypes", choices = NULL, multiple = TRUE,
                       options = list(placeholder = "All phenotypes in the data",
                                      plugins = list("remove_button"))),
        div(class = "d-flex gap-2",
            actionButton("load_models", "Load models", icon = icon("download"), class = "btn-sm btn-primary"),
            actionLink("clear_models", "Clear list", class = "small align-self-center")),
        uiOutput("model_status"),
        tags$details(class = "mt-2 small",
          tags$summary("Models needing their fitting data"),
          fileInput("fitdata_upload", NULL, accept = c(".csv", ".tsv", ".txt"))
        )
      ),
      accordion_panel(
        "3  Covariates", icon = icon("table-columns"),
        uiOutput("mapping_ui")
      ),
      accordion_panel(
        "4  Site adjustment", icon = icon("sliders"),
        selectInput("batch_term", "Site (batch) variable", choices = NULL),
        helpText("Sites not in the training data have their offsets estimated from this data and removed."),
        selectInput("ref_col", "Estimate offsets from", choices = c("All participants" = "")),
        conditionalPanel(
          "input.ref_col !== ''",
          selectizeInput("ref_values", "Reference group", choices = NULL, multiple = TRUE)
        ),
        numericInput("min_ref", "Minimum reference participants per site", value = 100, min = 1, step = 1),
        helpText("Sites below this number are left unscored. 100 is the default of the BrainChart scoring pipeline; up to three shifts are estimated per site, so smaller groups give noisy scores.")
      )
    ),
    actionButton("run", "Estimate centiles", icon = icon("play"), class = "btn-primary w-100"),
    uiOutput("run_hint")
  ),

  # RESULTS ----------------------------------------------------------------------
  nav_panel(
    "Summary", icon = icon("gauge"),
    uiOutput("value_boxes"),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Batches"), DTOutput("batch_table")),
      card(card_header("Checks and messages"), uiOutput("messages"))
    )
  ),

  nav_panel(
    "Centiles", icon = icon("chart-line"),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      selectInput("fan_pheno", "Phenotype", choices = NULL),
      selectInput("fan_x", "x-axis", choices = NULL),
      selectInput("fan_facet", "Panels", choices = NULL),
      checkboxInput("fan_raw", "Show values before batch adjustment", FALSE)
    ),
    card(full_screen = TRUE, card_body(plotlyOutput("fan_plot", height = 520)),
         card_footer(textOutput("fan_caption"))),
    card(
      card_header(class = "d-flex justify-content-between align-items-center",
                  "Scores",
                  div(radioButtons("table_metric", NULL, c("Centile" = "centile", "z-score" = "z"),
                                   inline = TRUE),
                      downloadButton("dl_wide", "Wide", class = "btn-sm"),
                      downloadButton("dl_long", "Long", class = "btn-sm"))),
      DTOutput("score_table")
    )
  ),

  nav_panel(
    "Calibration", icon = icon("scale-balanced"),
    p(class = "text-muted",
      "Reference participants should be spread evenly across centiles in every batch. ",
      "Systematic departures suggest a batch was too small or differs from the training population in ways the model does not capture."),
    layout_columns(col_widths = 4, selectInput("cal_pheno", "Phenotype", choices = NULL)),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, card_header("Cumulative distribution of centiles"),
           plotOutput("cal_cdf", height = 420)),
      card(full_screen = TRUE, card_header("Centile histogram by batch"),
           plotOutput("cal_hist", height = 420))
    ),
    card(card_header("Uniformity tests (reference participants)"), DTOutput("cal_tests"))
  ),

  nav_panel(
    "Individual", icon = icon("user"),
    layout_columns(col_widths = 4, selectizeInput("participant", "Participant", choices = NULL)),
    layout_columns(
      col_widths = c(7, 5),
      card(full_screen = TRUE, plotlyOutput("indiv_plot", height = 420)),
      card(DTOutput("indiv_table"))
    )
  ),

  nav_panel(
    "Models", icon = icon("circle-info"),
    card(card_header("Loaded models"), DTOutput("model_table")),
    card(card_header("About"), includeMarkdown("about.md"))
  ),

  nav_spacer(),
  nav_item(tags$a(icon("github"), "Lifespan", href = "https://github.com/ucam-department-of-psychiatry/Lifespan",
                  target = "_blank")),
  nav_item(tags$a(icon("github"), "gamlssTools", href = "https://github.com/BGDlab/gamlssTools/tree/dev",
                  target = "_blank"))
)
