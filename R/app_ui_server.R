# ==========================================================================
# PCDS Shiny application: user interface and server
# (moved from the stand-alone app.R into package functions)
# ==========================================================================

#' @noRd
pcds_version <- function() {
  as.character(utils::packageVersion("PCDStudio"))
}

#' @noRd
pcds_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bootswatch = "flatly",
    bg = "#080D24",
    fg = "#E8ECFF",
    primary = "#7447F5",
    secondary = "#9AA7CF",
    success = "#28D6A2",
    warning = "#F4B860",
    danger = "#FF6F91",
    info = "#35D8F2",
    base_font = font_google("Inter", local = FALSE),
    heading_font = font_google("Inter", local = FALSE),
    code_font = font_google("JetBrains Mono", local = FALSE)
  )
}

#' @noRd
pcds_app_ui <- function() {
  theme_pcds <- pcds_theme()
  page_fillable(
    theme = theme_pcds,
    class = "pcds-app",
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "pcds-assets/pcds.css"),
      # 3D experience layer (presentation only; delete these two lines to revert)
      tags$link(rel = "stylesheet", type = "text/css", href = "pcds-assets/pcds-3d.css"),
      tags$link(rel = "stylesheet", type = "text/css", href = "pcds-assets/pcds-layout.css"),
      tags$script(src = "pcds-assets/pcds-3d.js", defer = NA),
      # Local MathJax bundle and dedicated renderer (loaded in this order).
      tags$script(HTML('window.MathJax = { tex: { inlineMath: [["\\\\(", "\\\\)"]], displayMath: [["\\\\[", "\\\\]"]], processEscapes: true }, svg: { fontCache: "global" }, startup: { typeset: false } };')),
      tags$script(src = "pcds-assets/mathjax/tex-svg-full.js"),
      tags$script(src = "pcds-assets/pcds-mathjax.js")
    ),
    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        open = "desktop",
        title = div(class = "brand",
          div(class = "brand-mark", icon("atom")),
          div(class = "brand-text",
            div(class = "brand-name", "PCDS"),
            div(class = "brand-subtitle", "RESEARCH EDITION")
          )
        ),
        div(class = "project-switcher",
          div(class = "eyebrow", "ACTIVE RESEARCH PROJECT"),
          textInput("project_name", NULL, value = "Physics Diagnostics Project", width = "100%")
        ),
        div(class = "eyebrow nav-label", "RESEARCH WORKFLOW"),
        navset_pill_list(
          id = "main_nav",
          selected = "learning_center",  # app opens on the Interactive Learning Center
          well = FALSE,
          widths = c(12, 12),
          nav_panel(title = tagList(icon("graduation-cap"), "Interactive Learning Center"), value = "learning_center"),
          nav_panel(title = tagList(icon("box-archive"), "Project Workspace"), value = "project"),
          nav_panel(title = tagList(icon("gauge-high"), "Overview"), value = "overview"),
          nav_menu(title = tagList(icon("database"), "Data & Specification"),
            nav_panel("Data Management", value = "data"),
            nav_panel("Attribute Specification", value = "attributes"),
            nav_panel("Q-Matrix Development", value = "qmatrix"),
            nav_panel("Q-Matrix Validation", value = "validation")
          ),
          nav_menu(title = tagList(icon("brain"), "Model Analytics"),
            nav_panel("CDM Estimation", value = "estimation"),
            nav_panel("Model Evaluation", value = "evaluation"),
            nav_panel("Comparative Cohorts", value = "comparative")
          ),
          nav_panel(title = tagList(icon("microscope"), "Diagnostic Reporting"), value = "diagnostics"),
          nav_panel(title = tagList(icon("book-open"), "Publication Studio"), value = "reports")

        ),
        div(class = "sidebar-footer",
          div(class = "sidebar-status-line",
            div(class = "status-dot pulsing"),
            span("Local Research Environment")
          ),
          div(class = "version-label", paste0("PCDS v", pcds_version(), " \u00B7 Research Edition"))
        )
      ),
      div(class = "topbar",
        div(class = "topbar-left",
          div(class = "eyebrow", "PHYSICS COGNITIVE DIAGNOSTIC STUDIO \u00B7 PSYCHOMETRIC WORKBENCH"),
          div(class = "topbar-title", textOutput("page_title", inline = TRUE))
        ),
        div(class = "topbar-right",
          uiOutput("project_status"),
          actionButton("save_project_nav", tagList(icon("floppy-disk"), "Save / Load .pcds"), class = "btn btn-outline-success btn-sm"),
          actionButton("reset_project", tagList(icon("arrow-rotate-left"), "New Session"), class = "btn btn-outline-primary btn-sm")
        )
      ),
      div(class = "workspace",
        uiOutput("workflow_banner"),
        uiOutput("active_page")
      )
    )
  )
}

#' @noRd
pcds_app_server <- function(input, output, session) {
  state <- reactiveValues(
    data = NULL,
    data_name = NULL,
    data_valid = FALSE,
    attributes = data.frame(
      code = character(), name = character(), definition = character(),
      stringsAsFactors = FALSE
    ),
    Q = NULL,
    q_valid = FALSE,
    q_validated = FALSE,
    q_versions = list(),
    fit = NULL,
    fit_model = NULL,
    fit_message = NULL,
    models = list(),
    metadata = NULL,
    dataset_versions = list(),
    estimation_history = list(),
    comparative_studies = list(),
    audit_log = list(),
    is_dirty = FALSE,
    project_created = Sys.time()
  )

  page_titles <- c(
    project = "Research Project Management & Session Persistence",
    overview = "Research Overview & Project Telemetry",
    data = "Data Management & Diagnostics Screening",
    attributes = "Cognitive Attribute Specification",
    qmatrix = "Q-Matrix Development & Incidence Mapping",
    validation = "Q-Matrix Structural & Empirical Validation",
    estimation = "Cognitive Diagnostic Model Estimation",
    evaluation = "Psychometric Model Evaluation & Item Fit",
    diagnostics = "Individual Diagnostic Analysis & Reporting",
    comparative = "Comparative Study & Longitudinal Cohort Analysis",
    reports = "Publication-Ready Academic Reporting & Visualization Studio",
    learning_center = "Interactive Learning Center \u00B7 Explore, Understand, Interpret"
  )

  output$page_title <- renderText({
    page_titles[[input$main_nav %||% "overview"]]
  })

  output$project_status <- renderUI({
    tagList(
      span(class = if (is.null(state$data)) "status-chip chip-warning" else "status-chip chip-success",
        span(class = "status-dot pulsing"),
        if (is.null(state$data)) "Awaiting Data" else paste0("Data: ", nrow(state$data), " Examinees \u00D7 ", ncol(state$data), " Items")
      ),
      if (!is.null(state$fit)) {
        span(class = "status-chip chip-info",
          icon("calculator"),
          paste0("Calibrated: ", state$fit_model)
        )
      }
    )
  })

  output$workflow_banner <- renderUI({
    req(input$main_nav)
    if (identical(input$main_nav, "learning_center")) return(NULL)
    stages <- c("data", "attributes", "qmatrix", "validation",
                "estimation", "evaluation", "diagnostics")
    labels <- c("Data Prep", "Attributes", "Q-Matrix", "Validation",
                "Estimation", "Evaluation", "Reporting")
    active <- match(input$main_nav, stages)
    if (is.na(active)) active <- 0
    div(class = "workflow-strip",
      div(class = "workflow-heading",
        div(class = "d-flex align-items-center gap-2",
          span(class = "eyebrow", "PSYCHOMETRIC CALIBRATION PIPELINE"),
          span(class = "badge bg-light text-secondary border",
            if (active == 0) "Workspace Overview" else paste0("Workflow Stage 0", active, " of 07")
          )
        ),
        div(class = "workflow-count",
          if (active == 0) "Stage Overview"
          else paste0(round(active / length(stages) * 100), "% Trajectory")
        )
      ),
      div(class = "workflow-track",
        lapply(seq_along(stages), function(i) {
          cls <- if (i < active) "workflow-step complete" else if (i == active) "workflow-step active" else "workflow-step"
          div(class = cls,
            div(class = "workflow-number", if (i < active) icon("check") else i),
            div(class = "workflow-label", labels[[i]])
          )
        })
      )
    )
  })

  output$active_page <- renderUI({
    switch(input$main_nav %||% "overview",
      project = project_ui("project"),
      overview = overview_ui("overview"),
      data = data_ui("data"),
      attributes = attributes_ui("attributes"),
      qmatrix = qmatrix_ui("qmatrix"),
      validation = validation_ui("validation"),
      estimation = estimation_ui("estimation"),
      evaluation = evaluation_ui("evaluation"),
      diagnostics = diagnostics_ui("diagnostics"),
      comparative = comparative_ui("comparative"),
      reports = mod_reports_ui("reports"),
      learning_center = learning_center_ui("learning_center"),
      overview_ui("overview")
    )
  })

  project_server("project", state, input, session)
  overview_server("overview", state, input, session)
  data_server("data", state, input, session)
  attributes_server("attributes", state, input, session)
  qmatrix_server("qmatrix", state, input, session)
  validation_server("validation", state, input, session)
  estimation_server("estimation", state, input, session)
  evaluation_server("evaluation", state, input)
  diagnostics_server("diagnostics", state, input, session)
  comparative_server("comparative", state, input, session)
  mod_reports_server("reports", state)
  learning_center_server("learning_center")

  observeEvent(input$save_project_nav, {
    bslib::nav_select("main_nav", selected = "project", session = session)
  })

  observeEvent(input$reset_project, {
    state$data <- NULL
    state$data_name <- NULL
    state$data_valid <- FALSE
    state$attributes <- data.frame(code = character(), name = character(), definition = character(), stringsAsFactors = FALSE)
    state$Q <- NULL
    state$q_valid <- FALSE
    state$q_validated <- FALSE
    state$q_versions <- list()
    state$fit <- NULL
    state$fit_model <- NULL
    state$fit_message <- NULL
    state$models <- list()
    state$metadata <- NULL
    state$dataset_versions <- list()
    state$estimation_history <- list()
    state$comparative_studies <- list()
    state$audit_log <- list()
    state$is_dirty <- FALSE
    updateTextInput(session, "project_name", value = "Physics Diagnostics Project")
    bslib::nav_select("main_nav", selected = "overview", session = session)
    showNotification("A new analysis session has been initialized.", type = "message")
  })
}
