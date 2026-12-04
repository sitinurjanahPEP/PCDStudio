# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Research Overview & Telemetry Dashboard Module -- Research Edition v2.0.0
# ==========================================================================

overview_ui <- function(id) {
  ns <- NS(id)
  div(class = "overview-dashboard pcds-command-center",
    div(class = "pcds-dashboard-heading",
      div(
        div(class = "pcds-eyebrow", "PCDS / RESEARCH COMMAND CENTER"),
        h2("Research Command Center"),
        p("A consolidated view of project readiness, calibration, and psychometric evidence.")
      ),
      div(class = "pcds-heading-status",
        span(class = "pcds-live-dot"),
        span("Research workspace")
      )
    ),
    # Project Command Center
    div(class = "pcds-project-command",
      div(class = "pcds-project-main",
        div(class = "pcds-section-kicker", "ACTIVE PROJECT"),
        h3(textOutput(ns("project_title"), inline = TRUE)),
        div(class = "pcds-project-meta",
          span(icon("database"), textOutput(ns("project_dataset"), inline = TRUE)),
          span(icon("flask"), textOutput(ns("research_mode"), inline = TRUE)),
          span(icon("calendar"), textOutput(ns("project_session"), inline = TRUE))
        )
      ),
      div(class = "pcds-project-side",
        div(class = "pcds-model-label", "ACTIVE MODEL"),
        uiOutput(ns("active_model_badge")),
        div(class = "pcds-project-side-foot", uiOutput(ns("project_readiness")))
      )
    ),
    # KPI strip
    div(class = "pcds-kpi-grid",
      div(class = "pcds-kpi-card", div(class = "pcds-kpi-icon cyan", icon("users")), div(class = "pcds-kpi-copy", span("EXAMINEES"), strong(textOutput(ns("n_person"), inline=TRUE)), tags$small(uiOutput(ns("n_person_foot"))))),
      div(class = "pcds-kpi-card", div(class = "pcds-kpi-icon purple", icon("list-check")), div(class = "pcds-kpi-copy", span("ASSESSMENT ITEMS"), strong(textOutput(ns("n_item"), inline=TRUE)), tags$small(uiOutput(ns("n_item_foot"))))),
      div(class = "pcds-kpi-card", div(class = "pcds-kpi-icon blue", icon("network-wired")), div(class = "pcds-kpi-copy", span("ATTRIBUTES"), strong(textOutput(ns("n_attr"), inline=TRUE)), tags$small(uiOutput(ns("n_attr_foot"))))),
      div(class = "pcds-kpi-card", div(class = "pcds-kpi-icon mint", icon("calculator")), div(class = "pcds-kpi-copy", span("CALIBRATION"), strong(textOutput(ns("model_status"), inline=TRUE)), tags$small(uiOutput(ns("model_status_foot")))))
    ),
    # Analysis overview and diagnostic insights
    div(class = "pcds-dashboard-grid pcds-overview-grid",
      div(class = "pcds-panel pcds-panel-overview",
        div(class = "pcds-panel-heading", div(div(class="pcds-section-kicker", "ANALYSIS OVERVIEW"), h4("Project specification")), span(class="pcds-panel-index", "01")),
        uiOutput(ns("project_info"))
      ),
      div(class = "pcds-panel pcds-panel-diagnostics",
        div(class = "pcds-panel-heading", div(div(class="pcds-section-kicker", "DIAGNOSTIC INSIGHTS"), h4("Data quality signals")), span(class="pcds-panel-index", "02")),
        uiOutput(ns("quality_screening_info"))
      )
    ),
    # Dominant evidence region
    div(class = "pcds-panel pcds-evidence-panel",
      div(class = "pcds-panel-heading",
        div(div(class = "pcds-section-kicker", "PSYCHOMETRIC EVIDENCE"), h4("Analytical evidence"), p("Visuals appear when their underlying data are available.")),
        span(class = "pcds-evidence-tag", icon("chart-line"), " DATA-DRIVEN")
      ),
      div(class = "pcds-evidence-grid",
        div(class = "pcds-evidence-card", div(class="pcds-evidence-title", "Attribute coverage"), uiOutput(ns("attribute_saturation_viz"))),
        div(class = "pcds-evidence-card", div(class="pcds-evidence-title", "Item difficulty"), uiOutput(ns("difficulty_spectrum_viz"))),
        div(class = "pcds-evidence-card pcds-evidence-wide", div(class="pcds-evidence-title", "Model comparison"), uiOutput(ns("model_comparison_viz")))
      )
    ),
    # Workflow and next action
    div(class = "pcds-dashboard-grid pcds-bottom-grid",
      div(class = "pcds-panel pcds-workflow-panel",
        div(class = "pcds-panel-heading", div(div(class="pcds-section-kicker", "RESEARCH WORKFLOW"), h4("Progress tracker")), span(class="pcds-panel-index", "03")),
        uiOutput(ns("progress")),
        div(class="pcds-next-action", uiOutput(ns("next_action_button")))
      ),
      div(class = "pcds-panel pcds-method-panel",
        div(class = "pcds-section-kicker", "METHODOLOGICAL REMINDER"),
        h4("Protect the validity of diagnostic inference"),
        p("Attribute mastery classifications should be interpreted only after reviewing Q-matrix quality, model convergence, item fit, and uncertainty."),
        div(class="pcds-method-rule", icon("shield-check"), span("Do not treat calibration success alone as evidence of model adequacy."))
      )
    )
  )
}

overview_server <- function(id, state, input, parent_session = NULL) {
  moduleServer(id, function(input, output, session) {
    target_session <- reactive({
      parent_session %||% session$parent %||% session
    })

    # Project Command Center context
    output$project_title <- renderText({
      md <- state$metadata
      nm <- if (is.list(md)) md$project_name %||% md$name else NULL
      nm <- nm %||% tryCatch(target_session()$input$project_name, error=function(e) NULL)
      if (is.null(nm) || !nzchar(as.character(nm))) "Untitled research project" else as.character(nm)
    })
    output$project_dataset <- renderText({ if (is.null(state$data)) "No dataset loaded" else state$data_name %||% "Imported dataset" })
    output$research_mode <- renderText({
      # Do not infer empirical/simulation provenance from matrix dimensions or values.
      md <- state$metadata
      mode <- if (is.list(md)) md$research_mode %||% md$data_origin %||% md$source_type else NULL
      if (is.null(mode) || !nzchar(as.character(mode))) "Research mode not identified" else as.character(mode)
    })
    output$project_session <- renderText({ paste("Session", format(state$project_created, "%d %b %Y")) })
    output$active_model_badge <- renderUI({
      if (is.null(state$fit_model)) span(class="pcds-model-none", "Not calibrated")
      else span(class="pcds-model-active", icon("check-circle"), state$fit_model)
    })
    output$project_readiness <- renderUI({
      st <- stages_status()
      span(class="pcds-readiness", sprintf("%d / %d stages verified", st$complete_count, length(st$stages)))
    })

    # Telemetry KPI Extractors
    output$n_person <- renderText({
      if (is.null(state$data)) "\u2014" else format(nrow(state$data), big.mark = ",")
    })
    output$n_person_foot <- renderUI({
      if (is.null(state$data)) return(span(class = "text-muted small", icon("users"), " Awaiting response data"))
      n_na <- sum(is.na(state$data))
      pct_clean <- round((1 - (n_na / (nrow(state$data) * ncol(state$data)))) * 100, 1)
      tagList(icon("users"), sprintf(" %s valid cells (%s%% complete)", format(nrow(state$data), big.mark=","), pct_clean))
    })

    output$n_item <- renderText({
      if (is.null(state$data)) "\u2014" else as.character(ncol(state$data))
    })
    output$n_item_foot <- renderUI({
      if (is.null(state$data)) return(span(class = "text-muted small", icon("list-check"), " Awaiting item definitions"))
      p_vals <- colMeans(state$data, na.rm = TRUE)
      tagList(icon("chart-line"), sprintf(" Mean p = %.2f (range: %.2f - %.2f)", mean(p_vals), min(p_vals), max(p_vals)))
    })

    output$n_attr <- renderText({
      k <- if (!is.null(state$Q)) ncol(state$Q) else nrow(state$attributes)
      if (k == 0) "\u2014" else as.character(k)
    })
    output$n_attr_foot <- renderUI({
      k <- if (!is.null(state$Q)) ncol(state$Q) else nrow(state$attributes)
      if (k == 0) return(span(class = "text-muted small", icon("network-wired"), " No attributes defined"))
      n_classes <- 2^k
      tagList(icon("cubes-stacked"), sprintf(" 2^%d = %s latent attribute profiles", k, format(n_classes, big.mark=",")))
    })

    output$model_status <- renderText({
      if (is.null(state$fit)) "Awaiting run" else state$fit_model %||% "Calibrated"
    })
    output$model_status_foot <- renderUI({
      if (is.null(state$fit)) {
        return(span(class = "text-muted small", icon("calculator"), " Select CDM model to estimate"))
      }
      fit_obj <- state$fit
      conv_text <- if (isTRUE(fit_obj$converged)) "Converged" else "Not Converged"
      tagList(
        icon("circle-check"),
        sprintf(" %s (AIC: %.1f, iters: %d)", conv_text, fit_obj$AIC %||% 0, fit_obj$n_iter %||% 0)
      )
    })

    # Dynamic 7-Stage Workflow Progress
    stages_status <- reactive({
      # 1. Data Management
      s1_state <- if (is.null(state$data)) "pending"
                  else if (!isTRUE(state$data_valid)) "invalid"
                  else if (anyNA(state$data)) "warning"
                  else "completed"
      s1_msg <- if (s1_state == "completed") "Response data validated (100% complete)"
                else if (s1_state == "warning") "Response data imported with missing values (NA)"
                else if (s1_state == "invalid") "Response data validation failed"
                else "No response data loaded"

      # 2. Attribute Specification
      k <- nrow(state$attributes)
      s2_state <- if (k >= 2) "completed" else if (k == 1) "warning" else "pending"
      s2_msg <- if (s2_state == "completed") sprintf("%d cognitive attributes registered", k)
                else if (s2_state == "warning") "Only 1 attribute specified (min 2 recommended)"
                else "No cognitive attributes specified"

      # 3. Q-Matrix Development
      s3_state <- if (is.null(state$Q)) "pending"
                  else if (any(rowSums(state$Q) == 0) || any(colSums(state$Q) == 0)) "invalid"
                  else "completed"
      s3_msg <- if (s3_state == "completed") sprintf("Q-matrix defined (%d items \u00D7 %d attributes)", nrow(state$Q), ncol(state$Q))
                else if (s3_state == "invalid") "Q-matrix contains unmeasured items or attributes"
                else "Q-matrix not yet initialized"

      # 4. Q-Matrix Validation
      s4_state <- if (!isTRUE(state$q_validated)) "pending"
                  else {
                    # Check identifiability
                    adv <- tryCatch(pcds_qmatrix_advanced_diagnostics(state$Q), error = function(e) NULL)
                    if (!is.null(adv) && !isTRUE(adv$is_identifiable)) "warning" else "completed"
                  }
      s4_msg <- if (s4_state == "completed") "Q-matrix structurally validated (I_K identifiable)"
                else if (s4_state == "warning") "Structural validation passed, but some attributes lack single-attribute items"
                else "Structural validation not yet executed"

      # 5. CDM Estimation
      s5_state <- if (is.null(state$fit)) "pending"
                  else if (isTRUE(state$fit$converged)) "completed"
                  else "warning"
      s5_msg <- if (s5_state == "completed") sprintf("%s model successfully converged", state$fit_model)
                else if (s5_state == "warning") sprintf("%s estimation reached max iterations without full convergence", state$fit_model)
                else "Model estimation not yet executed"

      # 6. Model Evaluation
      fit_has_eval <- !is.null(state$fit) && any(c("AIC", "BIC", "logLik", "item_fit", "fit_indices") %in% names(state$fit))
      s6_state <- if (is.null(state$fit)) "pending" else if (fit_has_eval) "completed" else "warning"
      s6_msg <- if (s6_state == "completed") "At least one evaluation output is available; inspect full diagnostics before interpretation"
                else if (s6_state == "warning") "Calibration exists, but evaluation evidence is incomplete" else "Model evaluation pending estimation"

      # 7. Diagnostic & Reporting
      s7_state <- if (is.null(state$fit)) "pending"
                  else if (!is.null(state$fit$map) && length(state$fit$map) > 0) "completed"
                  else "warning"
      s7_msg <- if (s7_state == "completed") "MAP examinee classifications & accuracy telemetry ready"
                else "Diagnostic classifications pending"

      list(
        stages = list(
          list(id = "data", name = "01 Data Screening", state = s1_state, message = s1_msg),
          list(id = "attributes", name = "02 Attributes", state = s2_state, message = s2_msg),
          list(id = "qmatrix", name = "03 Q-Matrix", state = s3_state, message = s3_msg),
          list(id = "validation", name = "04 Validation", state = s4_state, message = s4_msg),
          list(id = "estimation", name = "05 Calibration", state = s5_state, message = s5_msg),
          list(id = "evaluation", name = "06 Evaluation", state = s6_state, message = s6_msg),
          list(id = "diagnostics", name = "07 Reporting", state = s7_state, message = s7_msg)
        ),
        ready_count = sum(c(s1_state, s2_state, s3_state, s4_state, s5_state, s6_state, s7_state) %in% c("completed", "warning")),
        complete_count = sum(c(s1_state, s2_state, s3_state, s4_state, s5_state, s6_state, s7_state) == "completed")
      )
    })

    output$progress <- renderUI({
      st <- stages_status()
      pct <- round((st$complete_count / length(st$stages)) * 100)

      div(
        div(class = "d-flex justify-content-between align-items-center mb-2",
          span(class = "small font-monospace text-secondary",
               sprintf("%d of %d milestones fully validated", st$complete_count, length(st$stages))),
          span(class = "badge bg-primary px-2 py-1", sprintf("%d%% Verified", pct))
        ),
        div(class = "pcds-progress mb-3",
          div(class = "pcds-progress-fill", style = paste0("width: ", pct, "%"))
        ),
        div(class = "milestone-list",
          lapply(st$stages, function(s) {
            badge_icon <- switch(s$state,
              completed = icon("circle-check"),
              warning = icon("triangle-exclamation"),
              invalid = icon("circle-xmark"),
              pending = icon("circle")
            )
            badge_cls <- switch(s$state,
              completed = "milestone-check done text-success",
              warning = "milestone-check text-warning",
              invalid = "milestone-check text-danger",
              pending = "milestone-check text-muted"
            )
            div(class = "milestone d-flex align-items-center justify-content-between py-1 border-bottom",
              div(class = "d-flex align-items-center gap-2",
                span(class = badge_cls, badge_icon),
                strong(class = "small", s$name),
                span(class = "text-muted small", paste("\u2014", s$message))
              ),
              span(class = paste("badge", switch(s$state,
                completed = "bg-success-subtle text-success border border-success-subtle",
                warning = "bg-warning-subtle text-warning border border-warning-subtle",
                invalid = "bg-danger-subtle text-danger border border-danger-subtle",
                pending = "bg-light text-secondary border"
              )), toupper(s$state))
            )
          })
        )
      )
    })

    # Recommended Next Action Button
    output$next_action_button <- renderUI({
      st <- stages_status()
      for (s in st$stages) {
        if (s$state %in% c("pending", "warning", "invalid")) {
          target_stage <- s$id
          target_label <- switch(target_stage,
            data = "Enter Data Management",
            attributes = "Define Attributes",
            qmatrix = "Develop Q-Matrix",
            validation = "Run Q-Matrix Validation",
            estimation = "Proceed to Model Calibration",
            evaluation = "Inspect Model Evaluation",
            diagnostics = "Generate Diagnostic Report"
          )
          return(
            actionButton(session$ns("btn_jump_stage"), tagList(target_label, icon("arrow-right")),
                         class = "btn btn-primary btn-sm", onclick = sprintf("Shiny.setInputValue('%s', '%s')", session$ns("jump_target"), target_stage))
          )
        }
      }
      span(class = "text-success fw-bold small", icon("circle-check"), " Analysis pipeline fully completed!")
    })

    observeEvent(input$jump_target, {
      req(input$jump_target)
      tryCatch({
        bslib::nav_select("main_nav", selected = input$jump_target, session = target_session())
      }, error = function(e) NULL)
    })

    # Active Project Telemetry Details
    output$project_info <- renderUI({
      proj_name <- tryCatch(target_session()$input$project_name, error = function(e) NULL) %||% "Physics Diagnostics Project"
      q_density <- if (!is.null(state$Q)) sprintf("%.2f%% (%d non-zero entries)", (sum(state$Q) / (nrow(state$Q) * ncol(state$Q))) * 100, sum(state$Q)) else "\u2014"

      tagList(
        div(class = "info-row", span("Project Title", class = "info-label"), strong(proj_name)),
        div(class = "info-row", span("Response Dataset", class = "info-label"), strong(state$data_name %||% "No dataset loaded")),
        div(class = "info-row", span("Response Format", class = "info-label"), span(class = "badge bg-light text-dark border", if (is.null(state$data)) "Not available" else "Inspect dataset coding")),
        div(class = "info-row", span("Q-Matrix Density", class = "info-label"), strong(q_density)),
        div(class = "info-row", span("Session Models", class = "info-label"), strong(paste(c(names(state$models), if(is.null(state$fit)) "None"), collapse = ", "))),
        div(class = "info-row", span("Active Focus Model", class = "info-label"),
          if (!is.null(state$fit_model)) span(class = "badge bg-primary", state$fit_model) else span(class = "badge bg-light text-muted border", "None")
        )
      )
    })

    # Data Quality & Anomaly Screening Telemetry
    output$quality_screening_info <- renderUI({
      if (is.null(state$data)) {
        return(p(class = "text-muted small", "Load a dataset in Data Management to view data screening metrics."))
      }
      N <- nrow(state$data)
      J <- ncol(state$data)
      n_na <- sum(is.na(state$data))
      pct_na <- round((n_na / (N * J)) * 100, 2)
      complete_n <- sum(complete.cases(state$data))

      pats <- apply(state$data, 1, paste, collapse = "")
      dup_n <- sum(duplicated(pats) | duplicated(pats, fromLast = TRUE))

      p_vals <- colMeans(state$data, na.rm = TRUE)
      zero_var <- sum(p_vals == 0 | p_vals == 1)

      tagList(
        div(class = "info-row", span("Complete Cases", class = "info-label"), strong(sprintf("%d / %d examinees (%d%%)", complete_n, N, round(complete_n/N*100)))),
        div(class = "info-row", span("Missing Cells", class = "info-label"),
          if (n_na == 0) span(class = "badge bg-success-subtle text-success border border-success-subtle", "0 missing (0.0%)")
          else span(class = "badge bg-warning-subtle text-warning border border-warning-subtle", sprintf("%d cells (%s%%)", n_na, pct_na))
        ),
        div(class = "info-row", span("Identical Response Vectors", class = "info-label"),
          if (dup_n == 0) span(class = "badge bg-success-subtle text-success border border-success-subtle", "None")
          else span(class = "badge bg-light text-secondary border", sprintf("%d examinees (%d%%)", dup_n, round(dup_n/N*100)))
        ),
        div(class = "info-row", span("Degenerate Items (p=0 / p=1)", class = "info-label"),
          if (zero_var == 0) span(class = "badge bg-success-subtle text-success border border-success-subtle", "None (All items vary)")
          else span(class = "badge bg-danger-subtle text-danger border border-danger-subtle", sprintf("%d items zero-variance", zero_var))
        )
      )
    })

    # Visualizations
    output$attribute_saturation_viz <- renderUI({
      if (is.null(state$Q)) {
        return(div(class = "text-muted p-4 text-center border rounded bg-light", "Initialize Q-matrix to display attribute saturation."))
      }
      svg_code <- pcds_render_attribute_coverage_svg(state$Q, state$attributes$code)
      HTML(svg_code)
    })

    output$difficulty_spectrum_viz <- renderUI({
      if (is.null(state$data)) {
        return(div(class = "text-muted p-4 text-center border rounded bg-light", "Load response data to display item difficulty spectrum."))
      }
      item_stats <- pcds_item_descriptives(state$data)
      svg_code <- pcds_render_difficulty_spectrum_svg(item_stats)
      HTML(svg_code)
    })

    output$model_comparison_viz <- renderUI({
      if (length(state$models) == 0 && is.null(state$fit)) {
        return(div(class = "text-muted p-4 text-center border rounded bg-light", "Calibrate one or more CDMs to display relative fit comparison."))
      }
      models_to_plot <- if (length(state$models) > 0) state$models else setNames(list(state$fit), state$fit_model)
      svg_code <- pcds_render_model_comparison_svg(models_to_plot)
      HTML(svg_code)
    })
  })
}
