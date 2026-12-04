# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Comparative Study & Longitudinal Cohort Analysis Module -- Research Edition v2.0.0
# Module: R/mod_comparative.R
# ==============================================================================

comparative_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "page-intro",
      div(class = "eyebrow", "COMPARATIVE PSYCHOMETRIC RESEARCH WORKSPACE"),
      h2("Comparative Study & Longitudinal Cohort Analysis"),
      p("Analyze diagnostic mastery shifts between assessment occasions (Pre-Test vs Post-Test), compare cohort performance, and track individual growth trajectories under measurement invariance principles.")
    ),
    pcds_notice("warning", "Measurement Invariance Requirement",
      "Direct numerical comparison between assessment occasions assumes invariant Q-matrix specifications and comparable item parameters. Descriptive prevalence shifts (Cohen's h) must not be interpreted as causal intervention effects without verified anchor item calibration."),

    fluidRow(
      column(4,
        pcds_card("Comparative Setup & Occasion Selection", subtitle = "Define baseline and comparison occasions", icon_name = "code-compare",
          div(class = "mb-3",
            strong("Occasion 1 (Baseline / Pre-Test):"),
            uiOutput(ns("occasion1_status_ui"))
          ),
          hr(),
          div(class = "mb-3",
            strong("Occasion 2 (Intervention / Post-Test):"),
            p(class = "text-muted small", "Upload a calibrated .pcds project archive for the second occasion/cohort:"),
            fileInput(ns("upload_post_pcds"), "Choose Comparison .pcds Archive", accept = c(".pcds", ".rds")),
            uiOutput(ns("occasion2_status_ui"))
          ),
          div(class = "mt-3 pt-2 border-top",
            actionButton(ns("run_comparative_btn"), tagList(icon("calculator"), "Compute Comparative Diagnostics"), class = "btn btn-primary w-100", disabled = TRUE)
          )
        ),
        pcds_card("Longitudinal Examinee Matching", subtitle = "Optionally match individual student IDs", icon_name = "id-card",
          checkboxInput(ns("enable_id_matching"), "Enable Matched Examinee Longitudinal Tracking", value = TRUE),
          textInput(ns("id_col_name"), "Student ID Column Name (if present in data)", value = "StudentID"),
          p(class = "text-muted small", "When student IDs match between occasions, PCDS tracks individual mastery transitions (Gained, Maintained, Regressed).")
        )
      ),
      column(8,
        navset_card_tab(
          id = ns("comp_tabs"),
          nav_panel(
            title = tagList(icon("chart-column"), "Attribute Mastery Shifts & Effect Sizes"),
            pcds_card("Cohort Mastery Gain & Cohen's h Telemetry", subtitle = "Proportion shifts across measured cognitive attributes", icon_name = "chart-simple",
              uiOutput(ns("comp_kpi_summary_ui")),
              hr(),
              DTOutput(ns("group_comparison_table")),
              div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_comparative_csv"), tagList(icon("file-arrow-down"), "Export Comparative Summary (CSV)"), class = "btn btn-outline-primary btn-sm")
              )
            )
          ),
          nav_panel(
            title = tagList(icon("arrows-spin"), "Individual Mastery Transitions"),
            pcds_card("Longitudinal Transition Diagnostics", subtitle = "Student trajectories across latent competency states", icon_name = "user-gear",
              uiOutput(ns("longitudinal_advisory_ui")),
              h6(class = "fw-bold text-navy mb-2", "Attribute Transition Breakdown (Counts):"),
              DTOutput(ns("transition_counts_table")),
              hr(),
              h6(class = "fw-bold text-navy mb-2", "Matched Student Growth Telemetry:"),
              DTOutput(ns("matched_growth_table"))
            )
          ),
          nav_panel(
            title = tagList(icon("cubes-stacked"), "Latent Profile Migration"),
            pcds_card("Cohort Multi-Attribute Profile Distribution Shift", subtitle = "Class frequency transitions between occasions", icon_name = "diagram-successor",
              DTOutput(ns("profile_shift_table"))
            )
          ),
          nav_panel(
            title = tagList(icon("shield-check"), "Measurement Invariance Checklist"),
            pcds_card("Psychometric Comparability Checklist", subtitle = "Guidelines for defensible longitudinal CDM inference", icon_name = "clipboard-check",
              div(class = "p-3 rounded bg-light border",
                strong("Standard Requirements for Longitudinal Cognitive Diagnostic Modeling:"),
                tags$ul(class = "mt-2 small text-muted",
                  tags$li(strong("Q-Matrix Invariance: "), "Both assessment forms must measure identical cognitive attributes with concordant specification."),
                  tags$li(strong("Common Item Anchoring: "), "If different test forms were administered, common anchor items are required to place estimates onto a shared metric."),
                  tags$li(strong("Scale Invariance: "), "Model parameters (guessing, slipping, structural deltas) must be calibrated either concurrently or linked via robust scaling methods."),
                  tags$li(strong("Attrition Bias: "), "Verify that attrition between occasions is missing completely at random (MCAR) or missing at random (MAR).")
                )
              ),
              div(class = "alert alert-info py-2 px-3 small mt-3",
                icon("circle-info"),
                strong(" Reference: "),
                "von Davier, M., & Lee, Y. W. (2019). Comparing cognitive diagnostic models over time: Measurement invariance in diagnostic assessment."
              )
            )
          )
        )
      )
    )
  )
}

comparative_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {

    # Occasion 1: Active model in session
    output$occasion1_status_ui <- renderUI({
      if (is.null(state$fit)) {
        div(class = "alert alert-warning py-1 px-2 small mt-1",
          icon("triangle-exclamation"), " No active model calibrated in current session."
        )
      } else {
        div(class = "alert alert-success py-1 px-2 small mt-1",
          icon("circle-check"),
          sprintf(" %s (N=%d, K=%d)", state$fit_model, nrow(state$fit$map), ncol(state$fit$map))
        )
      }
    })

    # Occasion 2: Uploaded comparison .pcds project
    post_project_payload <- reactiveVal(NULL)

    observeEvent(input$upload_post_pcds, {
      req(input$upload_post_pcds)
      res <- pcds_load_project(input$upload_post_pcds$datapath)
      if (isTRUE(res$valid)) {
        post_project_payload(res$project)
        if (!is.null(state$fit)) {
          updateActionButton(session, "run_comparative_btn", disabled = FALSE)
        }
      } else {
        post_project_payload(NULL)
        updateActionButton(session, "run_comparative_btn", disabled = TRUE)
        showNotification(paste("Failed to load comparison archive:", res$message), type = "error")
      }
    })

    output$occasion2_status_ui <- renderUI({
      p_obj <- post_project_payload()
      if (is.null(p_obj)) {
        div(class = "alert alert-secondary py-1 px-2 small mt-1", "Awaiting comparison archive.")
      } else {
        fit_post <- p_obj$estimation_state$fit
        if (is.null(fit_post)) {
          div(class = "alert alert-danger py-1 px-2 small mt-1", "Archive contains no calibrated model.")
        } else {
          div(class = "alert alert-success py-1 px-2 small mt-1",
            icon("circle-check"),
            sprintf(" %s: %s (N=%d, K=%d)",
                    p_obj$metadata$project_title %||% "Post-Test",
                    p_obj$estimation_state$fit_model %||% "CDM",
                    nrow(fit_post$map), ncol(fit_post$map))
          )
        }
      }
    })

    # Comparative Results Reactive
    comparative_results <- reactiveVal(NULL)

    observeEvent(input$run_comparative_btn, {
      req(state$fit)
      p_obj <- post_project_payload()
      req(p_obj, p_obj$estimation_state$fit)

      fit_pre <- state$fit
      fit_post <- p_obj$estimation_state$fit

      # Extract student IDs if matching is enabled
      id_pre <- NULL
      id_post <- NULL
      if (isTRUE(input$enable_id_matching)) {
        col_nm <- input$id_col_name %||% "StudentID"
        if (!is.null(state$data) && col_nm %in% names(state$data)) {
          id_pre <- as.character(state$data[[col_nm]])
        } else if (!is.null(rownames(state$data))) {
          id_pre <- rownames(state$data)
        } else {
          id_pre <- paste0("ID_", seq_len(nrow(state$fit$map)))
        }

        post_data <- p_obj$data_state$data
        if (!is.null(post_data) && col_nm %in% names(post_data)) {
          id_post <- as.character(post_data[[col_nm]])
        } else if (!is.null(rownames(post_data))) {
          id_post <- rownames(post_data)
        } else {
          id_post <- paste0("ID_", seq_len(nrow(fit_post$map)))
        }
      }

      attr_names <- if (!is.null(state$attributes) && nrow(state$attributes) == ncol(state$fit$map)) {
        state$attributes$code
      } else {
        colnames(state$fit$map) %||% paste0("A", seq_len(ncol(state$fit$map)))
      }

      res <- tryCatch({
        pcds_comparative_study_analysis(
          fit_pre = fit_pre,
          fit_post = fit_post,
          id_pre = id_pre,
          id_post = id_post,
          attr_names = attr_names
        )
      }, error = function(e) {
        showNotification(paste("Comparative analysis error:", e$message), type = "error")
        NULL
      })

      if (!is.null(res)) {
        comparative_results(res)
        # Cache in state
        if (is.null(state$comparative_studies)) state$comparative_studies <- list()
        state$comparative_studies[[length(state$comparative_studies) + 1]] <- list(
          timestamp = Sys.time(),
          occasion1 = state$fit_model,
          occasion2 = p_obj$estimation_state$fit_model,
          results = res
        )
        showNotification("Comparative diagnostics evaluated successfully!", type = "message")
      }
    })

    # KPI Summary Header
    output$comp_kpi_summary_ui <- renderUI({
      res <- comparative_results()
      if (is.null(res)) return(pcds_notice("info", "No Comparative Run", "Click 'Compute Comparative Diagnostics' to evaluate shifts."))

      mean_gain <- mean(res$group_comparison$Prevalence_Gain)
      mean_h <- mean(res$group_comparison$Cohen_h)
      max_gain_attr <- res$group_comparison$Attribute[which.max(res$group_comparison$Prevalence_Gain)]

      tagList(
        fluidRow(
          column(4, div(class = "metric-card", div(class = "metric-label", "Mean Mastery Gain"), div(class = "metric-value", sprintf("%+.1f%%", mean_gain * 100)))),
          column(4, div(class = "metric-card", div(class = "metric-label", "Mean Cohen's h"), div(class = "metric-value", sprintf("%+.3f", mean_h)))),
          column(4, div(class = "metric-card", div(class = "metric-label", "Top Growth Attribute"), div(class = "metric-value metric-text", max_gain_attr)))
        )
      )
    })

    # Group Comparison Table
    output$group_comparison_table <- renderDT({
      res <- comparative_results()
      if (is.null(res)) return(datatable(data.frame(Message = "Awaiting comparative calculation."), options = list(dom = "t")))
      df <- res$group_comparison
      names(df) <- c("Attribute", "Pre-Test Prev", "Post-Test Prev", "Prevalence Gain", "Pre Mean MP", "Post Mean MP", "MP Gain", "Cohen's h", "Effect Size")
      datatable(df, rownames = FALSE, options = list(dom = "t")) |>
        formatPercentage(c("Pre-Test Prev", "Post-Test Prev", "Prevalence Gain", "Pre Mean MP", "Post Mean MP", "MP Gain"), 1)
    })

    # Longitudinal Advisory
    output$longitudinal_advisory_ui <- renderUI({
      res <- comparative_results()
      if (is.null(res)) return(NULL)
      if (isTRUE(res$individual_matched)) {
        div(class = "alert alert-success py-2 px-3 small mb-2",
          icon("user-check"),
          sprintf(" Successfully linked %d examinees across Occasion 1 and Occasion 2.", nrow(res$matched_examinees))
        )
      } else {
        div(class = "alert alert-warning py-2 px-3 small mb-2",
          icon("triangle-exclamation"),
          " No common examinee identifiers found between occasions. Reporting group-level aggregations only."
        )
      }
    })

    # Transition Counts Table
    output$transition_counts_table <- renderDT({
      res <- comparative_results()
      if (is.null(res) || is.null(res$transition_summary)) {
        return(datatable(data.frame(Message = "Individual transitions require matched student identifiers."), options = list(dom = "t")))
      }
      df <- res$transition_summary
      names(df) <- c("Attribute", "Gained (0\u21921)", "Maintained Master (1\u21921)", "Maintained Non-Master (0\u21920)", "Regressed (1\u21920)", "Net Gain")
      datatable(df, rownames = FALSE, options = list(dom = "t"))
    })

    # Matched Growth Table
    output$matched_growth_table <- renderDT({
      res <- comparative_results()
      if (is.null(res) || !isTRUE(res$individual_matched)) {
        return(datatable(data.frame(Message = "Matched student telemetry unavailable."), options = list(dom = "t")))
      }
      df <- res$matched_examinees
      names(df) <- c("Student Identifier", "Pre-Test Mastered", "Post-Test Mastered", "Net Mastery Growth")
      datatable(df, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE))
    })

    # Profile Shifts Table
    output$profile_shift_table <- renderDT({
      res <- comparative_results()
      if (is.null(res)) return(datatable(data.frame(Message = "Awaiting comparative calculation."), options = list(dom = "t")))
      df <- res$profile_shifts
      names(df) <- c("Pattern Code", "Pre-Test N", "Pre Proportion", "Post-Test N", "Post Proportion", "Net Prop Shift")
      datatable(df, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE)) |>
        formatPercentage(c("Pre Proportion", "Post Proportion", "Net Prop Shift"), 1)
    })

    # Export Handler
    output$download_comparative_csv <- downloadHandler(
      filename = function() paste0("pcds_comparative_study_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        res <- comparative_results()
        if (!is.null(res)) {
          write.csv(res$group_comparison, file, row.names = FALSE)
        } else {
          write.csv(data.frame(Message = "No comparative results available."), file, row.names = FALSE)
        }
      }
    )
  })
}
