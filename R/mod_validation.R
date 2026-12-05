# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Advanced Q-Matrix Laboratory & Empirical Validation Module -- Research Edition v2.0.0
# ==========================================================================

validation_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "page-intro",
      div(class = "eyebrow", "WORKFLOW 04"),
      h2("Advanced Q-Matrix Laboratory & Empirical Validation"),
      p("Verify structural completeness, evaluate attribute identifiability (I_K submatrix), compute empirical Proportion of Variance Accounted For (PVAF), and compare alternative specifications.")
    ),
    navset_card_tab(
      id = ns("val_tabs"),
      # TAB 1: Structural Completeness & Identifiability
      nav_panel(
        title = tagList(icon("shield-halved"), "Structural Validation & Identifiability"),
        fluidRow(
          column(4,
            pcds_card("Structural Validation Gate", subtitle = "Execute mathematical completeness checks", icon_name = "sliders",
              p(class = "text-muted small", "Evaluates row non-degeneracy (items without attributes), column coverage (unmeasured attributes), and presence of single-attribute anchor items (I_K submatrix)."),
              actionButton(ns("run_validation"), tagList(icon("play"), "Run Structural Validation"), class = "btn btn-primary w-100 mb-3"),
              uiOutput(ns("validation_status"))
            ),
            pcds_notice("warning", "Mathematical Identifiability Condition",
              "Attribute identifiability requires that every cognitive attribute is measured in isolation by at least one single-attribute item (I_K identity submatrix; Chiu, Douglas, & Li, 2009). Without isolated anchor items, attribute mastery estimates may be mathematically confounded.")
          ),
          column(8,
            pcds_card("Structural Validation Telemetry", subtitle = "Incidence density, item complexity, and identifiability metrics", icon_name = "chart-pie",
              uiOutput(ns("summary"))
            ),
            pcds_card("Attribute Identifiability Diagnostics (I_K Criterion)", subtitle = "Verification of single-attribute anchor items per latent dimension", icon_name = "key",
              p(class = "text-muted small", "Identifies which attributes have isolated single-attribute items and flags under-identified dimensions that risk latent confounding."),
              DTOutput(ns("identifiability_table"))
            ),
            pcds_card("Item Complexity Distribution", subtitle = "Proportion of items measuring 1, 2, or multiple attributes", icon_name = "cubes",
              DTOutput(ns("complexity_table"))
            ),
            pcds_card("Incidence Density Heatmap", subtitle = "Visual verification of item-attribute associations", icon_name = "braille",
              uiOutput(ns("structural_heatmap_ui"))
            ),
            fluidRow(
              column(6,
                pcds_card("Item Demand (Row Sums)", subtitle = "Number of attributes required per item", icon_name = "list-check",
                  DTOutput(ns("item_coverage"))
                )
              ),
              column(6,
                pcds_card("Attribute Saturation (Col Sums)", subtitle = "Number of items measuring each attribute", icon_name = "network-wired",
                  DTOutput(ns("attribute_coverage"))
                )
              )
            ),
            pcds_card("Duplicate Q-Vector Patterns", subtitle = "Repeated attribute combinations flagged for substantive review", icon_name = "copy",
              p(class = "text-muted small", "Items measuring identical attribute sets are mathematically legitimate (and provide parallel replication) but should be evaluated for potential redundancy."),
              DTOutput(ns("duplicates"))
            )
          )
        )
      ),
      # TAB 2: Empirical PVAF Validation
      nav_panel(
        title = tagList(icon("magnifying-glass-chart"), "Empirical PVAF Validation"),
        fluidRow(
          column(4,
            pcds_card("Empirical Validation Controls", subtitle = "PVAF Method (de la Torre & Chiu, 2016)", icon_name = "sliders",
              p(class = "text-muted small", "Evaluates empirical support for each item's attribute vector by calculating the Proportion of Variance Accounted For in item success probabilities across latent attribute classes."),
              selectInput(ns("pvaf_eps"), "PVAF Cutoff Threshold (eps)",
                choices = c("0.95 (Standard Psychometric Criterion)" = "0.95",
                            "0.90 (Exploratory / Lenient Specification)" = "0.90",
                            "0.98 (Strict Parsimony Specification)" = "0.98"),
                selected = "0.95"),
              actionButton(ns("run_pvaf"), tagList(icon("wand-magic-sparkles"), "Execute Empirical Validation"), class = "btn btn-primary w-100 mb-3"),
              uiOutput(ns("pvaf_status"))
            ),
            pcds_notice("info", "Methodological Rationale (de la Torre & Chiu, 2016)",
              "The PVAF method identifies the simplest q-vector that accounts for at least eps (default 95%) of the maximum variance in item response probabilities. If the current vector falls short, an alternative vector is suggested.")
          ),
          column(8,
            pcds_card("Empirical PVAF Telemetry & Item Evaluation", subtitle = "Evaluation of current vs. suggested q-vectors", icon_name = "table-cells",
              uiOutput(ns("pvaf_summary")),
              DTOutput(ns("pvaf_table")),
              div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_pvaf"), tagList(icon("file-arrow-down"), "Export PVAF Diagnostics (CSV)"), class = "btn btn-outline-primary btn-sm")
              )
            )
          )
        )
      ),
      # TAB 3: Q-Matrix Comparison & Suggested Modification Studio
      nav_panel(
        title = tagList(icon("code-compare"), "Q-Matrix Comparison & Revision Studio"),
        fluidRow(
          column(5,
            pcds_card("Empirical Revision Decision", subtitle = "Adopt or refine suggested Q-matrix modifications", icon_name = "code-pull-request",
              p(class = "text-muted small", "Review the empirical modifications recommended by PVAF analysis. You can adopt the suggested Q-matrix into your active research workspace with one click, which automatically documents a version snapshot in the audit log."),
              uiOutput(ns("revision_action_ui")),
              hr(class = "my-3"),
              pcds_notice("warning", "Substantive Verification Protocol",
                "Empirically suggested Q-matrices must always be reviewed by subject matter experts. Statistical anomalies in item functioning should not automatically override validated cognitive domain theories.")
            )
          ),
          column(7,
            pcds_card("Specification Comparison Matrix (Diff View)", subtitle = "Side-by-side diff highlighting additions (+1 in green) and removals (-1 in red)", icon_name = "braille",
              uiOutput(ns("diff_metrics_ui")),
              uiOutput(ns("diff_heatmap_ui")),
              DTOutput(ns("diff_discrepancy_table"))
            )
          )
        )
      )
    )
  )
}

validation_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {
    result_rv <- reactiveVal(NULL)
    adv_diag_rv <- reactiveVal(NULL)
    pvaf_rv <- reactiveVal(NULL)

    # 1. Structural Validation
    observeEvent(input$run_validation, {
      req(state$data, state$Q)
      res <- qmatrix_diagnostics(
        state$Q,
        item_names = names(state$data),
        attribute_names = state$attributes$code
      )
      adv <- pcds_qmatrix_advanced_diagnostics(
        state$Q,
        item_names = names(state$data),
        attr_names = state$attributes$code
      )
      result_rv(res)
      adv_diag_rv(adv)
      state$q_valid <- isTRUE(res$ok)
      state$q_validated <- isTRUE(res$ok)

      if (isTRUE(res$ok)) {
        msg <- if (isTRUE(adv$is_identifiable)) {
          "Structural Q-matrix validation passed. All attributes are identifiable (I_K present)."
        } else {
          "Structural checks passed, but warning: some attributes lack single-attribute anchor items."
        }
        showNotification(msg, type = if (isTRUE(adv$is_identifiable)) "message" else "warning", duration = 8)
      } else {
        showNotification(res$message, type = "error", duration = 10)
      }
    })

    output$validation_status <- renderUI({
      if (is.null(state$Q)) {
        return(pcds_notice("info", "Q-Matrix Unavailable", "Create or import a Q-matrix in Q-Matrix Development before validating."))
      }
      if (is.null(result_rv())) {
        return(pcds_notice("warning", "Validation Pending", "Click 'Run Structural Validation' to inspect mathematical completeness."))
      }
      res <- result_rv()
      adv <- adv_diag_rv()
      if (isTRUE(res$ok)) {
        ident_text <- if (isTRUE(adv$is_identifiable)) "Complete attribute identifiability confirmed (I_K present)."
                      else "Warning: Some attributes lack single-attribute anchor items (risk of latent confounding)."
        pcds_notice("success", "Structural Checks Passed", paste(res$message, ident_text))
      } else {
        pcds_notice("danger", "Structural Checks Failed", res$message)
      }
    })

    output$summary <- renderUI({
      res <- result_rv()
      adv <- adv_diag_rv()
      if (is.null(res)) return(p(class = "text-muted", "No validation results available yet. Run structural validation."))
      if (!isTRUE(res$ok)) return(pcds_notice("danger", "Validation Failed", res$message))

      ident_badge_cls <- if (isTRUE(adv$is_identifiable)) "metric-value text-success" else "metric-value text-warning"
      ident_text <- if (isTRUE(adv$is_identifiable)) "Complete (I_K)" else "Partial (Confounded)"

      tagList(
        fluidRow(
          column(3, div(class = "metric-card", div(class = "metric-label", "Items (J)"), div(class = "metric-value", res$n_items))),
          column(3, div(class = "metric-card", div(class = "metric-label", "Attributes (K)"), div(class = "metric-value", res$n_attributes))),
          column(3, div(class = "metric-card", div(class = "metric-label", "Matrix Density"), div(class = "metric-value", sprintf("%.1f%%", adv$density * 100)))),
          column(3, div(class = "metric-card", div(class = "metric-label", "Identifiability"), div(class = ident_badge_cls, ident_text)))
        ),
        if (nrow(res$duplicate_patterns) > 0) {
          pcds_notice("warning", "Repeated Q-Vectors Detected",
            paste(nrow(res$duplicate_patterns), "distinct Q-vector pattern(s) are assigned to multiple items. See duplicate table below."))
        } else {
          pcds_notice("info", "No Repeated Q-Vectors", "Each assessment item specifies a unique attribute incidence combination.")
        }
      )
    })

    output$identifiability_table <- renderDT({
      adv <- adv_diag_rv()
      if (is.null(adv)) return(datatable(data.frame(Message = "Run structural validation to view identifiability results."), options = list(dom = "t")))
      datatable(adv$identifiability_table, rownames = FALSE, options = list(dom = "t", pageLength = 10))
    })

    output$complexity_table <- renderDT({
      adv <- adv_diag_rv()
      if (is.null(adv)) return(datatable(data.frame(Message = "Run structural validation to view complexity results."), options = list(dom = "t")))
      datatable(adv$complexity_table, rownames = FALSE, options = list(dom = "t")) |>
        formatPercentage("Proportion", 1)
    })

    output$structural_heatmap_ui <- renderUI({
      Q <- state$Q
      if (is.null(Q)) return(NULL)
      div(class = "overflow-auto border rounded p-2 bg-white text-center",
        HTML(pcds_render_qmatrix_heatmap_svg(Q, rownames(Q), colnames(Q)))
      )
    })

    output$item_coverage <- renderDT({
      res <- result_rv()
      if (is.null(res) || !isTRUE(res$ok)) return(datatable(data.frame(Message = "Run validation to view results."), options = list(dom = "t")))
      datatable(res$item_coverage, rownames = FALSE, options = list(dom = "tip", pageLength = 8, scrollX = TRUE))
    })

    output$attribute_coverage <- renderDT({
      res <- result_rv()
      if (is.null(res) || !isTRUE(res$ok)) return(datatable(data.frame(Message = "Run validation to view results."), options = list(dom = "t")))
      datatable(res$attribute_coverage, rownames = FALSE, options = list(dom = "tip", pageLength = 8))
    })

    output$duplicates <- renderDT({
      res <- result_rv()
      if (is.null(res) || !isTRUE(res$ok)) return(datatable(data.frame(Message = "Run validation to view results."), options = list(dom = "t")))
      datatable(res$duplicate_patterns, rownames = FALSE, options = list(dom = "tip", pageLength = 5))
    })

    # 2. Empirical PVAF Validation
    observeEvent(input$run_pvaf, {
      if (is.null(state$fit)) {
        showNotification("Empirical PVAF validation requires a calibrated model. Estimate a CDM first in Workflow 05.", type = "error")
        return()
      }
      eps_val <- as.numeric(input$pvaf_eps %||% 0.95)
      withProgress(message = "Computing Empirical Q-Matrix Validation (PVAF)", value = 0, {
        incProgress(0.3, detail = "Evaluating candidate attribute combinations")
        pvaf_res <- pcds_empirical_qval(state$fit, eps = eps_val, Q = state$Q, X = state$data)
        incProgress(0.9, detail = "Structuring modification suggestions")
        pvaf_rv(pvaf_res)
      })
      if (!is.null(pvaf_rv())) {
        n_flag <- pvaf_rv()$n_flagged
        if (n_flag > 0) {
          showNotification(paste("PVAF validation completed.", n_flag, "item(s) flagged for potential revision."), type = "warning", duration = 8)
        } else {
          showNotification("PVAF validation completed. All item specifications achieve empirical support.", type = "message")
        }
      }
    })

    output$pvaf_status <- renderUI({
      if (is.null(state$fit)) {
        return(pcds_notice("warning", "Model Not Estimated", "Empirical validation requires posterior distributions and item parameters from a calibrated CDM."))
      }
      p <- pvaf_rv()
      if (is.null(p)) {
        return(pcds_notice("info", "Awaiting Empirical Run", "Click 'Execute Empirical Validation' to compute PVAF statistics."))
      }
      if (p$n_flagged > 0) {
        pcds_notice("warning", "Empirical Discrepancies Flagged",
          paste(p$n_flagged, "item(s) fall below the PVAF cutoff", p$eps, "under the current specification. Inspect suggested vectors in Tab 3."))
      } else {
        pcds_notice("success", "Full Empirical Support Confirmed",
          paste("All items account for at least", p$eps * 100, "% of maximum variance under current specifications."))
      }
    })

    output$pvaf_summary <- renderUI({
      p <- pvaf_rv()
      if (is.null(p)) return(NULL)
      div(class = "row mb-3",
        column(4, div(class = "metric-card", div(class = "metric-label", "Cutoff (eps)"), div(class = "metric-value", p$eps))),
        column(4, div(class = "metric-card", div(class = "metric-label", "Flagged Items"), div(class = "metric-value", p$n_flagged))),
        column(4, div(class = "metric-card", div(class = "metric-label", "Engine Used"), div(class = "metric-value metric-text", p$engine)))
      )
    })

    output$pvaf_table <- renderDT({
      p <- pvaf_rv()
      if (is.null(p)) return(datatable(data.frame(Message = "Run empirical validation to display PVAF diagnostics."), options = list(dom = "t")))
      if (!is.null(p$evaluation_table)) {
        datatable(p$evaluation_table, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
      } else if (!is.null(p$pvaf_table)) {
        datatable(as.data.frame(p$pvaf_table), rownames = TRUE, options = list(pageLength = 10, scrollX = TRUE))
      } else {
        datatable(data.frame(Message = "No PVAF diagnostics returned."), options = list(dom = "t"))
      }
    })

    # 3. Q-Matrix Comparison & Suggested Modification Studio
    output$revision_action_ui <- renderUI({
      p <- pvaf_rv()
      if (is.null(p) || is.null(p$suggested_Q)) {
        return(p(class = "text-muted small", "Run Empirical PVAF Validation in Tab 2 to generate suggested Q-matrix modifications."))
      }
      if (p$n_flagged == 0) {
        return(div(class = "p-3 rounded bg-success-subtle text-success border border-success-subtle",
                   icon("circle-check"), " The current specified Q-matrix is 100% concordant with empirical PVAF findings. No revisions required."))
      }
      tagList(
        p(class = "small fw-bold", sprintf("PVAF analysis suggests revisions for %d item(s).", p$n_flagged)),
        actionButton(session$ns("adopt_suggested_q"), tagList(icon("check-double"), "Adopt Suggested Q-Matrix & Log Version"), class = "btn btn-success w-100 mb-2")
      )
    })

    observeEvent(input$adopt_suggested_q, {
      p <- pvaf_rv()
      req(p, p$suggested_Q)
      sug_Q <- p$suggested_Q

      # Document version snapshot in audit trail
      vers <- state$q_versions %||% list()
      ver_name <- paste0("v_pvaf_revised_", format(Sys.time(), "%Y%m%d_%H%M%S"))
      vers[[ver_name]] <- list(
        label = ver_name,
        timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        agreement = "Empirical PVAF (eps = 0.95)",
        notes = paste("Empirically revised Q-matrix adopted from PVAF analysis. Modified", p$n_flagged, "items."),
        Q = sug_Q
      )
      state$q_versions <- vers

      # Update active Q
      state$Q <- sug_Q
      state$q_valid <- FALSE
      state$q_validated <- FALSE
      state$fit <- NULL # Reset model fit to force re-calibration with new Q
      state$models <- list() # Clear multi-model store to preserve Burnham & Anderson (2002) comparability
      showNotification(paste("Adopted empirically revised Q-matrix. Version snapshot '", ver_name, "' logged. Re-run calibration."), type = "message", duration = 8)
    })

    diff_pvaf_data <- reactive({
      p <- pvaf_rv()
      if (is.null(p) || is.null(p$suggested_Q) || is.null(state$Q)) return(NULL)
      pcds_qmatrix_diff(state$Q, p$suggested_Q)
    })

    output$diff_metrics_ui <- renderUI({
      d <- diff_pvaf_data()
      if (is.null(d)) return(NULL)
      div(class = "row my-2",
        column(4, div(class = "metric-card", div(class = "metric-label", "Concordance Rate"), div(class = "metric-value", d$concordance_pct))),
        column(4, div(class = "metric-card", div(class = "metric-label", "Modified Items"), div(class = "metric-value", d$n_discrepancies))),
        column(4, div(class = "metric-card", div(class = "metric-label", "Additions / Removals"), div(class = "metric-value metric-text", sprintf("+%d / -%d", d$n_added, d$n_removed))))
      )
    })

    output$diff_heatmap_ui <- renderUI({
      d <- diff_pvaf_data()
      p <- pvaf_rv()
      if (is.null(d) || is.null(p$suggested_Q)) {
        return(div(class = "text-muted p-4 text-center border rounded bg-light", "Execute PVAF validation in Tab 2 to view the modification diff heatmap."))
      }
      div(class = "overflow-auto border rounded p-2 bg-white my-2 text-center",
        HTML(pcds_render_qmatrix_heatmap_svg(p$suggested_Q, rownames(p$suggested_Q), colnames(p$suggested_Q), diff_matrix = d$diff_matrix))
      )
    })

    output$diff_discrepancy_table <- renderDT({
      d <- diff_pvaf_data()
      if (is.null(d)) return(datatable(data.frame(Message = "No modification diff available."), options = list(dom = "t")))
      datatable(d$discrepancy_table, rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
    })

    output$download_pvaf <- downloadHandler(
      filename = function() "pcds_pvaf_validation_report.csv",
      content = function(file) {
        p <- pvaf_rv()
        tab <- if (!is.null(p$evaluation_table)) p$evaluation_table else data.frame(Message = "No PVAF data available.")
        write.csv(tab, file, row.names = FALSE)
      }
    )

    observeEvent(state$Q, {
      if (!is.null(result_rv())) result_rv(NULL)
      if (!is.null(adv_diag_rv())) adv_diag_rv(NULL)
      if (!is.null(pvaf_rv())) pvaf_rv(NULL)
      state$q_validated <- FALSE
    }, ignoreNULL = FALSE)
  })
}
