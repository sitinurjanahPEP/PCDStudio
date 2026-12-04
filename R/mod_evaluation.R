# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Psychometric Model Evaluation Module -- Research Edition v2.0.0
# ==========================================================================

evaluation_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="page-intro",
      div(class="eyebrow","WORKFLOW 06"),
      h2("Psychometric model evaluation & comparison"),
      p("Examine global information criteria, parameter estimates, multi-model comparisons, nested LRT, global fit (SRMSR, M2*), and item-level fit diagnostics.")
    ),
    navset_card_tab(
      id = ns("eval_tabs"),
      nav_panel(
        title = tagList(icon("chart-line"), "Active Model Fit & Parameters"),
        fluidRow(
          column(4,
            pcds_card("Model telemetry & selection", subtitle="Select calibrated model to inspect", icon_name="sliders",
              uiOutput(ns("model_selector_ui")),
              uiOutput(ns("model_info"))
            ),
            pcds_notice("info","Information criteria interpretation",
              "AIC, BIC, CAIC, and SABIC penalize model complexity. Lower values indicate superior parsimony and data approximation.")
          ),
          column(8,
            pcds_card("Global information criteria & deviance", subtitle="Model-level fit statistics", icon_name="calculator",
              uiOutput(ns("metrics_note")),
              DTOutput(ns("metrics")),
              div(class="mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_metrics"), tagList(icon("file-arrow-down"), "Export fit statistics (CSV)"), class="btn btn-outline-primary btn-sm")
              )
            ),
            pcds_card("Item parameter diagnostics", subtitle="Estimated psychometric parameters for calibrated model", icon_name="table",
              uiOutput(ns("boundary_alert_ui")),
              DTOutput(ns("item_params_table")),
              div(class="mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_params"), tagList(icon("file-arrow-down"), "Export item parameters (CSV)"), class="btn btn-outline-primary btn-sm")
              )
            )
          )
        )
      ),
      nav_panel(
        title = tagList(icon("scale-balanced"), "Multi-Model Comparison & LRT"),
        pcds_card("Model fit comparison & selection", subtitle="Direct side-by-side comparison across all estimated models in active session", icon_name="chart-column",
          uiOutput(ns("comparison_summary")),
          DTOutput(ns("model_comparison")),
          div(class="mt-3 pt-2 border-top d-flex justify-content-between align-items-center",
            span(class="text-muted small", "Akaike weights (AIC_Weight) represent the relative conditional probability of each candidate model."),
            downloadButton(ns("download_comparison"), tagList(icon("file-arrow-down"), "Export model comparison (CSV)"), class="btn btn-outline-primary btn-sm")
          )
        ),
        pcds_card("Nested Model Likelihood Ratio Test (LRT)", subtitle="Formal statistical hypothesis testing between nested cognitive models (e.g. DINA vs G-DINA, A-CDM vs G-DINA, LLM vs LCDM)", icon_name="code-compare",
          fluidRow(
            column(4,
              selectInput(ns("lrt_reduced_model"), "Reduced Model (Parsimonious)", choices = NULL),
              selectInput(ns("lrt_full_model"), "Full Model (General)", choices = NULL),
              actionButton(ns("run_lrt"), tagList(icon("calculator"), "Run Likelihood Ratio Test"), class="btn btn-primary w-100 mt-2")
            ),
            column(8,
              uiOutput(ns("lrt_result_ui"))
            )
          )
        )
      ),
      nav_panel(
        title = tagList(icon("chart-pie"), "Global Fit & Bivariate Residuals"),
        fluidRow(
          column(4,
            pcds_card("Global Model Fit Telemetry", subtitle="Bivariate Pearson aggregate & SRMSR", icon_name="gauge-high",
              uiOutput(ns("global_fit_kpi")),
              pcds_notice("info", "Fit Benchmarks & Limitations",
                "SRMSR < 0.05 indicates close fit; < 0.08 acceptable fit (Maydeu-Olivares, 2014). Bivariate Pearson \u03C7\u00B2 is an unweighted diagonal residual sum (heuristic without full C2 matrix inversion).")
            )
          ),
          column(8,
            pcds_card("Global Fit Index Summary", subtitle="Comprehensive goodness-of-fit metrics", icon_name="table-list",
              DTOutput(ns("global_fit_summary_table")),
              div(class="mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_global_fit"), tagList(icon("file-arrow-down"), "Export global fit (CSV)"), class="btn btn-outline-primary btn-sm")
              )
            )
          )
        ),
        pcds_card("Bivariate Item Pair Residuals & Local Dependence (LD)", subtitle="Observed vs. model-implied correlations across all J*(J-1)/2 item pairs", icon_name="arrows-split-up-and-left",
          div(class="d-flex justify-content-between align-items-center mb-2",
            span(class="text-muted small", "Pairs with |r_obs - r_exp| > 0.10 are flagged for potential violation of local item independence."),
            downloadButton(ns("download_bivariate_residuals"), tagList(icon("file-arrow-down"), "Export bivariate residuals (CSV)"), class="btn btn-outline-primary btn-sm")
          ),
          DTOutput(ns("bivariate_residuals_table"))
        )
      ),
      nav_panel(
        title = tagList(icon("magnifying-glass-chart"), "Item-Level Fit Diagnostics"),
        pcds_card("Item fit testing & residual diagnostics", subtitle="Empirical vs. model-expected response proportions", icon_name="clipboard-check",
          div(class="row align-items-center mb-3",
            column(8,
              sliderInput(ns("resampling"), "Resampling iterations for empirical p-values (Holm-adjusted)",
                          min=1000, max=20000, value=5000, step=1000)
            ),
            column(4,
              div(class="d-flex align-items-end h-100 pb-3",
                actionButton(ns("run_itemfit"), tagList(icon("calculator"), "Calculate item fit"), class="btn btn-primary w-100")
              )
            )
          ),
          uiOutput(ns("itemfit_note")),
          DTOutput(ns("itemfit")),
          div(class="mt-3 pt-2 border-top d-flex justify-content-end",
            downloadButton(ns("download_itemfit"), tagList(icon("file-arrow-down"), "Export item fit statistics (CSV)"), class="btn btn-outline-primary btn-sm")
          )
        )
      )
    )
  )
}

evaluation_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {
    itemfit_rv <- reactiveVal(NULL)

    output$model_selector_ui <- renderUI({
      models_avail <- names(state$models)
      if (length(models_avail) == 0) {
        if (!is.null(state$fit)) models_avail <- state$fit_model %||% "Current Model"
        else return(p(class="text-muted small", "No models calibrated yet."))
      }
      selectInput(session$ns("active_model_select"), "Active Model for Inspection",
        choices = models_avail, selected = state$fit_model %||% models_avail[1])
    })

    observeEvent(input$active_model_select, {
      req(input$active_model_select)
      if (!is.null(state$models[[input$active_model_select]])) {
        state$fit <- state$models[[input$active_model_select]]
        state$fit_model <- input$active_model_select
        itemfit_rv(NULL) # Reset item fit cache for switched model
      }
    })

    metrics <- reactive({
      req(state$fit)
      pcds_model_metrics(state$fit)
    })

    output$model_info <- renderUI({
      if (is.null(state$fit)) return(pcds_notice("info","No fitted model","Run model estimation before evaluating model fit."))
      fit_obj <- state$fit
      tagList(
        div(class="info-row", span("Model Formulation", class="info-label"), strong(state$fit_model %||% fit_obj$model)),
        div(class="info-row", span("Estimation Engine", class="info-label"), strong(fit_obj$engine %||% "Not recorded")),
        div(class="info-row", span("Convergence", class="info-label"),
          if (isTRUE(fit_obj$converged)) span(class="badge bg-success-subtle text-success border border-success-subtle", "Converged")
          else span(class="badge bg-danger-subtle text-danger border border-danger-subtle", "Not Converged")),
        div(class="info-row", span("Iterations", class="info-label"), strong(fit_obj$n_iter %||% "N/A")),
        div(class="info-row", span("Sample Size (N)", class="info-label"), strong(nrow(state$data))),
        div(class="info-row", span("Items (J)", class="info-label"), strong(ncol(state$data))),
        div(class="info-row", span("Attributes (K)", class="info-label"), strong(ncol(state$Q)))
      )
    })

    output$metrics_note <- renderUI({
      if (is.null(state$fit)) return(NULL)
      p("Information criteria penalized for parameter dimensionality (npar). Lower values reflect superior parsimony.")
    })

    output$metrics <- renderDT({
      if (is.null(state$fit)) return(datatable(data.frame(Message="No fitted model."), options=list(dom="t")))
      m <- metrics()
      if (!nrow(m)) return(datatable(data.frame(Message="No compatible fit statistics were returned."), options=list(dom="t")))
      datatable(m, rownames=FALSE, options=list(dom="t")) |>
        formatRound("Value", 3)
    })

    output$boundary_alert_ui <- renderUI({
      if (is.null(state$fit) || is.null(state$fit$item_params)) return(NULL)
      p_tab <- state$fit$item_params
      if ("Boundary_Flag" %in% names(p_tab)) {
        flagged <- p_tab[p_tab$Boundary_Flag != "Normal", , drop = FALSE]
        if (nrow(flagged) > 0) {
          pcds_notice("warning", "Parameter Boundary Warning",
            paste(nrow(flagged), "item(s) have parameter estimates at or near numerical boundaries (e.g., g, s \u2264 0.015, \u2265 0.95, or monotonicity gap \u2264 0). Inspect the table below."))
        }
      }
    })

    output$item_params_table <- renderDT({
      if (is.null(state$fit)) return(datatable(data.frame(Message="No fitted model."), options=list(dom="t")))
      p_tab <- state$fit$item_params
      if (is.null(p_tab) || nrow(p_tab) == 0) return(datatable(data.frame(Message="Item parameters unavailable."), options=list(dom="t")))
      datatable(as.data.frame(p_tab), rownames=FALSE, options=list(dom="tip", pageLength=8, scrollX=TRUE))
    })

    # MULTI-MODEL COMPARISON
    comp_table <- reactive({
      req(length(state$models) > 0)
      pcds_model_comparison_table(state$models)
    })

    output$comparison_summary <- renderUI({
      if (length(state$models) == 0) {
        return(pcds_notice("info", "No comparative models estimated",
          "Estimate multiple models in the CDM Estimation workflow (e.g. DINA, DINO, G-DINA, LCDM) to unlock side-by-side fit comparison."))
      }
      ct <- comp_table()
      best_aic_mod <- ct$Model[which.min(ct$AIC)]
      best_bic_mod <- ct$Model[which.min(ct$BIC)]
      tagList(
        fluidRow(
          column(4, div(class="metric-card", div(class="metric-label","Calibrated Models"), div(class="metric-value", length(state$models)))),
          column(4, div(class="metric-card", div(class="metric-label","Best Model (AIC)"), div(class="metric-value metric-text", best_aic_mod))),
          column(4, div(class="metric-card", div(class="metric-label","Best Model (BIC)"), div(class="metric-value metric-text", best_bic_mod)))
        ),
        pcds_notice("success", "Model comparison computed",
          paste("Currently comparing", length(state$models), "calibrated cognitive diagnostic model(s). Inspect delta values and Akaike weights below."))
      )
    })

    output$model_comparison <- renderDT({
      if (length(state$models) == 0) {
        return(datatable(data.frame(Message="Estimate at least one model to display comparative fit."), options=list(dom="t")))
      }
      datatable(comp_table(), rownames=FALSE, options=list(dom="t", scrollX=TRUE))
    })

    # NESTED MODEL LIKELIHOOD RATIO TEST (LRT)
    observe({
      models_avail <- names(state$models)
      if (length(models_avail) >= 2) {
        updateSelectInput(session, "lrt_reduced_model", choices = models_avail, selected = models_avail[1])
        updateSelectInput(session, "lrt_full_model", choices = models_avail, selected = models_avail[2])
      } else if (length(models_avail) == 1) {
        updateSelectInput(session, "lrt_reduced_model", choices = models_avail, selected = models_avail[1])
        updateSelectInput(session, "lrt_full_model", choices = models_avail, selected = models_avail[1])
      }
    })

    lrt_res <- eventReactive(input$run_lrt, {
      req(input$lrt_reduced_model, input$lrt_full_model)
      if (input$lrt_reduced_model == input$lrt_full_model) {
        return(list(valid = FALSE, message = "Please select two distinct models to compare via Likelihood Ratio Test."))
      }
      fit_red <- state$models[[input$lrt_reduced_model]]
      fit_full <- state$models[[input$lrt_full_model]]
      pcds_nested_lrt(fit_red, fit_full)
    })

    output$lrt_result_ui <- renderUI({
      res <- lrt_res()
      if (is.null(res)) {
        return(pcds_notice("info", "Nested LRT Instructions", "Select a reduced (parsimonious) model and a full (more general) model, then click 'Run Likelihood Ratio Test'."))
      }
      if (!isTRUE(res$valid)) {
        return(pcds_notice("warning", "LRT Warning", res$message))
      }
      tagList(
        fluidRow(
          column(4, div(class="metric-card", div(class="metric-label", "\u0394 G\u00B2 (\u03C7\u00B2 Statistic)"), div(class="metric-value", sprintf("%.3f", res$delta_G2)))),
          column(4, div(class="metric-card", div(class="metric-label", "\u0394 df"), div(class="metric-value", res$delta_df))),
          column(4, div(class="metric-card", div(class="metric-label", "p-value"), div(class="metric-value", if (res$p_value < 0.001) "< .001" else sprintf("%.4f", res$p_value))))
        ),
        pcds_notice(
          if (res$p_value < 0.05) "primary" else "success",
          "Psychometric Decision",
          res$decision
        )
      )
    })

    # GLOBAL FIT & BIVARIATE RESIDUALS
    global_fit_res <- reactive({
      req(state$fit)
      pcds_global_fit(state$fit, state$data)
    })

    output$global_fit_kpi <- renderUI({
      gf <- global_fit_res()
      if (is.null(gf)) return(pcds_notice("info", "No Active Model", "Estimate a model to compute global fit diagnostics."))
      tagList(
        div(class="metric-card mb-2",
          div(class="metric-label", "SRMSR"),
          div(class="metric-value", sprintf("%.4f", gf$srmsr)),
          div(class="small text-muted", if (gf$srmsr < 0.05) "Close Fit (< 0.05)" else if (gf$srmsr < 0.08) "Acceptable (< 0.08)" else "Poor (>= 0.08)")
        ),
        div(class="metric-card mb-2",
          div(class="metric-label", "Bivariate Pearson \u03C7\u00B2 (Diag)"),
          div(class="metric-value", sprintf("%.2f (df = %d)", gf$bivariate_pearson_x2 %||% gf$m2, gf$df)),
          div(class="small text-muted", sprintf("p-value: %s", if (gf$p_value < 0.001) "< .001" else sprintf("%.4f", gf$p_value)))
        ),
        div(class="metric-card",
          div(class="metric-label", "RMSEA_biv"),
          div(class="metric-value", sprintf("%.4f", gf$rmsea_biv %||% gf$rmsea_2)),
          div(class="small text-muted", if ((gf$rmsea_biv %||% gf$rmsea_2) < 0.05) "Close Fit (< 0.05)" else if ((gf$rmsea_biv %||% gf$rmsea_2) < 0.08) "Acceptable (< 0.08)" else "Poor (>= 0.08)")
        )
      )
    })

    output$global_fit_summary_table <- renderDT({
      gf <- global_fit_res()
      if (is.null(gf)) return(datatable(data.frame(Message="No active model calibrated."), options=list(dom="t")))
      datatable(gf$summary, rownames=FALSE, options=list(dom="t"))
    })

    output$bivariate_residuals_table <- renderDT({
      gf <- global_fit_res()
      if (is.null(gf) || is.null(gf$bivariate_table)) {
        return(datatable(data.frame(Message="No bivariate residuals available."), options=list(dom="t")))
      }
      datatable(gf$bivariate_table, rownames=FALSE, options=list(pageLength=10, scrollX=TRUE))
    })

    # ITEM FIT DIAGNOSTICS
    observeEvent(input$run_itemfit, {
      req(state$fit)
      withProgress(message="Calculating item-fit statistics", value=0, {
        incProgress(.2, detail="Running diagnostic item-fit procedures")
        res <- pcds_item_fit(state$fit, N.resampling=input$resampling, randomseed=2026, X=state$data)
        incProgress(.8, detail="Extracting item-level output")
        itemfit_rv(res)
      })
      if (inherits(itemfit_rv(), "pcds_itemfit_error")) {
        showNotification(itemfit_rv()$message, type="error", duration=10)
      } else if (is.null(itemfit_rv())) {
        showNotification("Item-fit statistics could not be calculated for this model object.", type="error")
      } else {
        showNotification("Item-fit statistics calculated successfully.", type="message")
      }
    })

    output$itemfit_note <- renderUI({
      x <- itemfit_rv()
      if (is.null(state$fit)) return(pcds_notice("info","No fitted model","Estimate a model first."))
      if (is.null(x)) return(pcds_notice("warning","Item fit not calculated","Select Calculate item fit to evaluate item response residuals."))
      if (inherits(x,"pcds_itemfit_error")) return(pcds_notice("danger","Item-fit calculation failed",x$message))
      p("Multi-criteria item diagnostics: Evaluates both univariate marginal response discrepancies (Holm-adjusted p-values) and bivariate correlation residuals (Mean Absolute Bivariate Residual MABR, MaxBR, and Local Dependence counts).")
    })

    output$itemfit <- renderDT({
      x <- itemfit_rv()
      if (is.null(x) || inherits(x,"pcds_itemfit_error")) return(datatable(data.frame(Message="Run item-fit calculation to display results."), options=list(dom="t")))
      tab <- x$maxitemfit %||% x$proportion_correct
      if (is.null(tab)) return(datatable(data.frame(Message="No extractable item-fit table."), options=list(dom="t")))
      datatable(as.data.frame(tab), rownames=FALSE, options=list(pageLength=10, scrollX=TRUE))
    })

    output$download_metrics <- downloadHandler(
      filename=function() paste0("pcds_", state$fit_model %||% "cdm", "_fit_statistics.csv"),
      content=function(file) write.csv(if(is.null(state$fit)) data.frame() else metrics(), file, row.names=FALSE)
    )
    output$download_params <- downloadHandler(
      filename=function() paste0("pcds_", state$fit_model %||% "cdm", "_item_parameters.csv"),
      content=function(file) {
        tab <- if (!is.null(state$fit)) state$fit$item_params else data.frame()
        write.csv(tab, file, row.names=FALSE)
      }
    )
    output$download_comparison <- downloadHandler(
      filename=function() "pcds_model_comparison_statistics.csv",
      content=function(file) {
        tab <- if (length(state$models) > 0) comp_table() else data.frame(Message="No models compared.")
        write.csv(tab, file, row.names=FALSE)
      }
    )
    output$download_global_fit <- downloadHandler(
      filename=function() paste0("pcds_", state$fit_model %||% "cdm", "_global_fit_summary.csv"),
      content=function(file) {
        gf <- global_fit_res()
        tab <- if (!is.null(gf)) gf$summary else data.frame()
        write.csv(tab, file, row.names=FALSE)
      }
    )
    output$download_bivariate_residuals <- downloadHandler(
      filename=function() paste0("pcds_", state$fit_model %||% "cdm", "_bivariate_residuals.csv"),
      content=function(file) {
        gf <- global_fit_res()
        tab <- if (!is.null(gf)) gf$bivariate_table else data.frame()
        write.csv(tab, file, row.names=FALSE)
      }
    )
    output$download_itemfit <- downloadHandler(
      filename=function() paste0("pcds_", state$fit_model %||% "cdm", "_item_fit_diagnostics.csv"),
      content=function(file) {
        x <- itemfit_rv()
        tab <- if (is.null(x) || inherits(x,"pcds_itemfit_error")) NULL else x$maxitemfit %||% x$proportion_correct
        if (is.null(tab)) tab <- data.frame(Message="Item-fit output unavailable.")
        write.csv(as.data.frame(tab), file, row.names=FALSE)
      }
    )
  })
}
