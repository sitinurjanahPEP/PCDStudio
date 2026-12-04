# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# CDM Estimation Module -- Research Edition
# ==========================================================================

run_pcds_model <- function(dat, Q, model, engine = "auto", max_iter = 5000, tol = 1e-6, n_starts = 1) {
  pcds_fit_cdm(dat, Q, model = model, engine = engine, max_iter = max_iter, tol = tol, n_starts = n_starts)
}

estimation_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="page-intro",
      div(class="eyebrow","WORKFLOW 05"),
      h2("Cognitive diagnostic model estimation"),
      p("Calibrate the selected CDM engine against the validated response matrix and Q-matrix incidence structure.")
    ),
    fluidRow(
      column(4,
        pcds_card("Model configuration & engine", subtitle="Select psychometric CDM formulation", icon_name="sliders",
          selectInput(ns("model"), "Cognitive diagnostic model",
            choices=c("DINA (Deterministic Input, Noisy 'And' Gate)" = "DINA",
                      "DINO (Deterministic Input, Noisy 'Or' Gate)" = "DINO",
                      "G-DINA (Generalized DINA)" = "G-DINA",
                      "A-CDM (Additive CDM)" = "A-CDM",
                      "LLM (Linear Logistic Model)" = "LLM",
                      "LCDM (Log-Linear CDM)" = "LCDM")),
          selectInput(ns("engine"), "Estimation backend engine",
            choices=c("Automatic (GDINA if installed, Native reference EM fallback)" = "auto",
                      "PCDS Native Reference MML-EM Engine" = "native",
                      "GDINA Package Engine" = "GDINA")),
          fluidRow(
            column(6,
              selectInput(ns("max_iter"), "Max iterations",
                choices=c("5000" = "5000", "2000" = "2000", "1000" = "1000"), selected = "5000")
            ),
            column(6,
              selectInput(ns("conv_crit"), "Tolerance",
                choices=c("1e-6" = "0.000001", "1e-5" = "0.00001", "1e-4" = "0.0001"), selected = "0.000001")
            )
          ),
          selectInput(ns("n_starts"), "Number of EM starts (native engine)",
            choices=c("1 (default start only)" = "1", "5" = "5", "10 (recommended when 2^K is large relative to N)" = "10", "20" = "20"),
            selected = "1"),
          div(class="pcds-confirm-check p-2 rounded border my-3",
            checkboxInput(ns("confirm"), "I confirm that data and Q-matrix specifications have been reviewed.", FALSE)
          ),
          actionButton(ns("run"), tagList(icon("calculator"), "Execute model calibration"), class="btn btn-primary w-100")
        ),
        pcds_notice("warning","Estimation safeguards",
          "Model calibration is unlocked only after completing data screening and structural Q-matrix validation. Inspect convergence criteria and log-likelihood iterations.")
      ),
      column(8,
        pcds_card("Estimation convergence & engine telemetry", subtitle="Convergence status, likelihood progression, and parameter stability", icon_name="chart-line",
          uiOutput(ns("status")),
          uiOutput(ns("convergence_telemetry")),
          uiOutput(ns("convergence_plot_ui"))
        ),
        pcds_card("Psychometric engine log & parameter summary", subtitle="Real-time output stream from calibration engine", icon_name="terminal",
          verbatimTextOutput(ns("output"))
        )
      )
    )
  )
}

estimation_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$run, {
      req(state$data, state$Q)
      if (!isTRUE(state$data_valid)) {
        showNotification("Validate response data before estimation.", type="error")
        return()
      }
      qcheck <- validate_qmatrix(state$Q, item_names = names(state$data),
                                  attribute_names = state$attributes$code)
      if (!qcheck$ok) {
        showNotification(qcheck$message, type="error")
        return()
      }
      if (!isTRUE(state$q_validated)) {
        showNotification("Run Q-matrix structural validation before estimation.", type="error")
        return()
      }
      if (!isTRUE(input$confirm)) {
        showNotification("Confirm that you have reviewed the data and Q-matrix.", type="warning")
        return()
      }

      max_iter <- as.integer(input$max_iter %||% 5000)
      tol <- as.numeric(input$conv_crit %||% 1e-6)
      n_starts <- as.integer(input$n_starts %||% 1)
      engine <- input$engine %||% "auto"

      withProgress(message="Estimating cognitive diagnostic model", value=0, {
        incProgress(0.2, detail="Preparing response matrix and Q-matrix")
        result <- tryCatch(
          run_pcds_model(
            as.matrix(state$data),
            state$Q,
            input$model,
            engine = engine,
            max_iter = max_iter,
            tol = tol,
            n_starts = n_starts
          ),
          error=function(e) e
        )
        incProgress(0.8, detail="Extracting standardized parameter matrices")
        if (inherits(result, "error")) {
          state$fit <- NULL
          state$fit_model <- input$model
          state$fit_message <- conditionMessage(result)
          showNotification(conditionMessage(result), type="error", duration=10)
        } else {
          state$fit <- result
          state$fit_model <- input$model
          state$fit_message <- NULL
          state$models[[input$model]] <- result
          showNotification(paste(input$model, "estimation completed. Inspect output and convergence details."), type="message")
        }
      })
    })

    output$status <- renderUI({
      if (is.null(state$fit)) {
        if (!is.null(state$fit_message)) pcds_notice("danger","Estimation error",state$fit_message)
        else pcds_notice("info","No estimation run","Select a model and run estimation after completing the required workflow stages.")
      } else {
        fit_obj <- state$fit
        pcds_notice("success",
          paste(state$fit_model, "calibration successfully completed"),
          paste("Engine:", fit_obj$engine,
                "\u00B7 Converged:", if (isTRUE(fit_obj$converged)) "Yes" else "No",
                "\u00B7 Iterations:", fit_obj$n_iter %||% "N/A",
                "\u00B7 LogLik:", if (!is.na(fit_obj$logLik)) sprintf("%.3f", fit_obj$logLik) else "N/A",
                "\u00B7 AIC:", if (!is.na(fit_obj$AIC)) sprintf("%.3f", fit_obj$AIC) else "N/A",
                "\u00B7 BIC:", if (!is.na(fit_obj$BIC)) sprintf("%.3f", fit_obj$BIC) else "N/A")
        )
      }
    })

    output$convergence_telemetry <- renderUI({
      fit_obj <- state$fit
      if (is.null(fit_obj)) return(NULL)

      final_ll <- fit_obj$logLik %||% NA
      n_bound <- 0
      if (!is.null(fit_obj$item_params) && "Boundary_Flag" %in% names(fit_obj$item_params)) {
        n_bound <- sum(fit_obj$item_params$Boundary_Flag != "Normal", na.rm = TRUE)
      }
      max_chg <- if (!is.null(fit_obj$delta_history) && length(fit_obj$delta_history) > 0) utils::tail(fit_obj$delta_history, 1) else NA

      div(class = "row my-3",
        column(3, div(class = "metric-card", div(class = "metric-label", "Log-Likelihood (ln L)"), div(class = "metric-value", if (!is.na(final_ll)) sprintf("%.2f", final_ll) else "N/A"))),
        column(3, div(class = "metric-card", div(class = "metric-label", "EM Iterations"), div(class = "metric-value", fit_obj$n_iter %||% "N/A"))),
        column(3, div(class = "metric-card", div(class = "metric-label", "Final Max Change (\u0394)"), div(class = "metric-value", if (!is.na(max_chg)) sprintf("%.2e", max_chg) else "N/A"))),
        column(3, div(class = "metric-card", div(class = "metric-label", "Boundary Flags"), div(class = if (n_bound > 0) "metric-value text-warning" else "metric-value text-success", n_bound)))
      )
    })

    output$convergence_plot_ui <- renderUI({
      fit_obj <- state$fit
      if (is.null(fit_obj)) return(NULL)
      div(class = "overflow-auto border rounded p-2 bg-white my-3 text-center",
        HTML(pcds_render_convergence_trajectory_svg(fit_obj))
      )
    })

    output$output <- renderText({
      if (!is.null(state$fit)) paste(state$fit$summary, collapse="\n")
      else "No model output available."
    })
  })
}
