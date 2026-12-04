# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Diagnostic Analysis & Reporting Module -- Research Edition v2.0.0
# Phase VI: Advanced Cognitive Diagnostic Interpretation & Evidence-Based Reporting
# ==========================================================================

diagnostics_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "page-intro",
      div(class = "eyebrow", "WORKFLOW 07 \u2014 COGNITIVE DIAGNOSTICS & INTERPRETATION"),
      h2("Advanced Cognitive Diagnostic Analysis & Evidence-Based Reporting"),
      p("Inspect Maximum A Posteriori (MAP) profiles, marginal mastery probabilities, posterior pattern distributions, classification uncertainty, and instructional interpretations.")
    ),
    pcds_notice("warning", "Diagnostic inference condition",
      "Individual diagnostic classifications and instructional interpretations should only be operationalized after verifying adequate Q-matrix specification, instrument identifiability, and acceptable global model fit."),

    navset_card_tab(
      id = ns("diag_tabs"),

      # ------------------------------------------------------------------------
      # TAB 1: INDIVIDUAL COGNITIVE DIAGNOSTIC PROFILES & INTERPRETATION
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("user-check"), "Individual Diagnostic Profiles"),
        fluidRow(
          column(5,
            pcds_card("Individual Examinee Inspector", subtitle = "Select examinee to inspect diagnostic profile & posterior distribution", icon_name = "magnifying-glass",
              fluidRow(
                column(6,
                  numericInput(ns("person_id"), "Examinee Index (Row Number)", value = 1, min = 1, step = 1)
                ),
                column(6,
                  selectInput(ns("dossier_lang"), "Interpretation Language",
                              choices = c("Academic English" = "en", "Bahasa Indonesia" = "id"), selected = "en")
                )
              ),
              div(class = "d-flex gap-2 mb-3",
                actionButton(ns("prev_person"), tagList(icon("chevron-left"), "Previous"), class = "btn btn-outline-secondary btn-sm flex-fill"),
                actionButton(ns("next_person"), tagList("Next", icon("chevron-right")), class = "btn btn-outline-secondary btn-sm flex-fill")
              ),
              uiOutput(ns("individual_profile_card")),
              hr(),
              h6(class = "fw-bold text-navy mb-2", "Mastery Probability Profile:"),
              uiOutput(ns("svg_individual_profile_ui")),
              hr(),
              h6(class = "fw-bold text-navy mb-2", "Posterior Latent Class Distribution:"),
              uiOutput(ns("svg_posterior_dist_ui")),
              div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_student_dossier"), tagList(icon("file-arrow-down"), "Export Diagnostic Dossier (TXT)"), class = "btn btn-outline-primary btn-sm")
              )
            ),
            pcds_notice("info", "Classification Distinction",
              "MAP indicates the discrete latent pattern that maximizes the joint posterior P(\u03B1 | Y). Marginal mastery probabilities (MP) indicate continuous posterior certainty [0, 1] for each individual attribute.")
          ),
          column(7,
            navset_card_tab(
              id = ns("individual_subtabs"),
              nav_panel(
                title = tagList(icon("lightbulb"), "Instructional Diagnostic Interpretation"),
                pcds_card("Evidence-Based Diagnostic Dossier", subtitle = "Substantive explanations and differentiated instructional recommendations", icon_name = "chalkboard-user",
                  uiOutput(ns("instructional_interpretation_ui")),
                  hr(),
                  h6(class = "fw-bold text-navy mb-2", "Attribute Competency Breakdown:"),
                  DTOutput(ns("individual_attr_table"))
                )
              ),
              nav_panel(
                title = tagList(icon("table"), "Sample-Wide Classification Matrix"),
                pcds_card("Full Cohort Classifications", subtitle = "Combined MAP classifications and marginal mastery probabilities (MP)", icon_name = "table",
                  uiOutput(ns("individual_note")),
                  DTOutput(ns("individual")),
                  div(class = "mt-3 pt-2 border-top d-flex justify-content-end gap-2",
                    downloadButton(ns("download_individual"), tagList(icon("file-arrow-down"), "Export Classifications (CSV)"), class = "btn btn-outline-primary btn-sm")
                  )
                )
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # TAB 2: CLASSIFICATION ACCURACY & UNCERTAINTY
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("shield-heart"), "Classification Accuracy & Uncertainty"),
        pcds_card("Test-Level Reliability & Uncertainty Telemetry", subtitle = "Pattern accuracy (\u03C4_pattern), attribute accuracy (\u03C4_k), and normalized Shannon entropy (Wang et al., 2015)", icon_name = "gauge-high",
          uiOutput(ns("uncertainty_summary")),
          fluidRow(
            column(6,
              pcds_card("Attribute-Level Classification Accuracy (\u03C4_k)", subtitle = "Empirical accuracy and posterior certainty per attribute", icon_name = "list-check",
                DTOutput(ns("attribute_accuracy_table"))
              )
            ),
            column(6,
              pcds_card("Classification Uncertainty Scatter Plot", subtitle = "Certainty Margin (P_max - P_2nd) vs Normalized Entropy (H)", icon_name = "chart-line",
                uiOutput(ns("svg_uncertainty_scatter_ui"))
              )
            )
          ),
          fluidRow(
            column(12,
              pcds_card("Examinee Uncertainty Diagnostics", subtitle = "Screening for respondents with ambiguous or boundary classifications", icon_name = "triangle-exclamation",
                DTOutput(ns("person_uncertainty_table")),
                div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                  downloadButton(ns("download_uncertainty"), tagList(icon("file-arrow-down"), "Export Uncertainty Metrics (CSV)"), class = "btn btn-outline-primary btn-sm")
                )
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # TAB 3: GROUP MASTERY, DISTRIBUTIONS & ASSOCIATIONS
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("users-viewfinder"), "Group Mastery & Associations"),
        fluidRow(
          column(6,
            pcds_card("Sample Attribute Mastery Prevalence", subtitle = "MAP prevalence vs Mean Marginal Probability", icon_name = "chart-simple",
              uiOutput(ns("svg_prevalence_ui")),
              hr(),
              uiOutput(ns("group_note")),
              DTOutput(ns("group")),
              div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_group"), tagList(icon("file-arrow-down"), "Export Group Summary (CSV)"), class = "btn btn-outline-primary btn-sm")
              )
            )
          ),
          column(6,
            pcds_card("Cohort Mastery Tiers & Performance Stratification", subtitle = "Distribution of examinees by number of mastered attributes", icon_name = "layer-group",
              DTOutput(ns("cohort_tiers_table")),
              hr(),
              h6(class = "fw-bold text-navy mb-2", "Attribute Co-Mastery Phi-Correlations:"),
              p(class = "text-muted small", "Correlations reflect substantive dependencies or prerequisite structures between cognitive attributes."),
              DTOutput(ns("correlation_table")),
              hr(),
              h6(class = "fw-bold text-navy mb-2", "Conditional Mastery Matrix (Prerequisite Dependencies):"),
              p(class = "text-muted small", "Cell (Row i, Col j) represents P(\u03B1_i = 1 | \u03B1_j = 1). Asymmetry indicates potential prerequisite directionality."),
              DTOutput(ns("conditional_mastery_table"))
            )
          )
        ),
        fluidRow(
          column(12,
            pcds_card("Sample-Wide Mastery Heatmap Visualizer", subtitle = "Continuous marginal probability distribution across examinees and attributes", icon_name = "border-all",
              fluidRow(
                column(4,
                  selectInput(ns("heatmap_sort"), "Sort Examinees By:",
                              choices = c("Overall Mastery Score (High to Low)" = "mastery",
                                          "Examinee ID" = "id",
                                          "Classification Uncertainty (Entropy)" = "entropy"),
                              selected = "mastery")
                ),
                column(4,
                  numericInput(ns("heatmap_max_n"), "Examinees to Display (Top N)", value = 40, min = 10, max = 200, step = 10)
                )
              ),
              uiOutput(ns("svg_heatmap_ui"))
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # TAB 4: LATENT PROFILES & AUDIT RECORD
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("cubes-stacked"), "Latent Profiles & Audit Record"),
        fluidRow(
          column(7,
            pcds_card("Observed vs Expected Latent Profile Distribution", subtitle = "Prevalence and frequency of distinct multi-attribute configurations", icon_name = "cubes-stacked",
              p(class = "text-muted small", "Displays the distribution of observed MAP patterns compared against expected posterior frequencies and estimated prior weights."),
              DTOutput(ns("profiles")),
              div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_profiles"), tagList(icon("file-arrow-down"), "Export Profile Distribution (CSV)"), class = "btn btn-outline-primary btn-sm")
              )
            )
          ),
          column(5,
            pcds_card("Session Audit Trail & Research Record", subtitle = "Complete specification of calibration parameters for reproducibility", icon_name = "clipboard-list",
              tableOutput(ns("record")),
              div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_record"), tagList(icon("file-arrow-down"), "Export Analysis Record (CSV)"), class = "btn btn-outline-primary btn-sm")
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # TAB 5: RESEARCH REPORTS & MULTI-FORMAT EXPORTS
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("file-lines"), "Research Reports & Multi-Format Exports"),
        fluidRow(
          column(6,
            pcds_card("Publication-Ready Research Reports", subtitle = "Comprehensive analytical documentation", icon_name = "file-pdf",
              p(class = "text-muted small", "Generate a self-contained, publication-ready research report with styled executive tables, method specifications, and diagnostic findings. Print directly or save as PDF via your browser's print engine."),
              downloadButton(ns("download_html_report"), tagList(icon("file-lines"), "Download Printable HTML / PDF Research Report"), class = "btn btn-primary w-100 mb-2"),
              p(class = "text-muted small mt-3", "Export all core psychometric data tables into a unified multi-sheet Excel workbook or structured research archive."),
              downloadButton(ns("download_excel_report"), tagList(icon("file-excel"), "Download Comprehensive Excel Workbook (.xlsx)"), class = "btn btn-outline-primary w-100 mb-2"),
              p(class = "text-muted small mt-3", "Download a pure, standalone R script to independently reproduce the exact analysis outside of PCDS."),
              downloadButton(ns("download_r_script"), tagList(icon("code"), "Download Pure R Reproducibility Script (.R)"), class = "btn btn-outline-primary w-100 mb-2"),
              p(class = "text-muted small mt-3", "Export batch instructional diagnostic recommendations across all examinees in the assessment cohort."),
              downloadButton(ns("download_cohort_recommendations"), tagList(icon("clipboard-check"), "Download Cohort Instructional Actions (CSV)"), class = "btn btn-outline-primary w-100")
            )
          ),
          column(6,
            pcds_card("Report Specification & Validation Audit", subtitle = "Standards compliance check", icon_name = "clipboard-check",
              div(class = "p-3 rounded bg-light border mb-3",
                strong("Included Core Research Sections:"),
                tags$ul(class = "mt-2 mb-0 small text-muted",
                  tags$li("Dataset metadata & response screening (N examinees, J items)"),
                  tags$li("Cognitive attribute taxonomy & Q-matrix incidence specification"),
                  tags$li("Structural identifiability (I_K check) & empirical PVAF validation"),
                  tags$li("Estimation algorithm configuration & convergence logs"),
                  tags$li("Item parameters (guessing, slipping, or success probabilities)"),
                  tags$li("Global information criteria (Deviance, AIC, BIC, CAIC, SABIC)"),
                  tags$li("Multi-model comparison table & Akaike weights"),
                  tags$li("Item-fit testing with Holm-Bonferroni correction"),
                  tags$li("Classification accuracy (\u03C4_pattern, \u03C4_k) & normalized Shannon entropy"),
                  tags$li("Evidence-based instructional interpretations with non-mastery differentiation")
                )
              ),
              pcds_notice("info", "Reproducibility Guarantee",
                "Reports adhere strictly to scientific transparency standards. Unavailable metrics are omitted rather than fabricated or imputed.")
            )
          )
        )
      )
    )
  )
}

diagnostics_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {

    # Navigation buttons for examinee inspector
    observeEvent(input$prev_person, {
      req(state$data)
      cur <- as.integer(input$person_id %||% 1)
      if (cur > 1) updateNumericInput(session, "person_id", value = cur - 1)
    })

    observeEvent(input$next_person, {
      req(state$data)
      cur <- as.integer(input$person_id %||% 1)
      N <- nrow(state$data)
      if (cur < N) updateNumericInput(session, "person_id", value = cur + 1)
    })

    # Basic reactive accessors
    map_data <- reactive({
      req(state$fit, state$data, state$Q)
      pcds_person_classification(state$fit, nrow(state$data), ncol(state$Q))
    })

    mp_data <- reactive({
      req(state$fit, state$data, state$Q)
      pcds_person_mp(state$fit, nrow(state$data), ncol(state$Q))
    })

    uncertainty_res <- reactive({
      req(state$fit)
      pcds_classification_uncertainty(state$fit)
    })

    attr_codes <- reactive({
      if (nrow(state$attributes) == ncol(state$Q)) state$attributes$code
      else paste0("A", seq_len(ncol(state$Q)))
    })

    attr_labels <- reactive({
      if (nrow(state$attributes) == ncol(state$Q)) {
        paste0(state$attributes$code, " \u2014 ", state$attributes$name)
      } else attr_codes()
    })

    map_named <- reactive({
      x <- map_data()
      if (is.null(x)) return(NULL)
      colnames(x) <- attr_labels()
      data.frame(Respondent = seq_len(nrow(x)), x, check.names = FALSE)
    })

    mp_named <- reactive({
      x <- mp_data()
      if (is.null(x)) return(NULL)
      colnames(x) <- attr_labels()
      data.frame(Respondent = seq_len(nrow(x)), x, check.names = FALSE)
    })

    # Phase VI: Individual Diagnostic Dossier Reactive
    individual_dossier <- reactive({
      req(state$fit, state$data)
      idx <- as.integer(input$person_id %||% 1)
      N <- nrow(state$data)
      if (is.na(idx) || idx < 1 || idx > N) return(NULL)
      lang <- input$dossier_lang %||% "en"
      pcds_individual_diagnostic_dossier(state$fit, person_id = idx, attributes_df = state$attributes, lang = lang)
    })

    # Phase VI: Group Diagnostic Analysis Reactive
    group_diag_res <- reactive({
      req(state$fit)
      pcds_group_diagnostic_analysis(state$fit, attributes_df = state$attributes, Q = state$Q)
    })

    # --------------------------------------------------------------------------
    # TAB 1 OUTPUTS: INDIVIDUAL COGNITIVE PROFILES
    # --------------------------------------------------------------------------

    output$individual_profile_card <- renderUI({
      req(state$fit, state$data)
      dossier <- individual_dossier()
      if (is.null(dossier)) return(pcds_notice("warning", "Invalid ID", "Select a valid examinee index."))

      is_high_cert <- grepl("High Certainty|Kepastian Tinggi", dossier$certainty_tier)
      badge_class <- if (is_high_cert) "badge bg-success" else "badge bg-warning text-dark"

      tagList(
        div(class = "p-3 rounded bg-light border mb-2",
          div(class = "d-flex justify-content-between align-items-center mb-2",
            strong(paste("Examinee #", dossier$person_id)),
            span(class = badge_class, dossier$certainty_tier)
          ),
          div(class = "small text-muted", paste("MAP Latent Pattern:", sprintf("[%s] (%s)", dossier$map_string, dossier$map_label))),
          div(class = "small text-muted", paste("Posterior Probability P_max:", dossier$p_max)),
          div(class = "small text-muted", paste("Certainty Margin (P_max - P_2nd):", dossier$certainty_margin)),
          div(class = "small text-muted", paste("Normalized Shannon Entropy (H):", dossier$shannon_entropy))
        ),
        if (isTRUE(dossier$has_discrepancy)) {
          div(class = "alert alert-warning py-2 px-3 small mb-2",
            icon("triangle-exclamation"),
            strong(" MAP vs Marginal Discrepancy: "),
            paste("Inconsistent decisions on", paste(dossier$discrepancy_attributes, collapse = ", "))
          )
        }
      )
    })

    output$svg_individual_profile_ui <- renderUI({
      dossier <- individual_dossier()
      if (is.null(dossier)) return(p("Awaiting examinee selection."))
      HTML(pcds_svg_individual_profile(dossier))
    })

    output$svg_posterior_dist_ui <- renderUI({
      dossier <- individual_dossier()
      if (is.null(dossier)) return(p("Awaiting examinee selection."))
      HTML(pcds_svg_posterior_distribution(dossier, top_l = 6))
    })

    output$instructional_interpretation_ui <- renderUI({
      dossier <- individual_dossier()
      if (is.null(dossier)) return(pcds_notice("info", "No Examinee Selected", "Select an examinee to view instructional interpretations."))

      # Convert the dossier markdown into safe, themed HTML
      div(class = "pcds-dossier",
        HTML(pcds_md_to_html(dossier$interpretation_text))
      )
    })

    output$individual_attr_table <- renderDT({
      dossier <- individual_dossier()
      if (is.null(dossier)) return(datatable(data.frame(Message = "Awaiting examinee selection."), options = list(dom = "t")))
      df <- dossier$attribute_profile_table[, c("Code", "Name", "MAP_Class", "Mastery_Probability", "Status")]
      names(df) <- c("Code", "Attribute Name", "MAP (0/1)", "Mastery Probability", "Diagnostic Status")
      datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 10)) |>
        formatPercentage("Mastery Probability", 1)
    })

    output$individual_note <- renderUI({
      if (is.null(state$fit)) return(pcds_notice("info", "No fitted model", "Estimate a CDM model first."))
      if (is.null(map_named()) && is.null(mp_named())) {
        return(pcds_notice("warning", "Individual output unavailable", "Classification matrix could not be extracted."))
      }
      p("Table reports binary MAP classifications (0/1) alongside continuous marginal mastery probabilities (MP) for each examinee.")
    })

    output$individual <- renderDT({
      map <- map_named()
      mp <- mp_named()
      if (is.null(map) && is.null(mp)) return(datatable(data.frame(Message = "Individual diagnostic outputs unavailable."), options = list(dom = "t")))
      if (is.null(map)) out <- mp
      else if (is.null(mp)) out <- map
      else {
        names(mp)[-1] <- paste0(names(mp)[-1], " (MP)")
        out <- cbind(map, mp[-1])
      }
      datatable(out, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) |>
        formatRound(columns = which(vapply(out, is.numeric, logical(1))), digits = 3)
    })

    # --------------------------------------------------------------------------
    # TAB 2 OUTPUTS: CLASSIFICATION ACCURACY & UNCERTAINTY
    # --------------------------------------------------------------------------

    output$uncertainty_summary <- renderUI({
      u <- uncertainty_res()
      if (is.null(u)) return(pcds_notice("info", "Uncertainty telemetry unavailable", "Fit a CDM to compute classification accuracy."))
      tagList(
        fluidRow(
          column(3, div(class = "metric-card", div(class = "metric-label", "Pattern Accuracy (\u03C4_pattern)"), div(class = "metric-value", sprintf("%.3f", u$tau_pattern)))),
          column(3, div(class = "metric-card", div(class = "metric-label", "Mean Attribute Accuracy (\u03C4_k)"), div(class = "metric-value", sprintf("%.3f", mean(u$attribute_accuracy$Classification_Accuracy %||% u$tau_pattern))))),
          column(3, div(class = "metric-card", div(class = "metric-label", "Mean Posterior Entropy"), div(class = "metric-value", sprintf("%.3f", u$mean_entropy)))),
          column(3, div(class = "metric-card", div(class = "metric-label", "Ambiguous Cases"), div(class = "metric-value metric-text", paste(u$n_uncertain, "examinees"))))
        ),
        pcds_notice("info", "Theoretical Reference",
          "Pattern accuracy (\u03C4_pattern) reflects the mean posterior probability of the selected latent class (Wang et al., 2015). Normalized entropy measures classification ambiguity on a 0-1 scale.")
      )
    })

    output$attribute_accuracy_table <- renderDT({
      u <- uncertainty_res()
      if (is.null(u)) return(datatable(data.frame(Message = "Awaiting model calibration."), options = list(dom = "t")))
      datatable(u$attribute_accuracy, rownames = FALSE, options = list(dom = "t")) |>
        formatPercentage(c("Classification_Accuracy", "Mean_Mastery_Probability", "Mastery_Prevalence"), 1)
    })

    output$svg_uncertainty_scatter_ui <- renderUI({
      req(state$fit)
      HTML(pcds_svg_uncertainty_scatter(state$fit))
    })

    output$person_uncertainty_table <- renderDT({
      u <- uncertainty_res()
      if (is.null(u)) return(datatable(data.frame(Message = "Awaiting model calibration."), options = list(dom = "t")))
      datatable(u$person_uncertainty, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE))
    })

    # --------------------------------------------------------------------------
    # TAB 3 OUTPUTS: GROUP MASTERY & ASSOCIATIONS
    # --------------------------------------------------------------------------

    output$svg_prevalence_ui <- renderUI({
      g <- group_diag_res()
      if (is.null(g)) return(p("Awaiting model calibration."))
      HTML(pcds_svg_attribute_prevalence(g))
    })

    output$group_note <- renderUI({
      if (is.null(group_diag_res())) pcds_notice("warning", "Group summary unavailable",
        "A group summary requires MAP classifications or marginal mastery probabilities from the fitted model.")
      else p("Prevalence reflects the sample proportion classified into mastery under MAP. Mean MP is the continuous expected posterior probability.")
    })

    output$group <- renderDT({
      g <- group_diag_res()
      if (is.null(g)) return(datatable(data.frame(Message = "Group summary unavailable."), options = list(dom = "t")))
      df <- g$prevalence_table[, c("Attribute_Code", "Attribute_Name", "MAP_Mastery_Count", "MAP_Prevalence", "Mean_Marginal_Prob", "Pct_Definite_Master", "Pct_Developing", "Pct_Definite_NonMaster")]
      names(df) <- c("Code", "Attribute Name", "Mastered (N)", "MAP Prevalence", "Mean MP", "% Definite Master", "% Developing", "% Non-Master")
      datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 10)) |>
        formatPercentage(c("MAP Prevalence", "Mean MP"), 1)
    })

    output$cohort_tiers_table <- renderDT({
      g <- group_diag_res()
      if (is.null(g)) return(datatable(data.frame(Message = "Cohort tiers unavailable."), options = list(dom = "t")))
      df <- g$performance_tiers
      names(df) <- c("Attributes Mastered", "Cohort Performance Tier", "Frequency (N)", "Proportion")
      datatable(df, rownames = FALSE, options = list(dom = "t")) |>
        formatPercentage("Proportion", 1)
    })

    output$correlation_table <- renderDT({
      g <- group_diag_res()
      if (is.null(g)) return(datatable(data.frame(Message = "Correlation matrix unavailable."), options = list(dom = "t")))
      datatable(as.data.frame(g$phi_correlation_matrix), rownames = TRUE, options = list(dom = "t"))
    })

    output$conditional_mastery_table <- renderDT({
      g <- group_diag_res()
      if (is.null(g)) return(datatable(data.frame(Message = "Conditional mastery matrix unavailable."), options = list(dom = "t")))
      datatable(as.data.frame(g$conditional_mastery_matrix), rownames = TRUE, options = list(dom = "t")) |>
        formatPercentage(seq_len(ncol(g$conditional_mastery_matrix)), 1)
    })

    output$svg_heatmap_ui <- renderUI({
      req(state$fit)
      sort_val <- input$heatmap_sort %||% "mastery"
      max_n <- as.integer(input$heatmap_max_n %||% 40)
      HTML(pcds_svg_examinee_heatmap(state$fit, max_n = max_n, sort_by = sort_val))
    })

    # --------------------------------------------------------------------------
    # TAB 4 OUTPUTS: PROFILES & AUDIT
    # --------------------------------------------------------------------------

    output$profiles <- renderDT({
      g <- group_diag_res()
      if (is.null(g) || is.null(g$latent_profiles)) return(datatable(data.frame(Message = "MAP profile frequencies unavailable."), options = list(dom = "t")))
      df <- g$latent_profiles[, c("Pattern_Code", "Pattern_Label", "Mastered_Attributes_Count", "MAP_Frequency", "MAP_Proportion", "Expected_Frequency", "Expected_Proportion")]
      names(df) <- c("Pattern", "Pattern Description", "Attributes Mastered", "MAP Count", "MAP Prop", "Expected N", "Expected Prop")
      datatable(df, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE)) |>
        formatPercentage(c("MAP Prop", "Expected Prop"), 1)
    })

    record_data <- reactive({
      data.frame(
        Field = c("Project", "Data file", "Respondents", "Items", "Attributes", "Active Model", "Engine", "Converged", "Iterations", "LogLik", "AIC", "Analysis timestamp"),
        Value = c(
          input$project_name %||% "Physics Diagnostics Project",
          state$data_name %||% "Not imported",
          if (is.null(state$data)) "\u2014" else nrow(state$data),
          if (is.null(state$data)) "\u2014" else ncol(state$data),
          nrow(state$attributes),
          state$fit_model %||% "Not estimated",
          if (is.null(state$fit)) "\u2014" else state$fit$engine,
          if (is.null(state$fit)) "\u2014" else if (isTRUE(state$fit$converged)) "Yes" else "No",
          if (is.null(state$fit)) "\u2014" else state$fit$n_iter %||% "N/A",
          if (is.null(state$fit)) "\u2014" else sprintf("%.3f", state$fit$logLik %||% NA_real_),
          if (is.null(state$fit)) "\u2014" else sprintf("%.3f", state$fit$AIC %||% NA_real_),
          as.character(Sys.time())
        )
      )
    })
    output$record <- renderTable(record_data(), striped = TRUE, bordered = FALSE, spacing = "s")

    # --------------------------------------------------------------------------
    # DOWNLOAD HANDLERS
    # --------------------------------------------------------------------------

    output$download_student_dossier <- downloadHandler(
      filename = function() paste0("pcds_student_dossier_examinee_", input$person_id %||% 1, "_", format(Sys.Date(), "%Y%m%d"), ".txt"),
      content = function(file) {
        dossier <- individual_dossier()
        txt <- if (!is.null(dossier)) dossier$interpretation_text else "No dossier available."
        writeLines(txt, file)
      }
    )

    output$download_individual <- downloadHandler(
      filename = function() paste0("pcds_", state$fit_model %||% "cdm", "_individual_classifications.csv"),
      content = function(file) {
        map <- map_named(); mp <- mp_named()
        if (is.null(map) && is.null(mp)) out <- data.frame(Message = "Individual diagnostic outputs unavailable.")
        else if (is.null(map)) out <- mp
        else if (is.null(mp)) out <- map
        else { names(mp)[-1] <- paste0(names(mp)[-1], " (MP)"); out <- cbind(map, mp[-1]) }
        write.csv(out, file, row.names = FALSE)
      }
    )

    output$download_uncertainty <- downloadHandler(
      filename = function() paste0("pcds_", state$fit_model %||% "cdm", "_classification_uncertainty.csv"),
      content = function(file) {
        u <- uncertainty_res()
        tab <- if (!is.null(u)) u$person_uncertainty else data.frame(Message = "Uncertainty unavailable.")
        write.csv(tab, file, row.names = FALSE)
      }
    )

    output$download_group <- downloadHandler(
      filename = function() paste0("pcds_", state$fit_model %||% "cdm", "_group_mastery.csv"),
      content = function(file) {
        g <- group_diag_res()
        x <- if (!is.null(g)) g$prevalence_table else data.frame(Message = "Group summary unavailable.")
        write.csv(x, file, row.names = FALSE)
      }
    )

    output$download_profiles <- downloadHandler(
      filename = function() paste0("pcds_", state$fit_model %||% "cdm", "_profile_distribution.csv"),
      content = function(file) {
        g <- group_diag_res()
        x <- if (!is.null(g)) g$latent_profiles else data.frame(Message = "Profiles unavailable.")
        write.csv(x, file, row.names = FALSE)
      }
    )

    output$download_record <- downloadHandler(
      filename = function() "pcds_analysis_record.csv",
      content = function(file) write.csv(record_data(), file, row.names = FALSE)
    )

    output$download_cohort_recommendations <- downloadHandler(
      filename = function() paste0("pcds_", state$fit_model %||% "cdm", "_cohort_instructional_actions.csv"),
      content = function(file) {
        req(state$fit)
        lang <- input$dossier_lang %||% "en"
        batch_res <- pcds_batch_diagnostic_interpretations(state$fit, attributes_df = state$attributes, lang = lang)
        if (!is.null(batch_res)) {
          df_out <- data.frame(
            Person_ID = seq_len(batch_res$N),
            MAP_Pattern = vapply(batch_res$dossiers, function(d) d$map_string, character(1)),
            Certainty_Tier = vapply(batch_res$dossiers, function(d) d$certainty_tier, character(1)),
            Entropy = vapply(batch_res$dossiers, function(d) d$shannon_entropy, numeric(1)),
            Margin = vapply(batch_res$dossiers, function(d) d$certainty_margin, numeric(1)),
            Mastered_Attributes = vapply(batch_res$dossiers, function(d) paste(d$mastered_attributes, collapse = "; "), character(1)),
            Developing_Attributes = vapply(batch_res$dossiers, function(d) paste(d$developing_attributes, collapse = "; "), character(1)),
            Unmastered_Attributes = vapply(batch_res$dossiers, function(d) paste(d$unmastered_attributes, collapse = "; "), character(1)),
            stringsAsFactors = FALSE
          )
          write.csv(df_out, file, row.names = FALSE)
        } else {
          write.csv(data.frame(Message = "Batch diagnostics unavailable."), file, row.names = FALSE)
        }
      }
    )

    output$download_html_report <- downloadHandler(
      filename = function() paste0("pcds_research_report_", state$fit_model %||% "cdm", "_", format(Sys.Date(), "%Y%m%d"), ".html"),
      content = function(file) {
        html_content <- pcds_generate_html_report(input$project_name %||% "Physics Diagnostics Project", state)
        writeLines(html_content, file)
      }
    )

    output$download_excel_report <- downloadHandler(
      filename = function() paste0("pcds_research_export_", state$fit_model %||% "cdm", "_", format(Sys.Date(), "%Y%m%d"), if (requireNamespace("openxlsx", quietly = TRUE)) ".xlsx" else ".csv"),
      content = function(file) {
        pcds_export_excel(input$project_name %||% "Physics Diagnostics Project", state, file)
      }
    )

    output$download_r_script <- downloadHandler(
      filename = function() paste0("pcds_reproducibility_", state$fit_model %||% "cdm", ".R"),
      content = function(file) {
        r_code <- pcds_generate_r_script(
          project_name = input$project_name %||% "Physics Diagnostics Project",
          data_name = state$data_name %||% "data.csv",
          model = state$fit_model %||% "DINA",
          engine = state$fit$engine %||% "native",
          Q = state$Q
        )
        writeLines(r_code, file)
      }
    )
  })
}
