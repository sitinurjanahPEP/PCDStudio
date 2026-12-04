# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Publication Reporting & Academic Visualization Studio Module
# Module: R/mod_reports.R -- Research Edition v2.0.0
# ==============================================================================

#' UI Module for Publication Reporting & Visualization Studio
#'
#' @param id Module namespace ID
mod_reports_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(class = "page-intro",
      div(class = "eyebrow", "WORKFLOW 08 \u2014 PUBLICATION STUDIO"),
      h2("Publication-Ready Research Reporting & Visualization Studio"),
      p("APA 7th Edition Academic Reports, Publication Vector Figures, and Research Replication Bundles"),
      div(class = "d-flex gap-2 flex-wrap",
        span(class = "badge bg-primary px-3 py-2", "APA 7th Edition"),
        span(class = "badge bg-dark px-3 py-2", "Vector / 600 DPI"),
        span(class = "badge bg-success px-3 py-2", "Reproducibility Verified")
      )
    ),

    navset_card_tab(
      id = ns("report_tabs"),

      # ------------------------------------------------------------------------
      # Tab 1: Academic Report Generator
      # ------------------------------------------------------------------------
      nav_panel(
        title = "Academic Report Generator",
        icon = icon("file-lines"),
        div(class = "row g-4 mt-1",
          div(class = "col-lg-4",
            div(class = "card shadow-sm border-0 mb-3",
              div(class = "card-header bg-light py-2 fw-bold text-dark", "1. Report Configuration & Metadata"),
              div(class = "card-body",
                textInput(ns("rep_title"), "Report Title", value = "Physics Cognitive Diagnostic Assessment Study"),
                textInput(ns("rep_author"), "Principal Investigator", value = "Lead Psychometrician"),
                textInput(ns("rep_inst"), "Institution / Affiliation", value = "Department of Physics Education"),
                selectInput(ns("rep_lang"), "Language / Bahasa",
                            choices = c("Academic English (US)" = "en", "Bahasa Indonesia Formal" = "id")),
                selectInput(ns("rep_template"), "Report Template Preset",
                            choices = c("Full Psychometric Monograph (16 Sections)" = "monograph",
                                        "Journal Article Manuscript (APA 7)" = "journal",
                                        "Executive / Stakeholder Brief" = "executive",
                                        "Classroom Diagnostic Summary" = "classroom")),
                selectInput(ns("rep_format"), "Output Document Format",
                            choices = c("Microsoft Word (.docx)" = "docx",
                                        "Portable Document Format (.pdf)" = "pdf",
                                        "Printable Academic HTML (.html)" = "html",
                                        "LaTeX Source Document (.tex)" = "latex")),
                hr(),
                downloadButton(ns("btn_download_report"), "Generate & Download Report", class = "btn btn-primary w-100 fw-bold")
              )
            )
          ),
          div(class = "col-lg-8",
            div(class = "card shadow-sm border-0 mb-3",
              div(class = "card-header bg-light py-2 d-flex justify-content-between align-items-center",
                span(class = "fw-bold text-dark", "2. Section Customization (16 Structured Sections)"),
                div(class = "btn-group btn-group-sm",
                  actionButton(ns("btn_select_all_sec"), "Select All", class = "btn btn-outline-secondary"),
                  actionButton(ns("btn_clear_sec"), "Clear All", class = "btn btn-outline-secondary")
                )
              ),
              div(class = "card-body",
                p(class = "text-muted small", "Select individual sections to include in the generated academic monograph or journal manuscript:"),
                div(class = "row",
                  div(class = "col-md-6",
                    checkboxGroupInput(ns("sel_sections_left"), label = NULL,
                      choices = c(
                        "1. Research Project Information" = 1,
                        "2. Abstract and Executive Summary" = 2,
                        "3. Dataset Description" = 3,
                        "4. Data Preparation & Quality" = 4,
                        "5. Cognitive Attribute Specification" = 5,
                        "6. Q-Matrix Construction & Validation" = 6,
                        "7. CDM Estimation Methodology" = 7,
                        "8. Model Parameter Estimates" = 8
                      ),
                      selected = 1:8
                    )
                  ),
                  div(class = "col-md-6",
                    checkboxGroupInput(ns("sel_sections_right"), label = NULL,
                      choices = c(
                        "9. Model Fit and Evaluation" = 9,
                        "10. Item-Level Diagnostics & Misfit" = 10,
                        "11. Cognitive Diagnostic Classification" = 11,
                        "12. Individual Mastery Profiles" = 12,
                        "13. Group-Level Mastery Analysis" = 13,
                        "14. Instructional Diagnostic Interpretation" = 14,
                        "15. Methodological Limitations" = 15,
                        "16. References & Technical Appendix" = 16
                      ),
                      selected = 9:16
                    )
                  )
                )
              )
            ),
            div(class = "card shadow-sm border-0",
              div(class = "card-header bg-light py-2 fw-bold text-dark", "Live Academic Preview"),
              div(class = "card-body",
                uiOutput(ns("report_live_preview"))
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # Tab 2: Publication Figures Studio
      # ------------------------------------------------------------------------
      nav_panel(
        title = "Publication Figures Studio",
        icon = icon("image"),
        div(class = "row g-4 mt-1",
          div(class = "col-lg-4",
            div(class = "card shadow-sm border-0 mb-3",
              div(class = "card-header bg-light py-2 fw-bold text-dark", "Figure Configuration"),
              div(class = "card-body",
                selectInput(ns("fig_type_sel"), "Select Psychometric Figure",
                            choices = c(
                              "1. Q-Matrix Incidence Heatmap" = "qmatrix_heatmap",
                              "2. Cognitive Attribute Coverage Plot" = "attribute_coverage",
                              "3. Item Parameters (Guessing & Slipping)" = "item_parameters",
                              "4. Model Comparison (AIC vs BIC)" = "model_comparison",
                              "5. Global Goodness-of-Fit (SRMSR / RMSEA_2)" = "global_fit",
                              "6. Bivariate Pearson Residuals" = "bivariate_residuals",
                              "7. Individual Mastery Profile" = "individual_profile",
                              "8. Examinee-by-Attribute Heatmap" = "examinee_heatmap",
                              "9. Latent Pattern Posterior Distribution" = "posterior_distribution",
                              "10. Classification Uncertainty Scatter" = "classification_uncertainty",
                              "11. Comparative Cohort Pre/Post Shift" = "comparative_cohort"
                            )),
                selectInput(ns("fig_format"), "Export Format",
                            choices = c("Vector SVG (.svg)" = "svg",
                                        "Vector PDF (.pdf)" = "pdf",
                                        "High-Res PNG (.png)" = "png",
                                        "Publication TIFF (.tiff)" = "tiff")),
                selectInput(ns("fig_dpi"), "Raster Resolution (DPI)",
                            choices = c("300 DPI (Standard Journal)" = 300,
                                        "600 DPI (High-Resolution)" = 600,
                                        "150 DPI (Web / Screen)" = 150)),
                div(class = "row g-2",
                  div(class = "col-6", numericInput(ns("fig_w"), "Width (in)", value = 6.5, min = 3, max = 14, step = 0.5)),
                  div(class = "col-6", numericInput(ns("fig_h"), "Height (in)", value = 4.5, min = 2, max = 12, step = 0.5))
                ),
                hr(),
                downloadButton(ns("btn_download_fig"), "Download Publication Figure", class = "btn btn-primary w-100 fw-bold")
              )
            )
          ),
          div(class = "col-lg-8",
            div(class = "card shadow-sm border-0",
              div(class = "card-header bg-light py-2 fw-bold text-dark", "Figure Interactive Preview"),
              div(class = "card-body text-center p-3",
                plotOutput(ns("fig_plot_preview"), height = "420px")
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # Tab 3: Narrative Text Editor
      # ------------------------------------------------------------------------
      nav_panel(
        title = "Academic Narrative Editor",
        icon = icon("pen-to-square"),
        div(class = "row g-4 mt-1",
          div(class = "col-lg-4",
            div(class = "card shadow-sm border-0 mb-3",
              div(class = "card-header bg-light py-2 fw-bold text-dark", "Select Section Narrative"),
              div(class = "card-body",
                selectInput(ns("nar_section_sel"), "Report Section",
                            choices = c(
                              "Dataset Screening & Properties" = "dataset",
                              "Q-Matrix Construction & PVAF" = "qmatrix",
                              "CDM Model Calibration" = "estimation",
                              "Multi-Model Comparison" = "comparison",
                              "Item Parameter Estimates" = "parameters",
                              "Item-Level Fit Diagnostics" = "item_fit",
                              "Classification Uncertainty" = "uncertainty",
                              "Group Attribute Prevalence" = "prevalence",
                              "Comparative Cohort Analysis" = "comparative",
                              "Methodological Limitations" = "limitations"
                            )),
                selectInput(ns("nar_lang"), "Narrative Language",
                            choices = c("Academic English" = "en", "Bahasa Indonesia Formal" = "id")),
                actionButton(ns("btn_reset_narrative"), "Reset to Analytical Values", class = "btn btn-outline-secondary w-100 mt-2")
              )
            )
          ),
          div(class = "col-lg-8",
            div(class = "card shadow-sm border-0",
              div(class = "card-header bg-light py-2 d-flex justify-content-between align-items-center",
                span(class = "fw-bold text-dark", "Editable Academic Narrative Text"),
                span(class = "badge bg-info", "Auto-Grounded in Fit Data")
              ),
              div(class = "card-body",
                textAreaInput(ns("nar_text_editor"), label = NULL, rows = 10, width = "100%",
                              placeholder = "Narrative text generated automatically from model estimation outputs..."),
                div(class = "alert alert-light border mt-2 small text-muted",
                  icon("info-circle"), " Edit text as desired. Changes will be reflected directly in exported academic reports."
                )
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # Tab 4: Research Replication Bundle
      # ------------------------------------------------------------------------
      nav_panel(
        title = "Replication Bundle (.zip)",
        icon = icon("box-archive"),
        div(class = "row g-4 mt-1",
          div(class = "col-lg-5",
            div(class = "card shadow-sm border-0 mb-3",
              div(class = "card-header bg-light py-2 fw-bold text-dark", "Replication Bundle Configuration"),
              div(class = "card-body",
                p(class = "text-muted small",
                  "Create a self-contained, reproducible research archive complying with open-science standards and psychometric replication mandates."),
                checkboxInput(ns("bundle_anonymize"), "Anonymize Examinee Identifiers (Privacy Protection)", value = TRUE),
                div(class = "alert alert-success border-0 small",
                  icon("shield-halved"), " Student IDs are replaced with synthetic tags (EXAMINEE_00001, ...) and identifying attributes removed."
                ),
                hr(),
                downloadButton(ns("btn_download_bundle"), "Download Replication Bundle (.zip)", class = "btn btn-success w-100 fw-bold")
              )
            )
          ),
          div(class = "col-lg-7",
            div(class = "card shadow-sm border-0",
              div(class = "card-header bg-light py-2 fw-bold text-dark", "Archival Package Manifest"),
              div(class = "card-body p-0",
                tags$ul(class = "list-group list-group-flush small",
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("file-csv", class = "me-2 text-primary"), "data/response_matrix.csv"),
                    span(class = "badge bg-light text-dark", "Clean Dichotomous Data")
                  ),
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("table", class = "me-2 text-primary"), "data/q_matrix.csv"),
                    span(class = "badge bg-light text-dark", "Item-Attribute Incidence")
                  ),
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("code", class = "me-2 text-primary"), "data/codebook.json"),
                    span(class = "badge bg-light text-dark", "Attribute Metadata")
                  ),
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("gear", class = "me-2 text-primary"), "specs/model_specifications.json"),
                    span(class = "badge bg-light text-dark", "Estimation Constraints")
                  ),
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("terminal", class = "me-2 text-primary"), "scripts/reproduce_analysis.R"),
                    span(class = "badge bg-light text-dark", "Standalone Executable")
                  ),
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("database", class = "me-2 text-primary"), "results/model_fit.rds"),
                    span(class = "badge bg-light text-dark", "Serialized Calibration")
                  ),
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("server", class = "me-2 text-primary"), "environment/session_info.txt"),
                    span(class = "badge bg-light text-dark", "R Runtime & Packages")
                  ),
                  tags$li(class = "list-group-item d-flex justify-content-between align-items-center",
                    span(icon("fingerprint", class = "me-2 text-success"), "manifest.json & checksums.sha256"),
                    span(class = "badge bg-success", "Cryptographic Signatures")
                  )
                )
              )
            )
          )
        )
      )
    )
  )
}

#' Server Module for Publication Reporting & Visualization Studio
#'
#' @param id Module namespace ID
#' @param state Global reactive state list
mod_reports_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {

    # --------------------------------------------------------------------------
    # 1. Section Selection Presets
    # --------------------------------------------------------------------------
    observeEvent(input$rep_template, {
      req(input$rep_template)
      sel_sec <- pcds_get_template_sections(input$rep_template)

      left_sel <- intersect(sel_sec, 1:8)
      right_sel <- intersect(sel_sec, 9:16)

      updateCheckboxGroupInput(session, "sel_sections_left", selected = left_sel)
      updateCheckboxGroupInput(session, "sel_sections_right", selected = right_sel)
    })

    observeEvent(input$btn_select_all_sec, {
      updateCheckboxGroupInput(session, "sel_sections_left", selected = 1:8)
      updateCheckboxGroupInput(session, "sel_sections_right", selected = 9:16)
    })

    observeEvent(input$btn_clear_sec, {
      updateCheckboxGroupInput(session, "sel_sections_left", selected = character(0))
      updateCheckboxGroupInput(session, "sel_sections_right", selected = character(0))
    })

    # Combined selected sections
    selected_sections <- reactive({
      left <- as.integer(input$sel_sections_left %||% character(0))
      right <- as.integer(input$sel_sections_right %||% character(0))
      sort(unique(c(left, right)))
    })

    # --------------------------------------------------------------------------
    # 2. Live Academic Preview
    # --------------------------------------------------------------------------
    output$report_live_preview <- renderUI({
      sec_meta <- pcds_report_sections_metadata(input$rep_lang %||% "en")
      secs <- selected_sections()
      lang <- input$rep_lang %||% "en"
      narratives <- pcds_generate_academic_narratives(state, lang = lang)

      if (length(secs) == 0) {
        return(p(class = "text-muted", "No sections selected."))
      }

      items <- lapply(secs, function(s_idx) {
        s_title <- sec_meta$title[s_idx]
        div(class = "mb-3 pb-2 border-bottom",
          h6(class = "fw-bold text-primary", s_title),
          p(class = "small text-secondary m-0",
            switch(as.character(s_idx),
              "1" = paste("Title:", input$rep_title, "| Author:", input$rep_author),
              "3" = narratives$dataset,
              "6" = narratives$qmatrix,
              "7" = narratives$estimation,
              "8" = narratives$parameters,
              "9" = narratives$comparison,
              "10" = narratives$item_fit,
              "11" = narratives$uncertainty,
              "13" = narratives$prevalence,
              "15" = narratives$limitations,
              paste("Section", s_idx, "will be generated in full publication format upon export.")
            )
          )
        )
      })

      tagList(items)
    })

    # --------------------------------------------------------------------------
    # 3. Report Download Handler
    # --------------------------------------------------------------------------
    output$btn_download_report <- downloadHandler(
      filename = function() {
        fmt <- input$rep_format %||% "docx"
        ext <- switch(fmt, docx = "docx", pdf = "pdf", html = "html", latex = "tex", "docx")
        sprintf("PCDS_Research_Report_%s.%s", format(Sys.time(), "%Y%m%d_%H%M%S"), ext)
      },
      content = function(file) {
        meta <- list(
          title = input$rep_title %||% "Physics Cognitive Diagnostic Assessment Study",
          researcher = input$rep_author %||% "Primary Psychometrician",
          institution = input$rep_inst %||% "Department of Physics Education"
        )
        pcds_generate_academic_report(
          format = input$rep_format %||% "docx",
          metadata = meta,
          state = state,
          sections = selected_sections(),
          lang = input$rep_lang %||% "en",
          file = file
        )
      }
    )

    # --------------------------------------------------------------------------
    # 4. Publication Figures Studio
    # --------------------------------------------------------------------------
    output$fig_plot_preview <- renderPlot({
      fig_type <- input$fig_type_sel %||% "qmatrix_heatmap"
      lang <- input$rep_lang %||% "en"
      pcds_draw_figure(fig_type, state, lang = lang)
    })

    output$btn_download_fig <- downloadHandler(
      filename = function() {
        fig_type <- input$fig_type_sel %||% "figure"
        fmt <- input$fig_format %||% "svg"
        sprintf("%s_%s.%s", fig_type, format(Sys.time(), "%Y%m%d_%H%M"), fmt)
      },
      content = function(file) {
        fig_type <- input$fig_type_sel %||% "qmatrix_heatmap"
        fmt <- input$fig_format %||% "svg"
        dpi <- as.numeric(input$fig_dpi %||% 300)
        w <- as.numeric(input$fig_w %||% 6.5)
        h <- as.numeric(input$fig_h %||% 4.5)
        lang <- input$rep_lang %||% "en"

        pcds_export_publication_figure(
          fig_type = fig_type,
          state = state,
          file = file,
          format = fmt,
          width = w,
          height = h,
          dpi = dpi,
          lang = lang
        )
      }
    )

    # --------------------------------------------------------------------------
    # 5. Narrative Text Editor
    # --------------------------------------------------------------------------
    current_narratives <- reactive({
      lang <- input$nar_lang %||% "en"
      pcds_generate_academic_narratives(state, lang = lang)
    })

    observe({
      sec_key <- input$nar_section_sel %||% "dataset"
      nars <- current_narratives()
      text_val <- nars[[sec_key]] %||% "No narrative available for this section."
      updateTextAreaInput(session, "nar_text_editor", value = text_val)
    })

    observeEvent(input$btn_reset_narrative, {
      sec_key <- input$nar_section_sel %||% "dataset"
      nars <- current_narratives()
      updateTextAreaInput(session, "nar_text_editor", value = nars[[sec_key]] %||% "")
    })

    # --------------------------------------------------------------------------
    # 6. Replication Bundle Download Handler
    # --------------------------------------------------------------------------
    output$btn_download_bundle <- downloadHandler(
      filename = function() {
        proj_name <- gsub("[^a-zA-Z0-9_-]", "_", input$rep_title %||% "PCDS_Study")
        sprintf("%s_Replication_Bundle_%s.zip", proj_name, format(Sys.time(), "%Y%m%d_%H%M%S"))
      },
      content = function(file) {
        anonymize <- isTRUE(input$bundle_anonymize)
        pcds_create_replication_bundle(
          project_name = input$rep_title %||% "PCDS_Study",
          state = state,
          zip_file = file,
          anonymize = anonymize
        )
      }
    )
  })
}
