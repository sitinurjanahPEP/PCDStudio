# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Research Project Management & Workspace Module -- Research Edition v2.0.0
# Module: R/mod_project.R
# ==============================================================================

project_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "page-intro",
      div(class = "eyebrow", "RESEARCH PROJECT WORKSPACE & PERSISTENCE"),
      h2("Project Management, Session Persistence & Version Control"),
      p("Save and restore your complete CDM research workspace, manage project metadata, track dataset revisions, and create encrypted integrity backups.")
    ),
    navset_card_tab(
      id = ns("project_tabs"),

      # ------------------------------------------------------------------------
      # SUBTAB 1: PROJECT METADATA & REPOSITORY OVERVIEW
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("folder-open"), "Project Metadata & Overview"),
        fluidRow(
          column(6,
            pcds_card("Research Project Specifications", subtitle = "Study context and scientific metadata", icon_name = "pen-to-square",
              textInput(ns("meta_title"), "Project Title", value = "Physics Cognitive Diagnostic Study"),
              fluidRow(
                column(6, textInput(ns("meta_researcher"), "Principal Investigator", value = "Lead Psychometrician")),
                column(6, textInput(ns("meta_institution"), "Institution", value = "Physics Education Research Lab"))
              ),
              textAreaInput(ns("meta_objectives"), "Research Objectives & Hypotheses",
                            value = "Evaluate latent mastery trajectories and prerequisite structures across Newtonian mechanics competencies.",
                            rows = 3),
              textAreaInput(ns("meta_assessment"), "Assessment Instrument Description",
                            value = "Mechanics Baseline Diagnostic Inventory (dichotomous items measuring kinematics, Newton's laws, energy).",
                            rows = 2),
              textAreaInput(ns("meta_desc"), "Methodological Notes",
                            value = "Calibrated under Marginal Maximum Likelihood EM with exact conditional expectations.",
                            rows = 2),
              div(class = "d-flex justify-content-end mt-2",
                actionButton(ns("save_metadata_btn"), tagList(icon("floppy-disk"), "Update Project Metadata"), class = "btn btn-primary btn-sm")
              )
            )
          ),
          column(6,
            pcds_card("Project Telemetry & Analytical Status", subtitle = "Current workspace state and data integrity", icon_name = "gauge-high",
              uiOutput(ns("workspace_telemetry_ui")),
              hr(),
              h6(class = "fw-bold text-navy mb-2", "Audit Trail History:"),
              DTOutput(ns("audit_trail_table"))
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # SUBTAB 2: SAVE & RESTORE (.PCDS ARCHIVE)
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("box-archive"), "Save & Reopen (.pcds Archive)"),
        fluidRow(
          column(6,
            pcds_card("Export Project Archive (.pcds)", subtitle = "Preserve complete analytical state for future sessions or peer review", icon_name = "download",
              p(class = "text-muted small",
                "The native .pcds project archive preserves your dataset, attribute taxonomy, Q-matrix version history, calibrated models, diagnostic outputs, and audit records with a cryptographic SHA-256 integrity checksum."),
              div(class = "p-3 rounded bg-light border mb-3",
                strong("Archive Integrity Guarantee:"),
                tags$ul(class = "small text-muted mb-0 mt-1",
                  tags$li("Includes full mathematical state (models, log-likelihood history, convergence logs)"),
                  tags$li("Protected by SHA-256 integrity signature to detect corruption or tampering"),
                  tags$li("Enables 100% exact session restoration without re-estimating models")
                )
              ),
              downloadButton(ns("download_project_pcds"), tagList(icon("box-archive"), "Download Project Archive (.pcds)"), class = "btn btn-primary w-100 mb-2"),
              div(class = "d-flex justify-content-end",
                actionButton(ns("create_backup_btn"), tagList(icon("clock-rotate-left"), "Save Local Snapshot Backup"), class = "btn btn-outline-secondary btn-sm")
              )
            )
          ),
          column(6,
            pcds_card("Reopen Project Archive (.pcds)", subtitle = "Restore previous research workspace and continue analysis", icon_name = "upload",
              p(class = "text-muted small",
                "Upload a saved .pcds file to restore your entire research session. The system verifies cryptographic integrity and repopulates all analytical modules."),
              fileInput(ns("upload_project_pcds"), "Choose .pcds Project File", accept = c(".pcds", ".rds")),
              uiOutput(ns("upload_verification_ui")),
              div(class = "mt-3",
                actionButton(ns("confirm_restore_btn"), tagList(icon("rotate"), "Restore Session State into Workspace"), class = "btn btn-success w-100", disabled = TRUE)
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # SUBTAB 3: DATASET REVISION & DEPENDENCY AUDIT
      # ------------------------------------------------------------------------
      nav_panel(
        title = tagList(icon("database"), "Dataset Revisions & Invalidation"),
        fluidRow(
          column(6,
            pcds_card("Safe Dataset Replacement", subtitle = "Import updated cohort data with automated dependency checking", icon_name = "arrow-right-arrow-left",
              p(class = "text-muted small",
                "Replacing an active dataset triggers rigorous integrity checks against the current Q-matrix. Downstream model estimations are safely invalidated to prevent silently preserving inconsistent results."),
              fileInput(ns("replace_data_file"), "Select Replacement Dataset (CSV)", accept = c(".csv", ".txt")),
              uiOutput(ns("replace_check_ui")),
              div(class = "mt-3",
                actionButton(ns("confirm_replace_btn"), tagList(icon("triangle-exclamation"), "Apply Dataset Replacement & Invalidate Downstream"), class = "btn btn-warning w-100", disabled = TRUE)
              )
            )
          ),
          column(6,
            pcds_card("Dataset Version History Log", subtitle = "Record of all imported datasets and cryptographic hashes", icon_name = "clock-rotate-left",
              DTOutput(ns("dataset_history_table"))
            )
          )
        )
      )
    )
  )
}

project_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {

    # Reactive project metadata
    current_metadata <- reactive({
      if (!is.null(state$metadata)) {
        state$metadata
      } else {
        pcds_create_project_metadata(
          title = input$meta_title %||% state$project_name %||% "Physics Diagnostic Project",
          researcher = input$meta_researcher %||% "Lead Psychometrician",
          institution = input$meta_institution %||% "Physics Education Research Lab",
          objectives = input$meta_objectives %||% "",
          assessment_desc = input$meta_assessment %||% "",
          n_examinees = if (!is.null(state$data)) nrow(state$data) else NA_integer_,
          n_items = if (!is.null(state$data)) ncol(state$data) else NA_integer_,
          n_attributes = if (!is.null(state$Q)) ncol(state$Q) else NA_integer_,
          description = input$meta_desc %||% ""
        )
      }
    })

    # Update metadata from form inputs
    observeEvent(input$save_metadata_btn, {
      meta <- pcds_create_project_metadata(
        title = input$meta_title,
        researcher = input$meta_researcher,
        institution = input$meta_institution,
        objectives = input$meta_objectives,
        assessment_desc = input$meta_assessment,
        n_examinees = if (!is.null(state$data)) nrow(state$data) else NA_integer_,
        n_items = if (!is.null(state$data)) ncol(state$data) else NA_integer_,
        n_attributes = if (!is.null(state$Q)) ncol(state$Q) else NA_integer_,
        description = input$meta_desc
      )
      state$metadata <- meta
      state$project_name <- input$meta_title
      # Log to audit trail
      if (is.null(state$audit_log)) state$audit_log <- list()
      state$audit_log[[length(state$audit_log) + 1]] <- list(
        timestamp = Sys.time(),
        action = paste("Project metadata updated:", input$meta_title),
        user = input$meta_researcher
      )
      showNotification("Project metadata successfully updated.", type = "message")
    })

    # Workspace Telemetry Card
    output$workspace_telemetry_ui <- renderUI({
      N <- if (!is.null(state$data)) nrow(state$data) else 0
      J <- if (!is.null(state$data)) ncol(state$data) else 0
      K <- if (!is.null(state$Q)) ncol(state$Q) else 0
      n_models <- length(state$models %||% list())
      has_fit <- !is.null(state$fit)
      conv_text <- if (has_fit) (if (isTRUE(state$fit$converged)) "Yes (Converged)" else "No") else "Not Estimated"

      tagList(
        div(class = "row g-2 mb-3",
          div(class = "col-6", div(class = "p-2 rounded bg-light border text-center", strong("Dataset: "), span(sprintf("%d Examinees \u00D7 %d Items", N, J)))),
          div(class = "col-6", div(class = "p-2 rounded bg-light border text-center", strong("Q-Matrix: "), span(sprintf("%d Items \u00D7 %d Attributes", if (!is.null(state$Q)) nrow(state$Q) else 0, K)))),
          div(class = "col-6", div(class = "p-2 rounded bg-light border text-center", strong("Active Model: "), span(state$fit_model %||% "None"))),
          div(class = "col-6", div(class = "p-2 rounded bg-light border text-center", strong("Convergence: "), span(conv_text)))
        ),
        div(class = "small text-muted",
          paste("Data Checksum (SHA-256):", if (!is.null(state$data)) substr(pcds_compute_checksum(state$data), 1, 16) else "None", "..."),
          br(),
          paste("Q-Matrix Checksum (SHA-256):", if (!is.null(state$Q)) substr(pcds_compute_checksum(state$Q), 1, 16) else "None", "..."),
          br(),
          paste("Multi-Model Cache:", n_models, "model(s) calibrated")
        )
      )
    })

    # Audit Trail Table
    output$audit_trail_table <- renderDT({
      log_list <- state$audit_log %||% list()
      if (length(log_list) == 0) {
        return(datatable(data.frame(Timestamp = as.character(Sys.time()), Action = "Session initialized", User = "System"), options = list(dom = "t")))
      }
      df <- data.frame(
        Timestamp = vapply(log_list, function(x) format(x$timestamp, "%Y-%m-%d %H:%M:%S"), character(1)),
        Action = vapply(log_list, function(x) as.character(x$action %||% ""), character(1)),
        User = vapply(log_list, function(x) as.character(x$user %||% "User"), character(1)),
        stringsAsFactors = FALSE
      )
      df <- df[order(nrow(df):1), ]
      datatable(df, rownames = FALSE, options = list(dom = "tp", pageLength = 5, ordering = FALSE))
    })

    # Export Project Archive (.pcds)
    output$download_project_pcds <- downloadHandler(
      filename = function() {
        title_slug <- gsub("[^A-Za-z0-9_-]", "_", input$meta_title %||% "PCDS_Project")
        paste0(title_slug, "_", format(Sys.Date(), "%Y%m%d"), ".pcds")
      },
      content = function(file) {
        meta <- pcds_create_project_metadata(
          title = input$meta_title,
          researcher = input$meta_researcher,
          institution = input$meta_institution,
          objectives = input$meta_objectives,
          assessment_desc = input$meta_assessment,
          n_examinees = if (!is.null(state$data)) nrow(state$data) else NA_integer_,
          n_items = if (!is.null(state$data)) ncol(state$data) else NA_integer_,
          n_attributes = if (!is.null(state$Q)) ncol(state$Q) else NA_integer_,
          description = input$meta_desc
        )
        pcds_serialize_project(state, file_path = file, metadata = meta)
      }
    )

    # Local Backup Snapshot
    observeEvent(input$create_backup_btn, {
      meta <- pcds_create_project_metadata(
        title = input$meta_title,
        researcher = input$meta_researcher,
        institution = input$meta_institution,
        objectives = input$meta_objectives,
        description = input$meta_desc
      )
      tmp_file <- file.path(tempdir(), paste0("pcds_backup_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".pcds"))
      pcds_serialize_project(state, file_path = tmp_file, metadata = meta)
      pcds_create_backup(tmp_file)
      showNotification(paste("Snapshot backup successfully created:", basename(tmp_file)), type = "message")
    })

    # Upload & Verification of .pcds Archive
    uploaded_archive_res <- reactiveVal(NULL)

    observeEvent(input$upload_project_pcds, {
      req(input$upload_project_pcds)
      res <- pcds_load_project(input$upload_project_pcds$datapath)
      uploaded_archive_res(res)
      if (isTRUE(res$valid)) {
        updateActionButton(session, "confirm_restore_btn", disabled = FALSE)
      } else {
        updateActionButton(session, "confirm_restore_btn", disabled = TRUE)
      }
    })

    output$upload_verification_ui <- renderUI({
      res <- uploaded_archive_res()
      if (is.null(res)) return(p(class = "text-muted small", "Awaiting project archive selection."))

      if (isTRUE(res$valid)) {
        p_obj <- res$project
        tagList(
          div(class = "alert alert-success py-2 px-3 small mt-2",
            icon("circle-check"),
            strong(" Integrity Verified: "),
            "Cryptographic SHA-256 signature matches payload."
          ),
          div(class = "p-2 rounded bg-light border small",
            strong("Archived Project: "), p_obj$metadata$project_title, br(),
            strong("Researcher: "), p_obj$metadata$researcher_name, " (", p_obj$metadata$institution, ")", br(),
            strong("Data Dimensions: "), sprintf("%d Examinees \u00D7 %d Items", p_obj$metadata$n_examinees, p_obj$metadata$n_items), br(),
            strong("Attributes: "), sprintf("%d Latent Attributes", p_obj$metadata$n_attributes), br(),
            strong("Calibrated Model: "), p_obj$estimation_state$fit_model %||% "None", br(),
            strong("Archive Created: "), p_obj$metadata$last_modified
          ),
          if (!is.null(res$version_warning)) {
            div(class = "alert alert-warning py-1 px-2 small mt-2", res$version_warning)
          }
        )
      } else {
        div(class = "alert alert-danger py-2 px-3 small mt-2",
          icon("triangle-exclamation"),
          strong(" Validation Failure: "), res$message
        )
      }
    })

    # Confirm Session State Restoration
    observeEvent(input$confirm_restore_btn, {
      res <- uploaded_archive_res()
      req(res, res$valid)
      success <- pcds_restore_session_state(state, res$project)
      if (success) {
        # Update UI form fields
        meta <- res$project$metadata
        updateTextInput(session, "meta_title", value = meta$project_title %||% "Physics Diagnostic Project")
        updateTextInput(session, "meta_researcher", value = meta$researcher_name %||% "Lead Psychometrician")
        updateTextInput(session, "meta_institution", value = meta$institution %||% "Research Lab")
        updateTextAreaInput(session, "meta_objectives", value = meta$researcher_objectives %||% "")
        updateTextAreaInput(session, "meta_assessment", value = meta$assessment_description %||% "")
        updateTextAreaInput(session, "meta_desc", value = meta$project_description %||% "")

        showNotification("Research workspace successfully restored from .pcds archive!", type = "message", duration = 5)
      } else {
        showNotification("Failed to restore session state from archive.", type = "error")
      }
    })

    # Dataset Replacement & Invalidation Checker
    replace_check_res <- reactiveVal(NULL)
    new_data_raw <- reactiveVal(NULL)

    observeEvent(input$replace_data_file, {
      req(input$replace_data_file)
      df <- tryCatch(read.csv(input$replace_data_file$datapath, check.names = FALSE), error = function(e) NULL)
      new_data_raw(df)
      if (!is.null(df)) {
        chk <- pcds_check_dataset_invalidation(state$data, df, state$Q)
        replace_check_res(chk)
        updateActionButton(session, "confirm_replace_btn", disabled = FALSE)
      } else {
        replace_check_res(list(compatible = FALSE, message = "Could not parse replacement CSV file."))
        updateActionButton(session, "confirm_replace_btn", disabled = TRUE)
      }
    })

    output$replace_check_ui <- renderUI({
      chk <- replace_check_res()
      if (is.null(chk)) return(p(class = "text-muted small", "Awaiting file upload."))

      alert_cls <- if (isTRUE(chk$invalidation_required)) "alert-warning" else "alert-success"
      tagList(
        div(class = paste("alert py-2 px-3 small mt-2", alert_cls),
          icon("triangle-exclamation"),
          strong(" Dependency Evaluation: "), chk$message
        ),
        div(class = "p-2 rounded bg-light border small",
          strong("Action Required: "), chk$recommended_action %||% "Dataset can be applied safely."
        )
      )
    })

    # Confirm Dataset Replacement & Invalidation
    observeEvent(input$confirm_replace_btn, {
      df <- new_data_raw()
      req(df)
      chk <- replace_check_res()

      # Archive old dataset version in history
      if (!is.null(state$data)) {
        if (is.null(state$dataset_versions)) state$dataset_versions <- list()
        state$dataset_versions[[length(state$dataset_versions) + 1]] <- list(
          timestamp = Sys.time(),
          data_name = state$data_name %||% "previous_data.csv",
          n_examinees = nrow(state$data),
          n_items = ncol(state$data),
          checksum = pcds_compute_checksum(state$data)
        )
      }

      # Replace active dataset
      state$data <- df
      state$data_name <- input$replace_data_file$name
      state$data_valid <- TRUE

      # Invalidation: Reset downstream calibrations to prevent silent incompatibility
      if (isTRUE(chk$invalidation_required)) {
        state$fit <- NULL
        state$fit_model <- NULL
        state$fit_message <- "Dataset replaced. Model recalibration required."
        state$models <- list()
        if (isTRUE(chk$q_rebuild_required)) {
          state$Q <- NULL
          state$q_valid <- FALSE
          state$q_validated <- FALSE
        }
      }

      # Log to audit trail
      if (is.null(state$audit_log)) state$audit_log <- list()
      state$audit_log[[length(state$audit_log) + 1]] <- list(
        timestamp = Sys.time(),
        action = paste("Dataset replaced with:", input$replace_data_file$name, "| Invalidation applied:", isTRUE(chk$invalidation_required)),
        user = input$meta_researcher %||% "User"
      )

      showNotification("Dataset successfully updated and downstream dependencies invalidated.", type = "warning", duration = 6)
    })

    # Dataset History Table
    output$dataset_history_table <- renderDT({
      hist <- state$dataset_versions %||% list()
      if (length(hist) == 0) {
        active_df <- if (!is.null(state$data)) {
          data.frame(
            Timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            Dataset_Name = state$data_name %||% "active_data.csv",
            Dimensions = sprintf("%d \u00D7 %d", nrow(state$data), ncol(state$data)),
            SHA256_Signature = substr(pcds_compute_checksum(state$data), 1, 12),
            stringsAsFactors = FALSE
          )
        } else {
          data.frame(Message = "No dataset imported.")
        }
        return(datatable(active_df, rownames = FALSE, options = list(dom = "t")))
      }

      df <- do.call(rbind, lapply(hist, function(h) {
        data.frame(
          Timestamp = format(h$timestamp, "%Y-%m-%d %H:%M:%S"),
          Dataset_Name = h$data_name,
          Dimensions = sprintf("%d \u00D7 %d", h$n_examinees, h$n_items),
          SHA256_Signature = substr(h$checksum, 1, 12),
          stringsAsFactors = FALSE
        )
      }))
      datatable(df, rownames = FALSE, options = list(dom = "tp", pageLength = 5))
    })
  })
}
