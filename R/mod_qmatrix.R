# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Q-Matrix Development, Heatmap & Versioning Module -- Research Edition v2.0.0
# ==========================================================================

qmatrix_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "page-intro",
      div(class = "eyebrow", "WORKFLOW 03"),
      h2("Q-Matrix Development, Interactive Heatmap & Versioning"),
      p("Construct the item-by-attribute incidence mapping, inspect the visual incidence heatmap, import empirical Q-matrices, and document expert panel review versions.")
    ),
    navset_card_tab(
      id = ns("q_tabs"),
      # TAB 1: Specification & Interactive Editor
      nav_panel(
        title = tagList(icon("table-cells"), "Interactive Editor & Import"),
        fluidRow(
          column(4,
            pcds_card("Matrix Initialization & File Import", subtitle = "Construct, import, or export incidence matrix", icon_name = "sliders",
              actionButton(ns("generate"), tagList(icon("table-cells-large"), "Generate blank Q-matrix"), class = "btn btn-primary w-100 mb-2"),
              fileInput(ns("import_file"), "Or upload expert Q-matrix (.csv, .xlsx)", accept = c(".csv", ".xlsx", ".xls")),
              downloadButton(ns("download"), tagList(icon("file-arrow-down"), "Export current Q-matrix (CSV)"), class = "btn btn-outline-primary w-100")
            ),
            pcds_notice("warning", "Substantive Validity Requirement",
              "Q-matrix specifications represent theoretical hypotheses about item cognition. They must be grounded in cognitive task analysis and confirmed through independent expert rater consensus.")
          ),
          column(8,
            pcds_card("Incidence Specification Matrix", subtitle = "Cell values: 1 = attribute required for success; 0 = not required", icon_name = "table-cells",
              div(class = "d-flex justify-content-between align-items-center mb-2",
                radioButtons(ns("view_mode"), NULL,
                  choices = c("Interactive Data Table" = "table", "Visual Incidence Heatmap" = "heatmap"),
                  selected = "table", inline = TRUE),
                actionButton(ns("save"), tagList(icon("floppy-disk"), "Commit & Validate Q-Matrix"), class = "btn btn-primary btn-sm")
              ),
              uiOutput(ns("matrix_display_ui"))
            )
          )
        )
      ),
      # TAB 2: Visual Q-Matrix Heatmap Studio
      nav_panel(
        title = tagList(icon("braille"), "Visual Heatmap Studio"),
        pcds_card("Item-by-Attribute Incidence Heatmap", subtitle = "High-contrast visual representation of cognitive demand across assessment items", icon_name = "braille",
          div(class = "d-flex justify-content-between align-items-center mb-3",
            p(class = "text-muted small mb-0", "Deep navy indicates required attribute links (1); light gray indicates unmeasured links (0). Hover over any cell to inspect substantive details."),
            span(class = "badge bg-light text-secondary border", "SVG Vector Graphics")
          ),
          uiOutput(ns("heatmap_studio_ui"))
        )
      ),
      # TAB 3: Versioning & Expert Review
      nav_panel(
        title = tagList(icon("clock-rotate-left"), "Versioning & Expert Review"),
        fluidRow(
          column(5,
            pcds_card("Save Version Snapshot", subtitle = "Record expert panel consensus or pilot revisions", icon_name="camera",
              textInput(ns("version_label"), "Version Tag / Identifier", placeholder="e.g., v1.0 Initial Consensus"),
              numericInput(ns("agreement_pct"), "Expert Panel Agreement (%)", value = 90, min = 0, max = 100, step = 1),
              textAreaInput(ns("review_notes"), "Expert Review & Substantive Justification Notes", rows = 4,
                            placeholder="Document cognitive lab findings, raters consensus decisions, or rationale for specific item-attribute links."),
              actionButton(ns("save_version"), tagList(icon("floppy-disk"), "Commit Version Snapshot"), class="btn btn-primary w-100")
            ),
            pcds_card("Restore Saved Version", subtitle = "Rollback or switch Q-matrix specification", icon_name="rotate-left",
              uiOutput(ns("version_select_ui")),
              actionButton(ns("load_version"), tagList(icon("arrow-up-from-bracket"), "Load Selected Version"), class="btn btn-outline-primary w-100")
            )
          ),
          column(7,
            pcds_card("Q-Matrix Version Audit Trail", subtitle = "Documented history of all expert review iterations", icon_name="list-check",
              DTOutput(ns("version_history_table")),
              div(class = "mt-3 pt-2 border-top d-flex justify-content-end",
                downloadButton(ns("download_versions"), tagList(icon("file-arrow-down"), "Export Version Audit Trail (CSV)"), class = "btn btn-outline-primary btn-sm")
              )
            ),
            pcds_card("Version Diff & Comparison Inspector", subtitle = "Compare changes between any two Q-matrix versions", icon_name="code-compare",
              fluidRow(
                column(6, uiOutput(ns("diff_base_select_ui"))),
                column(6, uiOutput(ns("diff_target_select_ui")))
              ),
              uiOutput(ns("diff_summary_ui")),
              uiOutput(ns("diff_heatmap_ui")),
              DTOutput(ns("diff_table"))
            )
          )
        )
      )
    )
  )
}

qmatrix_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {
    q_rv <- reactiveVal(NULL)

    # Sync with global state
    observeEvent(state$Q, {
      q_rv(state$Q)
    }, ignoreNULL = FALSE)

    # 1. Blank matrix generator
    observeEvent(input$generate, {
      req(state$data)
      if (nrow(state$attributes) < 1) {
        showNotification("Define at least one cognitive attribute first in Attribute Specification.", type="error")
        return()
      }
      Q <- matrix(0L, nrow = ncol(state$data), ncol = nrow(state$attributes),
                  dimnames = list(names(state$data), state$attributes$code))
      q_rv(Q)
      state$Q <- Q
      state$q_valid <- FALSE
      state$q_validated <- FALSE
      state$fit <- NULL
      showNotification("Blank Q-matrix initialized. Assign attribute values (0 or 1).", type="message")
    })

    # 2. Import Q-matrix from CSV/Excel
    observeEvent(input$import_file, {
      req(input$import_file)
      ext <- tools::file_ext(input$import_file$name) |> tolower()
      tryCatch({
        raw_q <- read_pcds_file(input$import_file$datapath, ext)
        if (is.character(raw_q[[1]]) || is.factor(raw_q[[1]])) {
          rownames(raw_q) <- raw_q[[1]]
          raw_q <- raw_q[, -1, drop = FALSE]
        }
        mat_q <- as.matrix(raw_q)
        storage.mode(mat_q) <- "integer"

        if (any(!mat_q %in% c(0, 1))) {
          showNotification("Imported Q-matrix contains non-binary entries. Values must be 0 or 1.", type = "error")
          return()
        }

        # Check dimension compatibility if data is loaded
        if (!is.null(state$data) && nrow(mat_q) != ncol(state$data)) {
          showNotification(sprintf("Row count (%d) does not match item count (%d) in response data.", nrow(mat_q), ncol(state$data)), type = "warning", duration = 8)
        }

        q_rv(mat_q)
        state$Q <- mat_q
        state$q_valid <- FALSE
        state$q_validated <- FALSE
        state$fit <- NULL
        showNotification(paste("Q-matrix successfully imported from", input$import_file$name), type = "message")
      }, error = function(e) {
        showNotification(paste("Import failed:", conditionMessage(e)), type = "error", duration = 8)
      })
    })

    # Display UI (Table vs Heatmap)
    output$matrix_display_ui <- renderUI({
      Q <- q_rv()
      if (is.null(Q)) {
        return(div(class = "text-muted p-4 text-center border rounded bg-light", "Initialize a blank Q-matrix or upload an existing file to begin editing."))
      }
      if (input$view_mode == "heatmap") {
        tagList(
          div(class = "overflow-auto border rounded p-2 bg-white",
            HTML(pcds_render_qmatrix_heatmap_svg(Q, rownames(Q), colnames(Q)))
          )
        )
      } else {
        tagList(
          p(class = "help-text mb-2", "Double-click any cell to toggle or modify binary incidence values (0 or 1)."),
          DTOutput(session$ns("qtable"))
        )
      }
    })

    output$qtable <- renderDT({
      req(q_rv())
      datatable(as.data.frame(q_rv(), check.names = FALSE),
        editable = TRUE, rownames = TRUE,
        options = list(dom = "tip", scrollX = TRUE, pageLength = 12))
    }, server = TRUE)

    observeEvent(input$qtable_cell_edit, {
      info <- input$qtable_cell_edit
      Q <- q_rv()
      val <- suppressWarnings(as.numeric(info$value))
      if (is.na(val) || length(val) != 1 || !val %in% c(0, 1)) {
        showNotification("Only binary values 0 and 1 are permitted in the Q-matrix.", type = "error")
        return()
      }
      if (info$row < 1 || info$row > nrow(Q) || info$col < 1 || info$col > ncol(Q)) return()
      Q[info$row, info$col] <- as.integer(val)
      q_rv(Q)
      state$Q <- Q
      state$q_valid <- FALSE
      state$q_validated <- FALSE
      state$fit <- NULL
    })

    observeEvent(input$save, {
      req(q_rv())
      Q <- q_rv()
      item_names <- if (!is.null(state$data)) names(state$data) else rownames(Q)
      attr_names <- if (nrow(state$attributes) > 0) state$attributes$code else colnames(Q)
      result <- validate_qmatrix(Q, item_names = item_names, attribute_names = attr_names)
      state$Q <- Q
      state$q_valid <- result$ok
      state$q_validated <- FALSE
      showNotification(result$message, type = if (result$ok) "message" else "error", duration = 8)
    })

    # Dedicated Heatmap Studio View
    output$heatmap_studio_ui <- renderUI({
      Q <- state$Q %||% q_rv()
      if (is.null(Q)) {
        return(div(class = "text-muted p-4 text-center border rounded bg-light", "Initialize Q-matrix to render the incidence heatmap."))
      }
      div(class = "overflow-auto border rounded p-3 bg-white shadow-sm text-center",
        HTML(pcds_render_qmatrix_heatmap_svg(Q, rownames(Q), colnames(Q)))
      )
    })

    # VERSIONING & AUDIT TRAIL
    observeEvent(input$save_version, {
      req(q_rv())
      lbl <- trimws(input$version_label %||% "")
      vers <- state$q_versions %||% list()
      if (!nzchar(lbl)) lbl <- paste0("v", length(vers) + 1, ".0")

      new_ver <- list(
        label = lbl,
        timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        agreement = paste0(input$agreement_pct %||% 90, "%"),
        notes = trimws(input$review_notes %||% "No review notes documented."),
        Q = q_rv()
      )

      vers[[lbl]] <- new_ver
      state$q_versions <- vers

      updateTextInput(session, "version_label", value = "")
      updateTextAreaInput(session, "review_notes", value = "")
      showNotification(paste("Version snapshot '", lbl, "' documented in audit history."), type = "message")
    })

    output$version_select_ui <- renderUI({
      vers <- state$q_versions %||% list()
      if (length(vers) == 0) return(p(class = "text-muted small", "No saved versions in audit history."))
      selectInput(session$ns("selected_version"), "Select Version to Restore", choices = names(vers))
    })

    observeEvent(input$load_version, {
      req(input$selected_version)
      vers <- state$q_versions %||% list()
      target <- vers[[input$selected_version]]
      if (!is.null(target)) {
        q_rv(target$Q)
        state$Q <- target$Q
        state$q_valid <- FALSE
        state$q_validated <- FALSE
        state$fit <- NULL
        showNotification(paste("Restored Q-matrix version '", target$label, "'."), type = "message")
      }
    })

    output$version_history_table <- renderDT({
      vers <- state$q_versions %||% list()
      if (length(vers) == 0) {
        return(datatable(data.frame(Message = "No version snapshots documented yet."), options = list(dom = "t")))
      }
      hist_df <- data.frame(
        Version = vapply(vers, function(v) v$label, character(1)),
        Timestamp = vapply(vers, function(v) v$timestamp, character(1)),
        Agreement = vapply(vers, function(v) v$agreement, character(1)),
        Review_Notes = vapply(vers, function(v) v$notes, character(1)),
        stringsAsFactors = FALSE
      )
      datatable(hist_df, rownames = FALSE, options = list(dom = "t", pageLength = 6))
    })

    # Version Diff Inspector Controls
    output$diff_base_select_ui <- renderUI({
      vers <- state$q_versions %||% list()
      choices <- c("Active Q-Matrix" = "current", names(vers))
      selectInput(session$ns("diff_base"), "Baseline Specification (A)", choices = choices, selected = choices[1])
    })

    output$diff_target_select_ui <- renderUI({
      vers <- state$q_versions %||% list()
      choices <- c("Active Q-Matrix" = "current", names(vers))
      selected_val <- if (length(choices) > 1) choices[2] else choices[1]
      selectInput(session$ns("diff_target"), "Target Specification (B)", choices = choices, selected = selected_val)
    })

    diff_data <- reactive({
      req(input$diff_base, input$diff_target)
      vers <- state$q_versions %||% list()
      get_q <- function(id) {
        if (id == "current") return(state$Q %||% q_rv())
        vers[[id]]$Q
      }
      q_a <- get_q(input$diff_base)
      q_b <- get_q(input$diff_target)
      if (is.null(q_a) || is.null(q_b)) return(NULL)
      pcds_qmatrix_diff(q_a, q_b)
    })

    output$diff_summary_ui <- renderUI({
      d <- diff_data()
      if (is.null(d)) return(p(class = "text-muted small", "Select two valid versions to inspect differences."))
      tagList(
        div(class = "row my-2",
          column(4, div(class = "metric-card", div(class = "metric-label", "Concordance Rate"), div(class = "metric-value", d$concordance_pct))),
          column(4, div(class = "metric-card", div(class = "metric-label", "Modified Items"), div(class = "metric-value", d$n_discrepancies))),
          column(4, div(class = "metric-card", div(class = "metric-label", "Additions / Removals"), div(class = "metric-value metric-text", sprintf("+%d / -%d", d$n_added, d$n_removed))))
        )
      )
    })

    output$diff_heatmap_ui <- renderUI({
      d <- diff_data()
      if (is.null(d)) return(NULL)
      vers <- state$q_versions %||% list()
      q_b <- if (input$diff_target == "current") (state$Q %||% q_rv()) else vers[[input$diff_target]]$Q
      div(class = "overflow-auto border rounded p-2 bg-white my-2",
        HTML(pcds_render_qmatrix_heatmap_svg(q_b, rownames(q_b), colnames(q_b), diff_matrix = d$diff_matrix))
      )
    })

    output$diff_table <- renderDT({
      d <- diff_data()
      if (is.null(d)) return(datatable(data.frame(Message = "Select two specifications to view diff table."), options = list(dom = "t")))
      datatable(d$discrepancy_table, rownames = FALSE, options = list(dom = "t", pageLength = 6, scrollX = TRUE))
    })

    # Downloads
    output$download <- downloadHandler(
      filename = function() "pcds_qmatrix.csv",
      content = function(file) {
        req(q_rv())
        write.csv(q_rv(), file, row.names = TRUE)
      }
    )

    output$download_versions <- downloadHandler(
      filename = function() "pcds_qmatrix_version_audit.csv",
      content = function(file) {
        vers <- state$q_versions %||% list()
        if (length(vers) == 0) {
          write.csv(data.frame(Message = "No versions saved."), file, row.names = FALSE)
          return()
        }
        hist_df <- data.frame(
          Version = vapply(vers, function(v) v$label, character(1)),
          Timestamp = vapply(vers, function(v) v$timestamp, character(1)),
          Agreement = vapply(vers, function(v) v$agreement, character(1)),
          Review_Notes = vapply(vers, function(v) v$notes, character(1)),
          stringsAsFactors = FALSE
        )
        write.csv(hist_df, file, row.names = FALSE)
      }
    )
  })
}
