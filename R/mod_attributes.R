# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Cognitive Attribute Specification Module -- Research Edition
# ==========================================================================

attributes_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="page-intro",
      div(class="eyebrow","WORKFLOW 02"),
      h2("Cognitive attribute specification"),
      p("Define the cognitive constructs, latent skills, or sub-competencies required for item mastery.")
    ),
    fluidRow(
      column(4,
        pcds_card("Attribute specification editor", subtitle="Add or modify latent cognitive construct", icon_name="sliders",
          textInput(ns("code"), "Attribute identifier code", placeholder="e.g., A1"),
          textInput(ns("name"), "Substantive construct name", placeholder="e.g., Force & Acceleration"),
          textAreaInput(ns("definition"), "Operational definition & mastery criteria", rows=4,
                        placeholder="Detailed substantive description of the cognitive process or skill requirement."),
          div(class="d-flex gap-2 mt-3",
            actionButton(ns("add"), tagList(icon("plus"), "Add attribute"), class="btn btn-primary flex-grow-1"),
            actionButton(ns("update"), tagList(icon("pen-to-square"), "Update selected"), class="btn btn-outline-primary flex-grow-1")
          ),
          hr(class="my-3"),
          div(class="d-flex gap-2",
            downloadButton(ns("download_attr"), tagList(icon("file-arrow-down"), "Export register"), class="btn btn-outline-secondary btn-sm flex-grow-1"),
            actionButton(ns("clear_form"), tagList(icon("eraser"), "Clear form"), class="btn btn-outline-secondary btn-sm flex-grow-1")
          )
        ),
        pcds_notice("info","Theoretical grounding",
          "Cognitive attributes must be grounded in cognitive task analysis, curriculum benchmarks, and expert consensus panels before Q-matrix construction.")
      ),
      column(8,
        pcds_card("Cognitive attribute register", subtitle="Active latent attribute definitions", icon_name="network-wired",
          DTOutput(ns("table")),
          div(class="action-row d-flex justify-content-between align-items-center mt-3 pt-2 border-top",
            span(class="text-muted small", "Select a row to populate the editor for in-place editing or deletion."),
            actionButton(ns("remove"), tagList(icon("trash-can"), "Remove selected attribute"), class="btn btn-outline-danger btn-sm")
          )
        )
      )
    )
  )
}

attributes_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {
    output$table <- renderDT({
      datatable(state$attributes, selection="single",
        options=list(dom="tip", pageLength=8), rownames=FALSE)
    })

    # When a row is selected in the DT table, populate form fields for in-place editing
    observeEvent(input$table_rows_selected, {
      sel <- input$table_rows_selected
      if (length(sel) == 1 && nrow(state$attributes) >= sel) {
        row_data <- state$attributes[sel, ]
        updateTextInput(session, "code", value = row_data$code)
        updateTextInput(session, "name", value = row_data$name)
        updateTextAreaInput(session, "definition", value = row_data$definition)
      }
    })

    observeEvent(input$clear_form, {
      updateTextInput(session, "code", value = "")
      updateTextInput(session, "name", value = "")
      updateTextAreaInput(session, "definition", value = "")
    })

    observeEvent(input$add, {
      req(nzchar(trimws(input$code)), nzchar(trimws(input$name)))
      code_clean <- trimws(input$code)
      if (code_clean %in% state$attributes$code) {
        showNotification("Attribute code must be unique. To modify, select the attribute and click 'Update selected'.", type="error")
        return()
      }
      state$attributes <- rbind(state$attributes, data.frame(
        code=code_clean, name=trimws(input$name),
        definition=trimws(input$definition), stringsAsFactors=FALSE
      ))
      updateTextInput(session, "code", value="")
      updateTextInput(session, "name", value="")
      updateTextAreaInput(session, "definition", value="")
      state$Q <- NULL
      state$q_valid <- FALSE
      state$q_validated <- FALSE
      showNotification(paste("Attribute", code_clean, "added to register."), type="message")
    })

    observeEvent(input$update, {
      sel <- input$table_rows_selected
      if (length(sel) == 0) {
        showNotification("Select an attribute from the register table to update.", type="warning")
        return()
      }
      req(nzchar(trimws(input$code)), nzchar(trimws(input$name)))
      code_clean <- trimws(input$code)
      old_code <- state$attributes$code[sel]

      # Check uniqueness if code was changed
      if (code_clean != old_code && code_clean %in% state$attributes$code) {
        showNotification("Attribute code must be unique.", type="error")
        return()
      }

      state$attributes[sel, "code"] <- code_clean
      state$attributes[sel, "name"] <- trimws(input$name)
      state$attributes[sel, "definition"] <- trimws(input$definition)

      # If Q exists, update column names without wiping matrix
      if (!is.null(state$Q) && ncol(state$Q) == nrow(state$attributes)) {
        colnames(state$Q) <- state$attributes$code
      }

      showNotification(paste("Attribute", code_clean, "updated successfully."), type="message")
    })

    observeEvent(input$remove, {
      sel <- input$table_rows_selected
      if (length(sel)) {
        removed_code <- state$attributes$code[sel]
        state$attributes <- state$attributes[-sel,,drop=FALSE]
        state$Q <- NULL
        state$q_valid <- FALSE
        state$q_validated <- FALSE
        updateTextInput(session, "code", value="")
        updateTextInput(session, "name", value="")
        updateTextAreaInput(session, "definition", value="")
        showNotification(paste("Attribute", removed_code, "removed from register."), type="message")
      }
    })

    output$download_attr <- downloadHandler(
      filename = function() "pcds_attribute_register.csv",
      content = function(file) {
        tab <- if (nrow(state$attributes) > 0) state$attributes else data.frame(code=character(), name=character(), definition=character())
        write.csv(tab, file, row.names=FALSE)
      }
    )
  })
}
