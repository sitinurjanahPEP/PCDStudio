# Typeset equations with MathJax instead of presenting them as code text.
pcds_math <- function(tex) {
  div(class = "pcds-math-render", HTML(paste0("\\[", tex, "\\]")))
}

# PCDS Interactive Learning Center -- landing page (Phase 1)
# Static, lightweight learning hub. No project state, estimation, or persistence.

learning_center_ui <- function(id) {
  ns <- NS(id)

  div(class = "pcds-learning",
    # Hero
    tags$section(id = "learning-home", class = "pcds-learning-hero",
      div(class = "pcds-learning-hero-copy",
        div(class = "pcds-learning-eyebrow", icon("graduation-cap"), " INTERACTIVE LEARNING CENTER"),
        h1("Explore the Science of", span("Cognitive Diagnosis")),
        p(class = "pcds-learning-lead",
          "A comprehensive learning environment for understanding cognitive diagnostic assessment and using Physics Cognitive Diagnostic Studio with confidence."),
        div(class = "pcds-learning-actions",
          tags$a(href = "#learning-pathways", class = "pcds-learning-btn pcds-learning-btn-primary", "Start Learning", icon("arrow-right")),
          tags$a(href = "#learning-journey", class = "pcds-learning-btn pcds-learning-btn-secondary", "Explore the Journey", icon("route"))
        ),
        div(class = "pcds-learning-meta",
          span(icon("book-open"), " Comprehensive academic guide"),
          span(icon("play-circle"), " Animated concept simulations"),
          span(icon("compass"), " Free exploration")
        )
      ),
      div(class = "pcds-learning-hero-visual", `aria-hidden` = "true",
        div(class = "pcds-learning-orbit orbit-one"),
        div(class = "pcds-learning-orbit orbit-two"),
        div(class = "pcds-learning-orbit orbit-three"),
        div(class = "pcds-learning-core", icon("brain")),
        div(class = "pcds-learning-node node-a", "ITEMS"),
        div(class = "pcds-learning-node node-b", "ATTRIBUTES"),
        div(class = "pcds-learning-node node-c", "MODELS"),
        div(class = "pcds-learning-node node-d", "EVIDENCE")
      )
    ),

    # Pathways
    tags$section(id = "learning-pathways", class = "pcds-learning-section",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "CHOOSE YOUR STARTING POINT"),
        h2("Explore learning pathways"),
        p("Move freely between topics. Each pathway combines conceptual explanations, practical guidance, and visual learning resources.")
      ),
      div(class = "pcds-learning-path-grid",
        div(class = "pcds-learning-path-card path-blue",
          div(class = "pcds-learning-card-icon", icon("rocket")),
          div(class = "pcds-learning-card-number", "PATHWAY 01"),
          h3("Getting Started"),
          p("Become familiar with the PCDS workspace, project structure, response data, and preparation for analysis."),
          tags$a(href = "#learning-journey", "Explore pathway", icon("arrow-right"))
        ),
        div(class = "pcds-learning-path-card path-violet",
          div(class = "pcds-learning-card-icon", icon("brain")),
          div(class = "pcds-learning-card-number", "PATHWAY 02"),
          h3("CDM Fundamentals"),
          p("Understand cognitive attributes, attribute mastery, latent profiles, and the foundations of diagnostic classification."),
          tags$a(href = "#learning-models", "Explore pathway", icon("arrow-right"))
        ),
        div(class = "pcds-learning-path-card path-cyan",
          div(class = "pcds-learning-card-icon", icon("project-diagram")),
          div(class = "pcds-learning-card-number", "PATHWAY 03"),
          h3("Analysis Workflow"),
          p("Follow the relationship between data preparation, Q-matrix development, model estimation, and evaluation."),
          tags$a(href = "#learning-journey", "Explore pathway", icon("arrow-right"))
        ),
        div(class = "pcds-learning-path-card path-mint",
          div(class = "pcds-learning-card-icon", icon("chart-line")),
          div(class = "pcds-learning-card-number", "PATHWAY 04"),
          h3("Results Interpretation"),
          p("Learn how to read model evidence, diagnostic classifications, attribute mastery, and research outputs."),
          tags$a(href = "#learning-resources", "Explore pathway", icon("arrow-right"))
        )
      )
    ),

    # Journey
    tags$section(id = "learning-journey", class = "pcds-learning-section pcds-learning-journey-section",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "FROM DATA TO DIAGNOSTIC EVIDENCE"),
        h2("The cognitive diagnosis journey"),
        p("A high-level view of how the main stages connect. This is a conceptual learning map, not a claim that every stage is a separate application menu.")
      ),
      div(class = "pcds-learning-journey",
        div(class = "pcds-learning-journey-step",
          div(class = "pcds-learning-step-icon", icon("table")), span("01"), h3("Response Data"), p("Examinee responses and item-level information.")),
        div(class = "pcds-learning-journey-connector", icon("arrow-right")),
        div(class = "pcds-learning-journey-step",
          div(class = "pcds-learning-step-icon", icon("sitemap")), span("02"), h3("Attributes & Q-Matrix"), p("Define cognitive attributes and item\u2013attribute relationships.")),
        div(class = "pcds-learning-journey-connector", icon("arrow-right")),
        div(class = "pcds-learning-journey-step",
          div(class = "pcds-learning-step-icon", icon("brain")), span("03"), h3("CDM Estimation"), p("Specify and estimate a cognitive diagnostic model.")),
        div(class = "pcds-learning-journey-connector", icon("arrow-right")),
        div(class = "pcds-learning-journey-step",
          div(class = "pcds-learning-step-icon", icon("chart-line")), span("04"), h3("Diagnostic Evidence"), p("Evaluate model evidence and interpret diagnostic results."))
      )
    ),

    # Model overview
    tags$section(id = "learning-models", class = "pcds-learning-section",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "MODEL EXPLORER"),
        h2("Six perspectives on cognitive diagnosis"),
        p("PCDS provides access to six CDM model families. Their assumptions and parameterizations are not interchangeable; detailed explanations and simulations will be introduced in the next learning-center phase.")
      ),
      div(class = "pcds-learning-model-grid",
        lapply(list(
          c("DINA", "Deterministic Input, Noisy \u2018And\u2019 Gate"),
          c("DINO", "Deterministic Input, Noisy \u2018Or\u2019 Gate"),
          c("G-DINA", "Generalized DINA Model"),
          c("A-CDM", "Additive Cognitive Diagnosis Model"),
          c("LLM", "Linear Logistic Model"),
          c("LCDM", "Log-Linear Cognitive Diagnosis Model")
        ), function(x) div(class = "pcds-learning-model-card", span(class = "pcds-learning-model-mark", "CDM"),
          h3(x[[1]]), p(x[[2]])))
      )
    ),

    # Featured simulations placeholder / learning previews
    tags$section(id = "learning-simulations", class = "pcds-learning-section pcds-learning-simulation-section",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "VISUAL LEARNING"),
        h2("See the concepts in motion"),
        p("Interactive simulations explain key ideas step by step. The illustrations use clearly labelled teaching examples and do not modify your research project.")
      ),
      div(class = "pcds-learning-simulation-grid",
        div(class = "pcds-learning-simulation-card",
          div(class = "pcds-learning-simulation-art simulation-matrix", icon("table"), span("0 1 1 0 1 0")),
          div(class = "pcds-learning-simulation-copy", span("SIMULATION 01"), h3("Response Data Structure"), p("Explore how examinee responses are organized into an item-response matrix."), tags$a(href = "#learning-response-matrix", class = "pcds-learning-btn pcds-learning-btn-secondary pcds-learning-sim-link", "Try simulation", icon("arrow-right")))),
        div(class = "pcds-learning-simulation-card",
          div(class = "pcds-learning-simulation-art simulation-qmatrix", icon("sitemap"), span("ITEM  \u2192  ATTRIBUTE")),
          div(class = "pcds-learning-simulation-copy", span("SIMULATION 02"), h3("Q-Matrix Construction"), p("Visualize how test items are mapped to the cognitive attributes they require."), tags$a(href = "#learning-qmatrix", class = "pcds-learning-btn pcds-learning-btn-secondary pcds-learning-sim-link", "Try simulation", icon("arrow-right")))),
        div(class = "pcds-learning-simulation-card",
          div(class = "pcds-learning-simulation-art simulation-model", icon("brain"), span("DINA \u00B7 DINO \u00B7 G-DINA")),
          div(class = "pcds-learning-simulation-copy", span("SIMULATION 03"), h3("CDM Model Mechanisms"), p("Compare the conceptual logic behind different cognitive diagnostic models."), tags$a(href = "#learning-model-mechanisms", class = "pcds-learning-btn pcds-learning-btn-secondary pcds-learning-sim-link", "Try simulation", icon("arrow-right")))),
        div(class = "pcds-learning-simulation-card",
          div(class = "pcds-learning-simulation-art simulation-model", icon("calculator"), span("E-STEP \u00B7 M-STEP")),
          div(class = "pcds-learning-simulation-copy", span("SIMULATION 04"), h3("CDM Parameter Estimation"), p("Explore latent-class posteriors, parameter updates, and convergence monitoring."), tags$a(href = "#learning-estimation", class = "pcds-learning-btn pcds-learning-btn-secondary pcds-learning-sim-link", "Try simulation", icon("arrow-right")))),
        div(class = "pcds-learning-simulation-card",
          div(class = "pcds-learning-simulation-art simulation-model", icon("chart-line"), span("FIT \u00B7 LRT \u00B7 RESIDUALS")),
          div(class = "pcds-learning-simulation-copy", span("SIMULATION 05"), h3("CDM Model Evaluation"), p("Explore information criteria, nested model comparison, global fit, and item-level diagnostics."), tags$a(href = "#learning-evaluation", class = "pcds-learning-btn pcds-learning-btn-secondary pcds-learning-sim-link", "Try simulation", icon("arrow-right")))),
        div(class = "pcds-learning-simulation-card",
          div(class = "pcds-learning-simulation-art simulation-model", icon("user-check"), span("MAP \u00B7 MP \u00B7 ENTROPY")),
          div(class = "pcds-learning-simulation-copy", span("SIMULATION 06"), h3("Diagnostic Interpretation"), p("Interpret posterior profiles, attribute mastery probabilities, classification uncertainty, and group summaries."), tags$a(href = "#learning-diagnostics", class = "pcds-learning-btn pcds-learning-btn-secondary pcds-learning-sim-link", "Try simulation", icon("arrow-right"))))
      )
    ),

    # Interactive simulation 01 -- illustrative response matrix
    tags$section(id = "learning-response-matrix", class = "pcds-learning-section pcds-learning-interactive",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "INTERACTIVE SIMULATION 01 \u00B7 DATA STRUCTURE"),
        h2("Explore a response matrix"),
        p("Follow how responses from examinees are organized by test items. This is a small, fixed teaching example; it is not connected to your active PCDS project.")
      ),
      div(class = "pcds-learning-sim-layout",
        div(class = "pcds-learning-sim-main",
          div(class = "pcds-learning-sim-toolbar",
            span(class = "pcds-learning-sim-status", uiOutput(ns("matrix_step_label"), inline = TRUE)),
            div(class = "pcds-learning-sim-controls",
              actionButton(ns("matrix_play"), "Play", icon = icon("play"), class = "btn btn-primary btn-sm"),
              actionButton(ns("matrix_pause"), "Pause", icon = icon("pause"), class = "btn btn-outline-light btn-sm"),
              actionButton(ns("matrix_next"), "Next", icon = icon("step-forward"), class = "btn btn-outline-info btn-sm"),
              actionButton(ns("matrix_replay"), "Replay", icon = icon("rotate-left"), class = "btn btn-outline-light btn-sm")
            )
          ),
          uiOutput(ns("response_matrix")),
          div(class = "pcds-learning-sim-legend",
            span(span(class = "legend-dot legend-zero"), "Incorrect / not endorsed (0)"),
            span(span(class = "legend-dot legend-one"), "Correct / endorsed (1)"),
            span("Illustrative binary response data")
          )
        ),
        div(class = "pcds-learning-sim-explain",
          div(class = "pcds-learning-kicker", "WHAT TO NOTICE"),
          h3("Rows represent examinees"),
          p("Each row contains one person's responses across all items. The row is therefore an examinee-level response pattern."),
          div(class = "pcds-learning-explain-divider"),
          h3("Columns represent items"),
          p("Each column contains responses to one item across examinees. It allows item-level summaries and psychometric analyses."),
          div(class = "pcds-learning-explain-divider"),
          h3("Cells contain observed responses"),
          p("In this binary example, 1 denotes a correct response and 0 denotes an incorrect response. These codes describe observed responses, not directly observed attribute mastery."),
          div(class = "pcds-learning-caution", icon("info-circle"), span("A response matrix alone does not identify which cognitive attributes an item measures. That relationship is represented separately by the Q-matrix."))
        )
      )
    ),


    # Interactive simulation 02 -- illustrative Q-matrix
    tags$section(id = "learning-qmatrix", class = "pcds-learning-section pcds-learning-interactive",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "INTERACTIVE SIMULATION 02 \u00B7 ITEM\u2013ATTRIBUTE MAPPING"),
        h2("Build the logic of a Q-matrix"),
        p("Explore how items are linked to the cognitive attributes they are designed to require. This is a fixed teaching example, not an expert-validated Q-matrix.")
      ),
      div(class = "pcds-learning-sim-layout",
        div(class = "pcds-learning-sim-main",
          div(class = "pcds-learning-sim-toolbar",
            span(class = "pcds-learning-sim-status", uiOutput(ns("qmatrix_step_label"), inline = TRUE)),
            div(class = "pcds-learning-sim-controls",
              actionButton(ns("qmatrix_play"), "Play", icon = icon("play"), class = "btn btn-primary btn-sm"),
              actionButton(ns("qmatrix_pause"), "Pause", icon = icon("pause"), class = "btn btn-outline-light btn-sm"),
              actionButton(ns("qmatrix_next"), "Next", icon = icon("step-forward"), class = "btn btn-outline-info btn-sm"),
              actionButton(ns("qmatrix_replay"), "Replay", icon = icon("rotate-left"), class = "btn btn-outline-light btn-sm")
            )
          ),
          uiOutput(ns("qmatrix_table")),
          div(class = "pcds-learning-sim-legend",
            span(span(class = "legend-dot legend-one"), " Required attribute (1)"),
            span(span(class = "legend-dot legend-zero"), " Not mapped (0)"),
            span("Illustrative item\u2013attribute incidence matrix")
          )
        ),
        div(class = "pcds-learning-sim-explain",
          div(class = "pcds-learning-kicker", "WHAT TO NOTICE"),
          h3("Rows represent items"),
          p("Each row describes the attributes specified as necessary for one item. The row pattern is an item-level attribute requirement profile."),
          div(class = "pcds-learning-explain-divider"),
          h3("Columns represent attributes"),
          p("For this teaching example, A1 = force representation, A2 = Newtonian reasoning, and A3 = algebraic manipulation. A value of 1 indicates that the attribute is mapped to the item."),

          div(class = "pcds-learning-explain-divider"),
          h3("The mapping is a substantive hypothesis"),
          p("Q-matrix entries should be justified by content analysis, theory, expert judgment, and appropriate validation evidence. They are not discovered merely by looking at response scores."),
          div(class = "pcds-learning-caution", icon("info-circle"), span("A Q-matrix is an item-by-attribute specification. It is distinct from the examinee-by-item response matrix shown in Simulation 01."))
        )
      )
    ),

    # Interactive simulation 03 -- conceptual CDM model mechanisms
    tags$section(id = "learning-model-mechanisms", class = "pcds-learning-section pcds-learning-interactive",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "INTERACTIVE SIMULATION 03 \u00B7 MODEL MECHANISMS"),
        h2("Compare six CDM model mechanisms"),
        p("Move through six conceptual model families and inspect the type of attribute-pattern relationship each model represents. This is a qualitative teaching illustration, not a parameterized model or an estimation result.")
      ),
      div(class = "pcds-learning-sim-layout",
        div(class = "pcds-learning-sim-main",
          div(class = "pcds-learning-sim-toolbar",
            span(class = "pcds-learning-sim-status", uiOutput(ns("model_step_label"), inline = TRUE)),
            div(class = "pcds-learning-sim-controls",
              actionButton(ns("model_play"), "Play", icon = icon("play"), class = "btn btn-primary btn-sm"),
              actionButton(ns("model_pause"), "Pause", icon = icon("pause"), class = "btn btn-outline-light btn-sm"),
              actionButton(ns("model_next"), "Next", icon = icon("step-forward"), class = "btn btn-outline-info btn-sm"),
              actionButton(ns("model_replay"), "Replay", icon = icon("rotate-left"), class = "btn btn-outline-light btn-sm")
            )
          ),
          uiOutput(ns("model_mechanism_cards")),
          div(class = "pcds-learning-caution", icon("info-circle"),
            span("Model names alone do not determine which model is appropriate. Selection and interpretation require attention to the intended attribute structure, item design, model assumptions, and empirical fit evidence."))
        ),
        div(class = "pcds-learning-sim-explain",
          div(class = "pcds-learning-kicker", "HOW TO READ THE COMPARISON"),
          h3("Conjunctive and disjunctive rules"),
          p("DINA uses a conjunctive ideal-response rule: all required attributes must be mastered. DINO uses a disjunctive rule: mastery of at least one required attribute is sufficient for the ideal response."),
          div(class = "pcds-learning-explain-divider"),
          h3("Main effects and interactions"),
          p("G-DINA represents a general saturated response function: conditional success probabilities may depend on attribute main effects and their interactions. A-CDM removes interaction terms and adds attribute contributions on the probability scale."),
          div(class = "pcds-learning-explain-divider"),
          h3("The link function changes the scale"),
          p("LLM keeps an additive structure but applies it to log-odds through a logit link. LCDM uses a log-linear formulation that can include main effects and higher-order interactions. Thus, A-CDM and LLM are both additive, but not on the same scale."),
          div(class = "pcds-learning-explain-divider"),
          h3("How to read the visual"),
          p("The bars show illustrative P(correct | attribute profile) values for eight possible profiles across three required attributes. They reveal each model's structural pattern\u2014not empirical estimates or exact numerical values from the presentations."),
          div(class = "pcds-learning-caution", icon("book-open"),
            span("Source alignment: de la Torre's Yogyakarta presentations (2026a, slides 7\u20139; 2026b, slides 4\u20137) explain the G-DINA profile function, DINA/DINO gates, additive CDMs, and link-function distinction. LCDM's logit main-effect and interaction structure is supplemented by Thompson and Nash (2021).")),
          div(class = "pcds-learning-reference-list",
            h4("References"),
            p("de la Torre, J. (2026a). A CDM Framework for Adaptive Assessment & Adaptive Learning. Presentation, Yogyakarta State University, April 20, 2026 (slides 7\u20139)."),
            p("de la Torre, J. (2026b). Conducting CDM Analyses: Some Important Considerations. Presentation, Yogyakarta State University, April 20, 2026 (slides 4\u20137)."),
            p("Thompson, W. J., & Nash, B. (2021). A Diagnostic Framework for the Empirical Evaluation of Learning Maps. Frontiers in Education, 6, 714736. https://doi.org/10.3389/feduc.2021.714736.")
          )
        )
      )
    ),

    # Interactive simulation 04 -- conceptual parameter-estimation workflow
    tags$section(id = "learning-estimation", class = "pcds-learning-section pcds-learning-interactive",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "INTERACTIVE SIMULATION 04 \u00B7 PARAMETER ESTIMATION"),
        h2("How a cognitive diagnostic model is estimated"),
        p("Explore the estimation logic using a fixed teaching example. The simulation is isolated from your active project and does not execute the PCDS estimation engine.")
      ),
      div(class = "pcds-learning-estimation-shell",
        div(class = "pcds-learning-sim-toolbar",
          span(class = "pcds-learning-sim-status", uiOutput(ns("estimation_step_label"), inline = TRUE)),
          div(class = "pcds-learning-sim-controls",
            actionButton(ns("estimation_play"), "Play", icon = icon("play"), class = "btn btn-primary btn-sm"),
            actionButton(ns("estimation_pause"), "Pause", icon = icon("pause"), class = "btn btn-outline-light btn-sm"),
            actionButton(ns("estimation_next"), "Next", icon = icon("step-forward"), class = "btn btn-outline-info btn-sm"),
            actionButton(ns("estimation_replay"), "Replay", icon = icon("redo"), class = "btn btn-outline-light btn-sm")
          )
        ),
        uiOutput(ns("estimation_visual")),
        div(class = "pcds-learning-estimation-note",
          icon("info-circle"),
          span("Teaching values are illustrative. Native-engine details are shown separately from the GDINA package route; neither route is run by this simulation.")
        )
      )
    ),

    # Interactive simulation 05 -- fixed illustrative model-evaluation walkthrough.
    tags$section(id = "learning-evaluation", class = "pcds-learning-section pcds-learning-interactive",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "INTERACTIVE SIMULATION 05 \u00B7 MODEL EVALUATION"),
        h2("How do we evaluate a cognitive diagnostic model?"),
        p("Explore the evaluation evidence implemented in PCDS. All values shown here are fixed teaching examples; the simulation does not inspect or evaluate your active project.")
      ),
      div(class = "pcds-learning-estimation-shell pcds-learning-evaluation-shell",
        div(class = "pcds-learning-sim-toolbar",
          span(class = "pcds-learning-sim-status", uiOutput(ns("evaluation_step_label"), inline = TRUE)),
          div(class = "pcds-learning-sim-controls",
            actionButton(ns("evaluation_play"), "Play", icon = icon("play"), class = "btn btn-primary btn-sm"),
            actionButton(ns("evaluation_pause"), "Pause", icon = icon("pause"), class = "btn btn-outline-light btn-sm"),
            actionButton(ns("evaluation_next"), "Next", icon = icon("step-forward"), class = "btn btn-outline-info btn-sm"),
            actionButton(ns("evaluation_replay"), "Replay", icon = icon("redo"), class = "btn btn-outline-light btn-sm")
          )
        ),
        uiOutput(ns("evaluation_visual")),
        div(class = "pcds-learning-estimation-note", icon("info-circle"),
          span("Interpretation depends on model assumptions, sample size, parameterization, and the diagnostic purpose. A single index should not determine model adequacy."))
      )
    ),

    # Simulation 06 -- fixed diagnostic interpretation example; isolated from project state.
    tags$section(id = "learning-diagnostics", class = "pcds-learning-section pcds-learning-interactive",
      div(class = "pcds-learning-section-heading",
        div(class = "pcds-learning-kicker", "INTERACTIVE SIMULATION 06 \u00B7 DIAGNOSTIC INTERPRETATION"),
        h2("From posterior evidence to a diagnostic interpretation"),
        p("Explore how a posterior distribution supports MAP classification, marginal attribute mastery probabilities, and uncertainty summaries. All values are fixed teaching examples and are not calculated from your active project.")
      ),
      div(class = "pcds-learning-estimation-shell pcds-learning-diagnostic-shell",
        div(class = "pcds-learning-sim-toolbar",
          span(class = "pcds-learning-sim-status", uiOutput(ns("diagnostic_step_label"), inline = TRUE)),
          div(class = "pcds-learning-sim-controls",
            actionButton(ns("diagnostic_play"), "Play", icon = icon("play"), class = "btn btn-primary btn-sm"),
            actionButton(ns("diagnostic_pause"), "Pause", icon = icon("pause"), class = "btn btn-outline-light btn-sm"),
            actionButton(ns("diagnostic_next"), "Next", icon = icon("step-forward"), class = "btn btn-outline-info btn-sm"),
            actionButton(ns("diagnostic_replay"), "Replay", icon = icon("redo"), class = "btn btn-outline-light btn-sm")
          )
        ),
        uiOutput(ns("diagnostic_visual")),
        div(class = "pcds-learning-estimation-note", icon("info-circle"),
          span("MAP is a joint-profile decision; marginal mastery probability is attribute-specific. Neither non-mastery nor uncertainty alone establishes a misconception. Interpret classifications alongside Q-matrix quality, model fit, content evidence, and the intended diagnostic use."))
      )
    ),

    # Resources and methodological note
    tags$section(id = "learning-resources", class = "pcds-learning-section pcds-learning-resources",
      div(class = "pcds-learning-resource-main",
        div(class = "pcds-learning-kicker", "LEARN WITH CONFIDENCE"),
        h2("A guide for rigorous diagnostic research"),
        p("Use the Learning Center to connect software operations with psychometric reasoning. Interpret results in the context of data quality, Q-matrix adequacy, model assumptions, and the available evaluation evidence."),
        tags$a(href = "#learning-home", class = "pcds-learning-btn pcds-learning-btn-secondary", "Back to top", icon("arrow-up"))
      ),
      div(class = "pcds-learning-resource-note",
        icon("shield-check"),
        h3("Methodological note"),
        p("All future animated demonstrations will be illustrative. They must not be interpreted as empirical findings, actual parameter estimates, or evidence generated from a user's project.")
      )
    ),
    div(class = "pcds-learning-footer", span("PCDS \u00B7 RESEARCH EDITION"), span("INTERACTIVE LEARNING CENTER \u00B7 PHASE 2"))
  )
}


# Server for the Learning Center's isolated teaching simulations.
learning_center_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Namespace is required for dynamically generated controls in renderUI().
    ns <- session$ns
    matrix_step <- reactiveVal(0L)
    is_playing <- reactiveVal(FALSE)
    max_step <- 7L
    response_data <- matrix(c(1, 1, 0, 1, 0,
                              1, 0, 0, 1, 1,
                              0, 1, 1, 0, 1,
                              1, 1, 1, 0, 0,
                              0, 0, 1, 1, 0), nrow = 5, byrow = TRUE)
    rownames(response_data) <- paste0("E", 1:5)
    colnames(response_data) <- paste0("I", 1:5)

    observeEvent(input$matrix_play, {
      if (matrix_step() >= max_step) matrix_step(0L)
      is_playing(TRUE)
    }, ignoreInit = TRUE)
    observeEvent(input$matrix_pause, { is_playing(FALSE) }, ignoreInit = TRUE)
    observeEvent(input$matrix_next, {
      is_playing(FALSE)
      matrix_step(min(max_step, matrix_step() + 1L))
    }, ignoreInit = TRUE)
    observeEvent(input$matrix_replay, {
      is_playing(FALSE)
      matrix_step(0L)
    }, ignoreInit = TRUE)

    # Use a module-scoped reactive timer. The timer observer remains bound while
    # paused, but advances the teaching sequence only when Play is active. This
    # avoids a req()-terminated observer becoming difficult to restart after a
    # dynamic UI re-render.
    matrix_timer <- reactiveTimer(950, session)
    observeEvent(matrix_timer(), {
      if (isTRUE(is_playing())) {
        if (matrix_step() >= max_step) {
          is_playing(FALSE)
        } else {
          matrix_step(matrix_step() + 1L)
        }
      }
    }, ignoreInit = TRUE)

    output$matrix_step_label <- renderUI({
      step <- matrix_step()
      label <- if (step == 0L) "Ready \u00B7 complete matrix" else if (step <= 5L) paste("Step", step, "of 7 \u00B7 examinee rows") else if (step == 6L) "Step 6 of 7 \u00B7 item columns" else "Step 7 of 7 \u00B7 observed response cell"
      span(label)
    })

    output$response_matrix <- renderUI({
      step <- matrix_step()
      header <- tags$thead(tags$tr(c(list(tags$th("Examinee", class = "matrix-corner")),
        lapply(colnames(response_data), function(nm) tags$th(nm, class = if (step == 6L) "matrix-col-focus" else "")))))
      body <- lapply(seq_len(nrow(response_data)), function(i) {
        row_focus <- step >= 1L && step <= 5L && i == step
        cells <- lapply(seq_len(ncol(response_data)), function(j) {
          value <- response_data[i, j]
          focus <- (row_focus) || (step == 6L) || (step == 7L && i == 3L && j == 3L)
          cls <- paste("matrix-cell", if (value == 1) "matrix-one" else "matrix-zero", if (focus) "matrix-focus" else "")
          tags$td(class = cls, value)
        })
        tags$tr(class = if (row_focus) "matrix-row-focus" else "",
          c(list(tags$th(rownames(response_data)[i], class = if (row_focus) "matrix-row-label matrix-row-label-focus" else "matrix-row-label")), cells))
      })
      div(class = "pcds-learning-matrix-wrap",
        tags$table(class = "pcds-learning-response-table", header, tags$tbody(body)),
        div(class = "pcds-learning-matrix-axis", span(icon("users"), " Examinees (rows)"), span(icon("list-ol"), " Items (columns)"))
      )
    })

    # Q-matrix teaching simulation: isolated illustrative 5-item x 3-attribute matrix.
    qmatrix_step <- reactiveVal(0L)
    qmatrix_playing <- reactiveVal(FALSE)
    qmatrix_max_step <- 7L
    qmatrix_data <- matrix(c(
      1, 0, 0,
      1, 1, 0,
      0, 1, 0,
      0, 1, 1,
      1, 0, 1
    ), nrow = 5, byrow = TRUE)
    rownames(qmatrix_data) <- paste0("Item ", 1:5)
    colnames(qmatrix_data) <- c("A1", "A2", "A3")

    observeEvent(input$qmatrix_play, {
      if (qmatrix_step() >= qmatrix_max_step) qmatrix_step(0L)
      qmatrix_playing(TRUE)
    }, ignoreInit = TRUE)
    observeEvent(input$qmatrix_pause, { qmatrix_playing(FALSE) }, ignoreInit = TRUE)
    observeEvent(input$qmatrix_next, {
      qmatrix_playing(FALSE)
      qmatrix_step(min(qmatrix_max_step, qmatrix_step() + 1L))
    }, ignoreInit = TRUE)
    observeEvent(input$qmatrix_replay, {
      qmatrix_playing(FALSE)
      qmatrix_step(0L)
    }, ignoreInit = TRUE)

    qmatrix_timer <- reactiveTimer(1100, session)
    observeEvent(qmatrix_timer(), {
      if (isTRUE(qmatrix_playing())) {
        if (qmatrix_step() >= qmatrix_max_step) {
          qmatrix_playing(FALSE)
        } else {
          qmatrix_step(qmatrix_step() + 1L)
        }
      }
    }, ignoreInit = TRUE)

    output$qmatrix_step_label <- renderUI({
      step <- qmatrix_step()
      label <- if (step == 0L) "Ready \u00B7 complete Q-matrix" else if (step <= 5L) {
        paste("Step", step, "of 7 \u00B7 inspect item", step)
      } else if (step == 6L) {
        "Step 6 of 7 \u00B7 compare attribute columns"
      } else {
        "Step 7 of 7 \u00B7 review the complete mapping"
      }
      span(label)
    })

    output$qmatrix_table <- renderUI({
      step <- qmatrix_step()
      header <- tags$thead(tags$tr(c(
        list(tags$th("Item", class = "matrix-corner")),
        lapply(colnames(qmatrix_data), function(nm) {
          tags$th(nm, class = if (step == 6L) "matrix-col-focus" else "")
        })
      )))
      body <- lapply(seq_len(nrow(qmatrix_data)), function(i) {
        row_focus <- step >= 1L && step <= 5L && i == step
        cells <- lapply(seq_len(ncol(qmatrix_data)), function(j) {
          value <- qmatrix_data[i, j]
          focus <- row_focus || (step == 6L) || step == 7L
          cls <- paste("matrix-cell", if (value == 1) "matrix-one" else "matrix-zero",
                       if (focus) "matrix-focus" else "")
          tags$td(class = cls, value)
        })
        tags$tr(class = if (row_focus) "matrix-row-focus" else "",
          c(list(tags$th(rownames(qmatrix_data)[i],
                         class = if (row_focus) "matrix-row-label matrix-row-label-focus" else "matrix-row-label")),
            cells))
      })
      div(class = "pcds-learning-matrix-wrap",
        tags$table(class = "pcds-learning-response-table", header, tags$tbody(body)),
        div(class = "pcds-learning-matrix-axis",
          span(icon("list-ol"), " Items (rows)"),
          span(icon("brain"), " Cognitive attributes (columns)")
        )
      )
    })

    # Conceptual model-mechanism sequence: six families, no estimation.
    model_step <- reactiveVal(3L)
    model_playing <- reactiveVal(FALSE)
    model_max_step <- 6L
    model_timer <- reactiveTimer(1250, session)

    observeEvent(input$model_play, {
      if (model_step() >= model_max_step) model_step(1L)
      model_playing(TRUE)
    }, ignoreInit = TRUE)
    observeEvent(input$model_pause, { model_playing(FALSE) }, ignoreInit = TRUE)
    observeEvent(input$model_next, {
      model_playing(FALSE)
      model_step(min(model_max_step, model_step() + 1L))
    }, ignoreInit = TRUE)
    observeEvent(input$model_replay, {
      model_playing(FALSE)
      model_step(1L)
    }, ignoreInit = TRUE)

    # Selecting a model card immediately updates the visual explanation.
    # Direct selection is independent of the Play/Pause animation controls.
    lapply(seq_len(model_max_step), function(i) {
      observeEvent(input[[paste0("model_select_", i)]], {
        model_playing(FALSE)
        model_step(i)
      }, ignoreInit = TRUE)
    })

    observeEvent(model_timer(), {
      if (isTRUE(model_playing())) {
        if (model_step() >= model_max_step) {
          model_playing(FALSE)
        } else {
          model_step(model_step() + 1L)
        }
      }
    }, ignoreInit = TRUE)

    # Three required attributes generate eight illustrative mastery profiles.
    # All probabilities below are teaching values, not estimated parameters.
    profile_alpha <- data.frame(
      profile = c("000", "100", "010", "001", "110", "101", "011", "111"),
      a1 = c(0, 1, 0, 0, 1, 1, 0, 1),
      a2 = c(0, 0, 1, 0, 1, 0, 1, 1),
      a3 = c(0, 0, 0, 1, 0, 1, 1, 1)
    )
    p_dina <- 0.18 + (1 - 0.10 - 0.18) *
      (profile_alpha$a1 * profile_alpha$a2 * profile_alpha$a3)
    p_dino <- 0.18 + (1 - 0.10 - 0.18) *
      (1 - (1 - profile_alpha$a1) * (1 - profile_alpha$a2) * (1 - profile_alpha$a3))
    p_gdina <- c(0.12, 0.22, 0.29, 0.20, 0.60, 0.56, 0.76, 0.91)
    p_acdm <- 0.12 + 0.18 * profile_alpha$a1 +
      0.25 * profile_alpha$a2 + 0.15 * profile_alpha$a3
    p_llm <- plogis(-1.8 + 0.9 * profile_alpha$a1 +
      1.0 * profile_alpha$a2 + 0.8 * profile_alpha$a3)
    p_lcdm <- plogis(-1.8 + 0.9 * profile_alpha$a1 +
      1.0 * profile_alpha$a2 + 0.8 * profile_alpha$a3 +
      0.8 * profile_alpha$a1 * profile_alpha$a2 +
      0.6 * profile_alpha$a1 * profile_alpha$a3 +
      0.7 * profile_alpha$a2 * profile_alpha$a3 +
      0.4 * profile_alpha$a1 * profile_alpha$a2 * profile_alpha$a3)

    model_info <- list(
      list(name = "DINA", family = "Conjunctive \u00B7 AND",
           rule = "A high ideal-response probability requires mastery of every attribute required by the item.",
           detail = "Only the fully mastered profile (111) reaches the high-probability state. All incomplete profiles share the lower state in this idealized illustration; guessing and slipping make the observed response process probabilistic.",
           cue = "All required attributes",
           formula = "P(X=1\\mid\\boldsymbol{\\alpha})=g+(1-s-g)(\\alpha_1\\alpha_2\\alpha_3)",
           values = p_dina),
      list(name = "DINO", family = "Disjunctive \u00B7 OR",
           rule = "Mastery of at least one required attribute is sufficient for the high ideal-response state.",
           detail = "The profile 000 remains in the lower state. Any profile with at least one mastered required attribute enters the higher state in this idealized illustration; guessing and slipping remain possible.",
           cue = "At least one required attribute",
           formula = "P(X=1\\mid\\boldsymbol{\\alpha})=g+(1-s-g)\\left[1-(1-\\alpha_1)(1-\\alpha_2)(1-\\alpha_3)\\right]",
           values = p_dino),
      list(name = "G-DINA", family = "General \u00B7 saturated",
           rule = "Each required-attribute mastery profile can have its own conditional success probability.",
           detail = "With three required attributes there are 2\u00B3 = 8 profiles. Main effects and two-way and three-way interactions allow the response function to represent profile-specific patterns. The displayed values are illustrative, not extracted from the slides.",
           cue = "Main effects + all interaction orders",
           formula = "\\begin{aligned}P(X=1\\mid\\boldsymbol{\\alpha})={}&\\delta_0+\\sum_{k=1}^{3}\\delta_k\\alpha_k\\\\&+\\sum_{1\\leq k<\\ell\\leq 3}\\delta_{k\\ell}\\alpha_k\\alpha_\\ell\\\\&+\\delta_{123}\\alpha_1\\alpha_2\\alpha_3\\end{aligned}",
           values = p_gdina),
      list(name = "A-CDM", family = "Additive \u00B7 probability scale",
           rule = "Attribute contributions are added directly on the probability scale, without interaction terms.",
           detail = "Each mastered attribute contributes its own increment. The total is the baseline plus the separate attribute contributions; the visual therefore highlights additive steps rather than an AND/OR gate.",
           cue = "Additive probability increments",
           formula = "P(X=1\\mid\\boldsymbol{\\alpha})=0.12+0.18\\alpha_1+0.25\\alpha_2+0.15\\alpha_3",
           values = p_acdm),
      list(name = "LLM", family = "Additive \u00B7 logit scale",
           rule = "Attribute contributions are additive in the linear predictor of a logistic model.",
           detail = "The attribute effects add on the log-odds scale, then the inverse-logit function converts the result to a probability. This differs from adding probability increments as in A-CDM.",
           cue = "Additive log-odds; logit link",
           formula = "\\operatorname{logit}P(X=1\\mid\\boldsymbol{\\alpha})=-1.8+0.9\\alpha_1+1.0\\alpha_2+0.8\\alpha_3",
           values = p_llm),
      list(name = "LCDM", family = "Log-linear \u00B7 main effects + interactions",
           rule = "The logit of the response probability can include attribute main effects and higher-order interactions.",
           detail = "The visual includes main effects, all pairwise interactions, and a three-way interaction. This flexible log-linear structure is distinct from the additive-only LLM. Parameter constraints can yield more restricted structures.",
           cue = "Logit scale + interaction terms",
           formula = "\\begin{aligned}\\operatorname{logit}P(X=1\\mid\\boldsymbol{\\alpha})={}&\\lambda_0+\\sum_{k=1}^{3}\\lambda_k\\alpha_k\\\\&+\\sum_{1\\leq k<\\ell\\leq 3}\\lambda_{k\\ell}\\alpha_k\\alpha_\\ell\\\\&+\\lambda_{123}\\alpha_1\\alpha_2\\alpha_3\\end{aligned}",
           values = p_lcdm)
    )

    output$model_step_label <- renderUI({
      step <- model_step()
      if (step == 0L) span("Ready \u00B7 explore six model mechanisms")
      else span(paste("Model", step, "of", model_max_step, "\u00B7", model_info[[step]]$name))
    })

    output$model_mechanism_cards <- renderUI({
      step <- model_step()
      div(class = "pcds-learning-model-mechanism-list",
        lapply(seq_along(model_info), function(i) {
          m <- model_info[[i]]
          active <- step == i
          div(class = paste("pcds-learning-model-mechanism", if (active) "is-active" else ""),
            actionLink(
              inputId = ns(paste0("model_select_", i)),
              label = tagList(
                div(class = "pcds-learning-model-mechanism-top",
                  span(class = "pcds-learning-model-mechanism-index", sprintf("%02d", i)),
                  span(class = "pcds-learning-model-mechanism-family", m$family),
                  h3(m$name),
                  span(class = "pcds-learning-model-select-hint",
                    if (active) "Selected \u00B7 visual shown" else "Click to view visual")
                ),
                p(class = "pcds-learning-model-mechanism-rule", m$rule)
              ),
              class = "pcds-learning-model-mechanism-select",
              title = paste("Show", m$name, "visual explanation"),
              `aria-label` = paste("Select", m$name, "and show its visual explanation")
            ),
            if (active) div(class = "pcds-learning-model-mechanism-detail",
              p(m$detail),
              span(class = "pcds-learning-model-mechanism-cue", m$cue),
              uiOutput(ns("model_profile_plot"))
            ) else NULL
          )
        })
      )
    })

    output$model_profile_plot <- renderUI({
      step <- model_step()
      display_step <- if (step == 0L) 3L else step
      m <- model_info[[display_step]]
      bars <- lapply(seq_along(m$values), function(i) {
        value <- max(0, min(1, m$values[[i]]))
        div(class = "pcds-model-profile-bar",
          span(class = "pcds-model-profile-value", sprintf("%.2f", value)),
          div(class = "pcds-model-profile-track",
            div(class = "pcds-model-profile-fill",
              style = paste0("height:", round(value * 100), "%;")
            )
          ),
          span(class = "pcds-model-profile-label", profile_alpha$profile[[i]])
        )
      })
      div(class = "pcds-model-visual-panel",
        div(class = "pcds-model-visual-heading",
          div(
            span(class = "pcds-learning-kicker", "VISUAL EXPLANATION"),
            h3(paste(m$name, "\u00B7 conditional success probabilities"))
          ),
          span(class = "pcds-model-visual-scale", "P(correct | \u03B1)")
        ),
        p(class = "pcds-model-visual-caption",
          "Eight attribute mastery profiles \u00B7 three required attributes \u00B7 illustrative values"),
        div(class = "pcds-model-profile-chart",
          div(class = "pcds-model-y-axis",
            span("1.00"), span("0.75"), span("0.50"), span("0.25"), span("0.00")
          ),
          div(class = "pcds-model-profile-bars", bars)
        ),
        div(class = "pcds-model-profile-legend",
          span("Profile order: \u03B1\u2081\u03B1\u2082\u03B1\u2083"),
          span("Bar height = conditional probability")
        ),
        div(class = "pcds-model-formula",
          span("MODEL STRUCTURE"),
          pcds_math(m$formula)
        ),
        div(class = "pcds-model-interpretation",
          strong("What the visual tells you: "),
          span(m$detail)
        )
      )
    })

    # Simulation 04: fixed, illustrative estimation walkthrough. It never calls
    # pcds_fit_cdm() and never reads or mutates the active project state.
    estimation_step <- reactiveVal(1L)
    estimation_playing <- reactiveVal(FALSE)
    estimation_max_step <- 5L
    estimation_timer <- reactiveTimer(1800, session)

    observeEvent(input$estimation_play, {
      if (estimation_step() >= estimation_max_step) estimation_step(1L)
      estimation_playing(TRUE)
    }, ignoreInit = TRUE)
    observeEvent(input$estimation_pause, { estimation_playing(FALSE) }, ignoreInit = TRUE)
    observeEvent(input$estimation_next, {
      estimation_playing(FALSE)
      estimation_step(min(estimation_max_step, estimation_step() + 1L))
    }, ignoreInit = TRUE)
    observeEvent(input$estimation_replay, {
      estimation_playing(FALSE)
      estimation_step(1L)
    }, ignoreInit = TRUE)
    observeEvent(estimation_timer(), {
      if (isTRUE(estimation_playing())) {
        if (estimation_step() >= estimation_max_step) estimation_playing(FALSE)
        else estimation_step(estimation_step() + 1L)
      }
    }, ignoreInit = TRUE)

    estimation_stage_info <- list(
      c("01", "Define the estimation problem"),
      c("02", "Initialize latent classes and item probabilities"),
      c("03", "E-step \u00B7 update posterior class membership"),
      c("04", "M-step \u00B7 update item and class parameters"),
      c("05", "Check convergence and summarize estimates")
    )
    output$estimation_step_label <- renderUI({
      info <- estimation_stage_info[[estimation_step()]]
      span(paste("Step", info[[1]], "of 05 \u00B7", info[[2]]))
    })

    output$estimation_visual <- renderUI({
      step <- estimation_step()
      stage_heading <- estimation_stage_info[[step]][[2]]
      if (step == 1L) {
        div(class = "pcds-estimation-stage",
          h3(stage_heading),
          p("The estimation task combines observed response evidence (X), the item\u2013attribute incidence structure (Q), and a selected CDM parameterization."),
          div(class = "pcds-estimation-two-col",
            div(class = "pcds-estimation-card",
              span(class = "pcds-estimation-card-kicker", "ILLUSTRATIVE RESPONSE MATRIX \u00B7 X"),
              tags$table(class = "pcds-estimation-table",
                tags$thead(tags$tr(lapply(c("Examinee", "I1", "I2", "I3"), tags$th))),
                tags$tbody(lapply(list(c("P1", "1", "0", "1"), c("P2", "1", "1", "0"), c("P3", "0", "1", "1"), c("P4", "0", "0", "1")), function(r) tags$tr(lapply(r, tags$td))))
              )
            ),
            div(class = "pcds-estimation-card",
              span(class = "pcds-estimation-card-kicker", "ILLUSTRATIVE Q-MATRIX \u00B7 Q"),
              tags$table(class = "pcds-estimation-table",
                tags$thead(tags$tr(lapply(c("Item", "A1", "A2"), tags$th))),
                tags$tbody(lapply(list(c("I1", "1", "0"), c("I2", "0", "1"), c("I3", "1", "1")), function(r) tags$tr(lapply(r, tags$td))))
              )
            )
          ),
          div(class = "pcds-estimation-equation", span("MODEL INPUT"), pcds_math("\\mathbf{X}+\\mathbf{Q}+\\text{CDM}+\\text{controls}\\longrightarrow\\text{fitted model}")),
          p(class = "pcds-estimation-explainer", "The response matrix supplies observed evidence. The Q-matrix defines which attributes are required by each item. The model determines how those attributes relate to the probability of a correct response.")
        )
      } else if (step == 2L) {
        div(class = "pcds-estimation-stage",
          h3(stage_heading),
          p("In the native PCDS engine, the initial latent-class proportions are uniform unless warm-start values are supplied. Initial item probabilities are set from the proportion of required attributes mastered by each profile."),
          div(class = "pcds-estimation-profile-grid",
            lapply(list(c("00", "0.25"), c("01", "0.25"), c("10", "0.25"), c("11", "0.25")), function(r)
              div(class = "pcds-estimation-profile-card", strong(paste0("\u03B1 = ", r[[1]])), span(paste0("\u03C0 = ", r[[2]]))))
          ),
          div(class = "pcds-estimation-equation", span("NATIVE INITIALIZATION"), pcds_math("P(X_j=1\\mid\\boldsymbol{\\alpha})=0.20+0.60\\left(\\frac{\\text{mastered required attributes}}{\\text{required attributes}}\\right)")),
          div(class = "pcds-estimation-callout", strong("Important distinction"), p("This initialization rule describes the native PCDS engine. The GDINA package route is initialized and estimated by the GDINA package; do not assume it uses this same initialization."))
        )
      } else if (step == 3L) {
        div(class = "pcds-estimation-stage",
          h3(stage_heading),
          p("For each examinee, the E-step evaluates how likely the observed response pattern is under every latent attribute profile, combines that likelihood with the current class proportion, and normalizes the results."),
          div(class = "pcds-estimation-flow",
            div(class = "pcds-estimation-flow-node", strong("Observed responses"), span("P1 = 1, 0, 1")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Profile likelihood"), span("P(X\u1D62 | \u03B1)")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Posterior"), span("P(\u03B1 | X\u1D62)"))
          ),
          div(class = "pcds-estimation-card",
            span(class = "pcds-estimation-card-kicker", "ILLUSTRATIVE POSTERIOR \u00B7 PERSON P1"),
            div(class = "pcds-estimation-posterior-list",
              lapply(list(c("00", "0.064"), c("01", "0.040"), c("10", "0.640"), c("11", "0.256")), function(r) {
                val <- as.numeric(r[[2]])
                div(class = "pcds-estimation-posterior-row",
                  strong(r[[1]]),
                  div(class = "pcds-estimation-posterior-track", div(class = "pcds-estimation-posterior-fill", style = paste0("width:", val * 100, "%;"))),
                  span(r[[2]])
                )
              })
            )
          ),
          div(class = "pcds-estimation-equation", span("BAYES' RULE"), pcds_math("P(\\boldsymbol{\\alpha}_\\ell\\mid X_i)=\\frac{P(X_i\\mid\\boldsymbol{\\alpha}_\\ell)P(\\boldsymbol{\\alpha}_\\ell)}{\\sum_hP(X_i\\mid\\boldsymbol{\\alpha}_h)P(\\boldsymbol{\\alpha}_h)}")),
          p(class = "pcds-estimation-explainer", "The posterior probabilities are fractional membership weights: an examinee can contribute probabilistically to several latent classes rather than being assigned to only one class during this step.")
        )
      } else if (step == 4L) {
        div(class = "pcds-estimation-stage",
          h3(stage_heading),
          p("The M-step uses posterior weights as expected latent-class membership. The native engine updates class proportions from expected class counts and updates item response probabilities from posterior-weighted correct-response counts."),
          div(class = "pcds-estimation-flow",
            div(class = "pcds-estimation-flow-node", strong("Posterior weights"), span("P(\u03B1\u2113 | X\u1D62)")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Expected counts"), span("I\u2113 and R\u2113")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Updated parameters"), span("\u03C0\u2113 and Pj\u2113"))
          ),
          div(class = "pcds-estimation-two-col",
            div(class = "pcds-estimation-equation", span("CLASS PROPORTIONS \u00B7 NATIVE REGULARIZED DEFAULT"), pcds_math("\\pi_\\ell^{(new)}=\\frac{I_\\ell+0.05}{N+0.05L}")),
            div(class = "pcds-estimation-equation", span("ITEM CELL \u00B7 NATIVE REGULARIZED DEFAULT"), pcds_math("\\widehat{P}=\\frac{R+0.05}{I+0.10}\\quad\\text{(before model-specific constraints)}"))
          ),
          div(class = "pcds-estimation-callout", strong("Model-specific M-step"), p("DINA and DINO impose their AND/OR response structures; G-DINA estimates profile-specific probabilities; A-CDM and LLM apply additive regressions on different scales; LCDM uses a logit model with interaction terms. The native engine applies these constraints while updating item probabilities."))
        )
      } else {
        div(class = "pcds-estimation-stage",
          h3(stage_heading),
          p("The native engine monitors parameter change and relative log-likelihood change. The selected convergence criterion determines whether one or both measures must satisfy the tolerance, subject to the maximum iteration limit."),
          div(class = "pcds-estimation-cycle",
            div(class = "pcds-estimation-cycle-step", strong("E-step"), span("Posterior class weights")),
            icon("refresh"),
            div(class = "pcds-estimation-cycle-step", strong("M-step"), span("Updated parameters")),
            icon("refresh"),
            div(class = "pcds-estimation-cycle-step", strong("Check"), span("\u0394 and relative log-likelihood"))
          ),
          div(class = "pcds-estimation-equation", span("NATIVE CONVERGENCE MONITORING"), pcds_math("\\text{Convergence when parameter change and/or relative log-likelihood change meets its threshold}")),
          div(class = "pcds-estimation-output-grid",
            div(class = "pcds-estimation-output-item", strong("Item parameters"), span("Conditional response probabilities / model-specific parameters")),
            div(class = "pcds-estimation-output-item", strong("Person evidence"), span("Posterior probabilities, MAP profile, and MP estimates")),
            div(class = "pcds-estimation-output-item", strong("Fit summary"), span("Log-likelihood, deviance, AIC, BIC, and convergence information"))
          ),
          div(class = "pcds-estimation-callout", strong("Backend-aware interpretation"), p("Automatic mode selects GDINA when the package is installed; otherwise it uses the native PCDS engine. If a requested GDINA fit errors, the dispatcher falls back to native EM with a warning. Iteration histories and convergence fields differ by backend, so always inspect the reported engine and its diagnostics."))
        )
      }
    })

    # Simulation 05: static, illustrative model-evaluation walkthrough.
    # It does not call evaluation helpers or access project state.
    evaluation_step <- reactiveVal(1L)
    evaluation_playing <- reactiveVal(FALSE)
    evaluation_max_step <- 4L
    evaluation_timer <- reactiveTimer(1900, session)

    observeEvent(input$evaluation_play, {
      if (evaluation_step() >= evaluation_max_step) evaluation_step(1L)
      evaluation_playing(TRUE)
    }, ignoreInit = TRUE)
    observeEvent(input$evaluation_pause, { evaluation_playing(FALSE) }, ignoreInit = TRUE)
    observeEvent(input$evaluation_next, {
      evaluation_playing(FALSE)
      evaluation_step(min(evaluation_max_step, evaluation_step() + 1L))
    }, ignoreInit = TRUE)
    observeEvent(input$evaluation_replay, {
      evaluation_playing(FALSE)
      evaluation_step(1L)
    }, ignoreInit = TRUE)
    observeEvent(evaluation_timer(), {
      if (isTRUE(evaluation_playing())) {
        if (evaluation_step() >= evaluation_max_step) evaluation_playing(FALSE)
        else evaluation_step(evaluation_step() + 1L)
      }
    }, ignoreInit = TRUE)

    evaluation_stage_info <- list(
      c("01", "Information criteria and parsimony"),
      c("02", "Comparing nested models with LRT"),
      c("03", "Global fit and bivariate residuals"),
      c("04", "Item-level fit diagnostics")
    )
    output$evaluation_step_label <- renderUI({
      info <- evaluation_stage_info[[evaluation_step()]]
      span(paste("Step", info[[1]], "of 04 \u00B7", info[[2]]))
    })

    output$evaluation_visual <- renderUI({
      step <- evaluation_step()
      heading <- evaluation_stage_info[[step]][[2]]
      if (step == 1L) {
        div(class = "pcds-estimation-stage",
          h3(heading),
          p("PCDS reports log-likelihood, deviance, AIC, BIC, CAIC, SABIC, parameter count, sample size, and convergence information when available in the fitted object."),
          div(class = "pcds-evaluation-metric-grid",
            lapply(list(
              c("AIC", "Balances likelihood fit and parameter penalty"),
              c("BIC", "Uses a sample-size-dependent complexity penalty"),
              c("CAIC", "Applies a stronger complexity penalty than AIC"),
              c("SABIC", "Uses a sample-size adjustment to the BIC penalty")
            ), function(x) div(class = "pcds-evaluation-metric-card", strong(x[[1]]), span(x[[2]])))
          ),
          div(class = "pcds-estimation-equation", span("INFORMATION CRITERION PRINCIPLE"), pcds_math("IC=-2\\log L+\\text{penalty}(k,N)")),
          div(class = "pcds-evaluation-example-table",
            tags$table(class = "pcds-estimation-table",
              tags$thead(tags$tr(lapply(c("Candidate", "AIC", "BIC", "Interpretation"), tags$th))),
              tags$tbody(
                tags$tr(tags$td("Model A"), tags$td("512.4"), tags$td("548.1"), tags$td("Lower AIC in this example")),
                tags$tr(tags$td("Model B"), tags$td("519.8"), tags$td("539.6"), tags$td("Lower BIC in this example"))
              )
            )
          ),
          div(class = "pcds-estimation-callout", strong("How to interpret"), p("Lower values are preferred when comparing the same information criterion across candidate models fitted to the same response data. AIC and BIC may favor different candidates because their complexity penalties differ. These criteria do not prove that a model is substantively or diagnostically correct."))
        )
      } else if (step == 2L) {
        div(class = "pcds-estimation-stage",
          h3(heading),
          p("The PCDS evaluation module provides a nested likelihood-ratio test when the selected models satisfy the software's nesting check and have usable log-likelihood and parameter-count values."),
          div(class = "pcds-estimation-flow",
            div(class = "pcds-estimation-flow-node", strong("Reduced model"), span("Fewer parameters \u00B7 log L\u1D63")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Full model"), span("More parameters \u00B7 log L\U0001D487")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("LRT"), span("\u0394G\u00B2 and \u0394df"))
          ),
          div(class = "pcds-estimation-equation", span("LIKELIHOOD-RATIO STATISTIC"), pcds_math("\\Delta G^2=2(\\log L_{full}-\\log L_{reduced}),\\quad\\Delta df=df_{full}-df_{reduced}")),
          div(class = "pcds-evaluation-outcome-grid",
            div(class = "pcds-evaluation-outcome", strong("p < .05"), span("Evidence of improved fit for the full model under the nested-model test.")),
            div(class = "pcds-evaluation-outcome", strong("p \u2265 .05"), span("No statistically significant improvement detected; consider parsimony and substantive adequacy."))
          ),
          div(class = "pcds-estimation-callout", strong("Important assumption"), p("The LRT is meaningful only for appropriately nested models estimated on comparable data under compatible likelihood assumptions. PCDS checks model nesting and parameter-count ordering; the researcher must still ensure the comparison is methodologically appropriate."))
        )
      } else if (step == 3L) {
        div(class = "pcds-estimation-stage",
          h3(heading),
          p("PCDS computes an SRMSR from item-pair correlation residuals and reports bivariate Pearson aggregate information and RMSEA_biv. The implementation describes its bivariate Pearson statistic as a diagonal-residual heuristic rather than a full C2 statistic with matrix inversion."),
          div(class = "pcds-evaluation-fit-visual",
            div(class = "pcds-evaluation-fit-gauge", strong("0.043"), span("Illustrative SRMSR"), div(class = "pcds-evaluation-fit-track", div(style = "width: 54%;"))),
            div(class = "pcds-evaluation-fit-gauge", strong("0.061"), span("Illustrative RMSEA_biv"), div(class = "pcds-evaluation-fit-track", div(style = "width: 76%;")))
          ),
          div(class = "pcds-estimation-equation", span("SRMSR"),
            div(class = "pcds-srmsr-equation",
              span(class = "pcds-srmsr-name", "SRMSR ="),
              span(class = "pcds-srmsr-root",
                span(class = "pcds-srmsr-radical", "\u221A"),
                span(class = "pcds-srmsr-radicand",
                  span(class = "pcds-srmsr-fraction",
                    span(class = "pcds-srmsr-numerator", "1"),
                    span(class = "pcds-srmsr-denominator", "M")
                  ),
                  span(class = "pcds-srmsr-sum",
                    span(class = "pcds-srmsr-sigma", "\u2211"),
                    span(class = "pcds-srmsr-limits", tags$sub("j"), " < ", tags$sub("k"))
                  ),
                  span(class = "pcds-srmsr-term",
                    "(", "r", tags$sub("jk"), tags$sup("obs"),
                    " \u2212 ", "r", tags$sub("jk"), tags$sup("exp"), ")",
                    tags$sup("2")
                  )
                )
              )
            ),
            p(class = "pcds-estimation-explainer", "M denotes the number of item pairs.")),
          div(class = "pcds-estimation-card",
            span(class = "pcds-estimation-card-kicker", "ILLUSTRATIVE ITEM-PAIR RESIDUALS"),
            tags$table(class = "pcds-estimation-table",
              tags$thead(tags$tr(lapply(c("Pair", "Observed r", "Expected r", "Residual"), tags$th))),
              tags$tbody(
                tags$tr(tags$td("I1\u2013I2"), tags$td("0.31"), tags$td("0.28"), tags$td("0.03")),
                tags$tr(tags$td("I1\u2013I3"), tags$td("0.42"), tags$td("0.29"), tags$td("0.13")),
                tags$tr(tags$td("I2\u2013I3"), tags$td("0.24"), tags$td("0.26"), tags$td("\u22120.02"))
              )
            )
          ),
          div(class = "pcds-estimation-callout", strong("Local dependence flag"), p("The current PCDS implementation flags an item pair when the absolute observed-minus-expected correlation residual exceeds 0.10. Treat this as a diagnostic screening rule, not a universal psychometric cutoff."))
        )
      } else {
        div(class = "pcds-estimation-stage",
          h3(heading),
          p("Item-level diagnostics compare empirical response proportions with model-expected proportions and examine item-pair correlation discrepancies. The available route depends on the estimation backend."),
          div(class = "pcds-estimation-flow",
            div(class = "pcds-estimation-flow-node", strong("Observed data"), span("Item response proportions")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Model expectation"), span("Posterior-weighted predictions")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Residual evidence"), span("p-values and pair diagnostics"))
          ),
          div(class = "pcds-evaluation-metric-grid",
            div(class = "pcds-evaluation-metric-card", strong("Holm adjustment"), span("Controls family-wise error across item-level tests.")),
            div(class = "pcds-evaluation-metric-card", strong("MABR"), span("Mean absolute bivariate correlation residual.")),
            div(class = "pcds-evaluation-metric-card", strong("MaxBR"), span("Largest absolute bivariate residual.")),
            div(class = "pcds-evaluation-metric-card", strong("LD counts"), span("Number of item pairs flagged by the residual rule."))
          ),
          div(class = "pcds-estimation-callout", strong("Backend-aware evaluation"), p("For GDINA-backed fits, PCDS calls GDINA::itemfit() with posterior person simulation and Holm-adjusted p-values. For native PCDS fits, it computes expected item proportions from posterior class weights and evaluates item and item-pair residuals. The detailed outputs are not identical across these two routes."))
        )
      }
    })

    # Simulation 06: fixed posterior example. No active project data or fit object is read.
    diagnostic_step <- reactiveVal(1L)
    diagnostic_playing <- reactiveVal(FALSE)
    diagnostic_max_step <- 4L
    diagnostic_timer <- reactiveTimer(2100, session)
    observeEvent(input$diagnostic_play, {
      if (diagnostic_step() >= diagnostic_max_step) diagnostic_step(1L)
      diagnostic_playing(TRUE)
    }, ignoreInit = TRUE)
    observeEvent(input$diagnostic_pause, { diagnostic_playing(FALSE) }, ignoreInit = TRUE)
    observeEvent(input$diagnostic_next, {
      diagnostic_playing(FALSE)
      diagnostic_step(min(diagnostic_max_step, diagnostic_step() + 1L))
    }, ignoreInit = TRUE)
    observeEvent(input$diagnostic_replay, {
      diagnostic_playing(FALSE)
      diagnostic_step(1L)
    }, ignoreInit = TRUE)
    observeEvent(diagnostic_timer(), {
      if (isTRUE(diagnostic_playing())) {
        if (diagnostic_step() >= diagnostic_max_step) diagnostic_playing(FALSE)
        else diagnostic_step(diagnostic_step() + 1L)
      }
    }, ignoreInit = TRUE)

    diagnostic_stage_info <- list(
      c("01", "Posterior latent-profile distribution"),
      c("02", "MAP classification versus marginal mastery"),
      c("03", "Classification uncertainty"),
      c("04", "Group-level mastery interpretation")
    )
    output$diagnostic_step_label <- renderUI({
      info <- diagnostic_stage_info[[diagnostic_step()]]
      span(paste("Step", info[[1]], "of 04 \u00B7", info[[2]]))
    })

    output$diagnostic_visual <- renderUI({
      step <- diagnostic_step()
      # Eight posterior probabilities sum to 1.00; profiles are ordered 000 to 111.
      posterior <- c(.02, .05, .08, .10, .12, .18, .20, .25)
      profiles <- c("000", "100", "010", "001", "110", "101", "011", "111")
      pattern_matrix <- t(vapply(strsplit(profiles, ""), as.integer, integer(3)))
      marginal <- as.numeric(posterior %*% pattern_matrix)
      pmax <- max(posterior)
      psecond <- sort(posterior, decreasing = TRUE)[2]
      margin <- pmax - psecond
      entropy <- -sum(posterior * log(pmax(posterior, 1e-12))) / log(length(posterior))
      if (step == 1L) {
        bars <- lapply(seq_along(posterior), function(i) div(class = "pcds-diagnostic-posterior-bar",
          div(class = "pcds-diagnostic-posterior-value", sprintf("%.2f", posterior[i])),
          div(class = "pcds-diagnostic-posterior-track", div(style = paste0("height:", posterior[i] * 100 / max(posterior), "%;"))),
          span(profiles[i])))
        div(class = "pcds-estimation-stage",
          h3("A posterior distribution, not a single certainty label"),
          p("For one illustrative examinee, the fitted model assigns posterior probabilities to all eight latent attribute profiles. The probabilities sum to 1.00; the largest probability identifies the most probable joint profile."),
          div(class = "pcds-diagnostic-posterior-chart", bars),
          div(class = "pcds-estimation-equation", span("POSTERIOR NORMALIZATION"), pcds_math("\\sum_{\\ell}P(\\boldsymbol{\\alpha}_\\ell\\mid X_i)=1")),
          div(class = "pcds-estimation-callout", strong("Notice"), p("Profile 111 has the largest posterior probability (.25) in this example, but it accounts for only one quarter of the posterior mass. Selecting it as MAP does not mean the classification is certain."))
        )
      } else if (step == 2L) {
        attr_rows <- lapply(seq_along(marginal), function(k) div(class = "pcds-diagnostic-attribute-row",
          div(class = "pcds-diagnostic-attribute-head", strong(paste("Attribute A", k)), span(sprintf("MP = %.2f", marginal[k]))),
          div(class = "pcds-diagnostic-attribute-track", div(style = paste0("width:", marginal[k] * 100, "%;"))),
          span(if (marginal[k] >= .5) "Marginal classification: 1" else "Marginal classification: 0")))
        div(class = "pcds-estimation-stage",
          h3("One joint MAP profile; one marginal probability per attribute"),
          p("The MAP profile is 111 because it has the largest joint posterior probability (.25). Marginal mastery probabilities are obtained by summing posterior mass over profiles in which each attribute equals 1."),
          div(class = "pcds-diagnostic-map-callout", strong("MAP profile: 111"), span("P(max) = 0.25 \u00B7 illustrative example")),
          div(class = "pcds-diagnostic-attribute-grid", attr_rows),
          div(class = "pcds-estimation-equation", span("MARGINAL MASTERY"), pcds_math("MP_{ik}=\\sum_{\\ell}P(\\boldsymbol{\\alpha}_\\ell\\mid X_i)\\alpha_{\\ell k}")),
          div(class = "pcds-estimation-callout", strong("Important distinction"), p("MAP is selected from the joint profile distribution. Marginal classifications use MP \u2265 .50 for each attribute in the current PCDS dossier. They can differ from the corresponding bits in the MAP profile."))
        )
      } else if (step == 3L) {
        div(class = "pcds-estimation-stage",
          h3("Quantifying classification uncertainty"),
          p("PCDS summarizes the posterior distribution using the maximum posterior probability, the margin between the top two profiles, and normalized Shannon entropy."),
          div(class = "pcds-evaluation-metric-grid",
            div(class = "pcds-evaluation-metric-card", strong(sprintf("%.2f", pmax)), span("Maximum posterior probability \u00B7 Pmax")),
            div(class = "pcds-evaluation-metric-card", strong(sprintf("%.2f", margin)), span("Certainty margin \u00B7 Pmax \u2212 Psecond")),
            div(class = "pcds-evaluation-metric-card", strong(sprintf("%.2f", entropy)), span("Normalized Shannon entropy \u00B7 H"))
          ),
          div(class = "pcds-estimation-equation", span("NORMALIZED SHANNON ENTROPY"), pcds_math("H_i=-\\frac{\\sum_{\\ell=1}^{L}P_\\ell\\log(P_\\ell)}{\\log L}")),
          div(class = "pcds-estimation-callout", strong("Interpretation"), p("Entropy approaches 0 when posterior mass concentrates on one profile and approaches 1 when mass is spread uniformly. A smaller margin indicates that the leading and runner-up profiles are closer. These are uncertainty summaries, not proof of classification validity.")),
          div(class = "pcds-estimation-callout", strong("Implementation note"), p("The PCDS uncertainty helper computes \u03C4_pattern as the mean of each examinee's maximum posterior probability, and \u03C4_k as the mean of max(MP, 1 \u2212 MP) for each attribute. Person-level certainty labels also use the thresholds coded in the helper; they should not be treated as universal standards."))
        )
      } else {
        div(class = "pcds-estimation-stage",
          h3("From individual evidence to cohort summaries"),
          p("At group level, PCDS reports MAP mastery prevalence and mean marginal probability separately. They answer related but different questions."),
          div(class = "pcds-estimation-flow",
            div(class = "pcds-estimation-flow-node", strong("MAP prevalence"), span("Proportion classified 1 by MAP")),
            icon("arrow-right"),
            div(class = "pcds-estimation-flow-node", strong("Mean MP"), span("Average posterior mastery probability"))
          ),
          div(class = "pcds-diagnostic-group-example",
            div(strong("MAP prevalence"), span("58%"), p("Illustrative share of examinees classified as masters.")),
            div(strong("Mean marginal probability"), span("64%"), p("Illustrative average posterior probability of mastery."))
          ),
          div(class = "pcds-estimation-equation", span("COHORT SUMMARIES"), pcds_math("\\text{MAP prevalence}_k=\\operatorname{mean}(MAP_{ik}),\\quad\\text{Mean MP}_k=\\operatorname{mean}(MP_{ik})")),
          div(class = "pcds-estimation-callout", strong("Responsible reporting"), p("Do not label a non-mastered attribute as a misconception without additional evidence. Interpret cohort summaries with the attribute definitions, item coverage, Q-matrix evidence, model fit, and relevant instructional context."))
        )
      }
    })
  })
}
