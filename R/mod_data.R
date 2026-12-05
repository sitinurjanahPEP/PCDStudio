# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Data Management & Psychometric Screening Module -- Research Edition
# ==========================================================================

simulate_dina_data <- function(n = 500, J = 20, K = 5,
                               guessing = 0.15, slipping = 0.10,
                               prevalence = 0.60, seed = 2026) {
  stopifnot(n >= 20, J >= K, K >= 2,
            guessing >= 0, guessing < 1,
            slipping >= 0, slipping < 1,
            guessing + slipping < 1,
            prevalence > 0, prevalence < 1)

  pcds_local_seed(seed)

  Q <- matrix(0L, nrow = J, ncol = K)
  for (k in seq_len(K)) Q[k, k] <- 1L
  if (J > K) {
    for (j in (K + 1):J) {
      n_req <- sample(seq_len(min(K, 3)), 1)
      Q[j, sample(seq_len(K), n_req)] <- 1L
    }
  }
  rownames(Q) <- paste0("Item_", seq_len(J))
  colnames(Q) <- paste0("A", seq_len(K))

  alpha <- matrix(
    rbinom(n * K, size = 1, prob = prevalence),
    nrow = n, ncol = K
  )
  colnames(alpha) <- colnames(Q)
  rownames(alpha) <- paste0("P", sprintf("%04d", seq_len(n)))

  eta <- matrix(0L, nrow = n, ncol = J)
  for (j in seq_len(J)) {
    required <- which(Q[j, ] == 1L)
    eta[, j] <- as.integer(rowSums(alpha[, required, drop = FALSE]) == length(required))
  }

  prob <- guessing + (1 - slipping - guessing) * eta
  X <- matrix(rbinom(n * J, size = 1, prob = as.vector(prob)),
              nrow = n, ncol = J)
  colnames(X) <- rownames(Q)
  rownames(X) <- rownames(alpha)

  list(
    data = as.data.frame(X, check.names = FALSE),
    Q = Q,
    alpha = alpha,
    parameters = list(
      generating_model = "DINA",
      sample_size = n, n_items = J, n_attributes = K,
      guessing = guessing, slipping = slipping,
      mastery_prevalence = prevalence, seed = seed
    )
  )
}

#' Generalized Cognitive Diagnostic Model Data Simulator
#'
#' @description Generates synthetic examinee response matrices and true latent attribute
#' profiles under any of the six supported CDM formulations (DINA, DINO, G-DINA, A-CDM, LLM, LCDM).
#'
#' @param n Sample size (examinees)
#' @param Q J x K Q-matrix
#' @param model Cognitive diagnostic model: "DINA", "DINO", "G-DINA", "A-CDM", "LLM", or "LCDM"
#' @param item_params Optional list of item parameters. If NULL, realistic parameters are generated.
#' @param prevalence Scalar or length-K vector of attribute mastery prevalences. Default 0.55.
#' @param seed Optional random seed for reproducible Monte Carlo simulation.
#' @return List with components: data, Q, alpha, P_true, item_params, parameters
simulate_cdm_data <- function(n = 500, Q, model = c("DINA", "DINO", "G-DINA", "A-CDM", "LLM", "LCDM"),
                              item_params = NULL, prevalence = 0.55, seed = NULL) {
  model <- match.arg(model)
  if (!is.null(seed)) pcds_local_seed(seed)

  Q <- as.matrix(Q)
  J <- nrow(Q)
  K <- ncol(Q)

  if (is.null(rownames(Q))) rownames(Q) <- paste0("Item_", seq_len(J))
  if (is.null(colnames(Q))) colnames(Q) <- paste0("A", seq_len(K))

  # Generate latent attribute profiles alpha (N x K)
  prev_vec <- if (length(prevalence) == 1) rep(prevalence, K) else rep_len(prevalence, K)
  alpha <- matrix(0L, nrow = n, ncol = K)
  for (k in seq_len(K)) {
    alpha[, k] <- rbinom(n, size = 1, prob = prev_vec[k])
  }
  colnames(alpha) <- colnames(Q)
  rownames(alpha) <- paste0("P", sprintf("%04d", seq_len(n)))

  # Generate or process item parameters
  P_true <- matrix(0, nrow = n, ncol = J)
  colnames(P_true) <- rownames(Q)
  rownames(P_true) <- rownames(alpha)
  generated_params <- list()

  for (j in seq_len(J)) {
    req_k <- which(Q[j, ] == 1L)
    K_j <- length(req_k)

    if (K_j == 0) {
      P_true[, j] <- 0.50
      next
    }

    sub_alpha <- alpha[, req_k, drop = FALSE]

    if (model == "DINA") {
      g_j <- if (!is.null(item_params$g)) item_params$g[j] else (0.12 + 0.08 * ((j %% 4) / 4))
      s_j <- if (!is.null(item_params$s)) item_params$s[j] else (0.08 + 0.06 * (((j + 1) %% 4) / 4))
      eta_j <- as.integer(rowSums(sub_alpha) == K_j)
      P_true[, j] <- g_j + (1 - s_j - g_j) * eta_j
      generated_params[[j]] <- list(g = g_j, s = s_j)

    } else if (model == "DINO") {
      g_j <- if (!is.null(item_params$g)) item_params$g[j] else (0.12 + 0.08 * ((j %% 4) / 4))
      s_j <- if (!is.null(item_params$s)) item_params$s[j] else (0.08 + 0.06 * (((j + 1) %% 4) / 4))
      eta_j <- as.integer(rowSums(sub_alpha) > 0)
      P_true[, j] <- g_j + (1 - s_j - g_j) * eta_j
      generated_params[[j]] <- list(g = g_j, s = s_j)

    } else if (model == "A-CDM") {
      # Baseline intercept and additive main effects
      d0 <- if (!is.null(item_params[[j]]$d0)) item_params[[j]]$d0 else 0.15
      d_main <- if (!is.null(item_params[[j]]$d_main)) item_params[[j]]$d_main else rep(0.70 / max(K_j, 1), K_j)
      p_vals <- d0 + as.vector(sub_alpha %*% d_main)
      P_true[, j] <- pmin(pmax(p_vals, 0.01), 0.99)
      generated_params[[j]] <- list(d0 = d0, d_main = d_main)

    } else if (model == "LLM") {
      # Baseline logit intercept and additive logit increments
      lam0 <- if (!is.null(item_params[[j]]$lam0)) item_params[[j]]$lam0 else -1.50
      lam_main <- if (!is.null(item_params[[j]]$lam_main)) item_params[[j]]$lam_main else rep(2.80 / max(K_j, 1), K_j)
      logit_vals <- lam0 + as.vector(sub_alpha %*% lam_main)
      P_true[, j] <- 1 / (1 + exp(-logit_vals))
      generated_params[[j]] <- list(lam0 = lam0, lam_main = lam_main)

    } else if (model == "LCDM") {
      # Saturated logit: intercept, all main effects, all pairwise & higher-order interactions
      lam0 <- if (!is.null(item_params[[j]]$lam0)) item_params[[j]]$lam0 else -1.50
      # Main effects
      lam_main <- if (!is.null(item_params[[j]]$lam_main)) item_params[[j]]$lam_main else rep(1.00, K_j)

      # Higher order interactions
      logit_vals <- rep(lam0, n)
      for (k_idx in seq_len(K_j)) {
        logit_vals <- logit_vals + lam_main[k_idx] * sub_alpha[, k_idx]
      }
      # Two-way interactions if K_j >= 2
      if (K_j >= 2) {
        comb2 <- utils::combn(seq_len(K_j), 2)
        for (c_idx in seq_len(ncol(comb2))) {
          k1 <- comb2[1, c_idx]; k2 <- comb2[2, c_idx]
          lam_2way <- if (!is.null(item_params[[j]]$lam_2way)) item_params[[j]]$lam_2way[c_idx] else 0.20
          logit_vals <- logit_vals + lam_2way * (sub_alpha[, k1] * sub_alpha[, k2])
        }
      }
      # Three-way interactions if K_j >= 3
      if (K_j >= 3) {
        comb3 <- utils::combn(seq_len(K_j), 3)
        for (c_idx in seq_len(ncol(comb3))) {
          k1 <- comb3[1, c_idx]; k2 <- comb3[2, c_idx]; k3 <- comb3[3, c_idx]
          lam_3way <- if (!is.null(item_params[[j]]$lam_3way)) item_params[[j]]$lam_3way[c_idx] else 0.15
          logit_vals <- logit_vals + lam_3way * (sub_alpha[, k1] * sub_alpha[, k2] * sub_alpha[, k3])
        }
      }
      # Four-way interaction if K_j >= 4
      if (K_j >= 4) {
        lam_4way <- if (!is.null(item_params[[j]]$lam_4way)) item_params[[j]]$lam_4way else 0.10
        logit_vals <- logit_vals + lam_4way * apply(sub_alpha[, seq_len(4)], 1, prod)
      }

      P_true[, j] <- 1 / (1 + exp(-logit_vals))
      generated_params[[j]] <- list(lam0 = lam0, lam_main = lam_main,
                                    lam_2way = if (K_j >= 2) lam_2way else numeric(0),
                                    lam_3way = if (K_j >= 3) lam_3way else numeric(0))

    } else if (model == "G-DINA") {
      # Saturated identity link
      d0 <- if (!is.null(item_params[[j]]$d0)) item_params[[j]]$d0 else 0.12
      d_main <- if (!is.null(item_params[[j]]$d_main)) item_params[[j]]$d_main else rep(0.50 / max(K_j, 1), K_j)
      p_vals <- d0 + as.vector(sub_alpha %*% d_main)
      if (K_j >= 2) {
        p_vals <- p_vals + 0.10 * apply(sub_alpha, 1, prod)
      }
      P_true[, j] <- pmin(pmax(p_vals, 0.01), 0.99)

      # Generate theoretical group probabilities for each reduced attribute category
      red_grid <- as.matrix(expand.grid(rep(list(c(0L, 1L)), K_j)))
      ord <- order(rowSums(red_grid), apply(red_grid, 1, paste, collapse = ""))
      red_grid <- red_grid[ord, , drop = FALSE]
      p_grp <- d0 + as.vector(red_grid %*% d_main)
      if (K_j >= 2) p_grp <- p_grp + 0.10 * apply(red_grid, 1, prod)
      p_grp <- pmin(pmax(p_grp, 0.01), 0.99)
      names(p_grp) <- apply(red_grid, 1, paste, collapse = "")

      generated_params[[j]] <- list(d0 = d0, d_main = d_main, P_group = p_grp)
    }
  }

  # Generate binary responses from Bernoulli(P_true)
  X <- matrix(rbinom(n * J, size = 1, prob = as.vector(P_true)), nrow = n, ncol = J)
  colnames(X) <- rownames(Q)
  rownames(X) <- rownames(alpha)

  list(
    data = as.data.frame(X, check.names = FALSE),
    Q = Q,
    alpha = alpha,
    P_true = P_true,
    item_params = generated_params,
    parameters = list(
      generating_model = model,
      sample_size = n, n_items = J, n_attributes = K,
      prevalence = prev_vec, seed = seed
    )
  )
}

pcds_item_descriptives <- function(dat) {
  if (is.null(dat) || ncol(dat) == 0 || nrow(dat) == 0) return(data.frame())
  X <- as.data.frame(dat)
  J <- ncol(X); N <- nrow(X)
  item_names <- names(X)

  p_vals <- numeric(J); sd_vals <- numeric(J); itc_vals <- numeric(J)
  valid_n <- numeric(J); miss_n <- numeric(J)

  for (j in seq_len(J)) {
    x_j <- X[[j]]
    valid_mask <- !is.na(x_j)
    v_n <- sum(valid_mask)
    valid_n[j] <- v_n
    miss_n[j] <- N - v_n
    if (v_n > 0) {
      p_vals[j] <- mean(x_j[valid_mask])
      sd_vals[j] <- if (v_n > 1) sd(x_j[valid_mask]) else 0
    }
    if (v_n >= 3 && sd_vals[j] > 0) {
      rest_score <- rowSums(X[valid_mask, -j, drop = FALSE], na.rm = TRUE)
      if (sd(rest_score) > 0) itc_vals[j] <- cor(x_j[valid_mask], rest_score)
    }
  }

  rating <- ifelse(is.na(itc_vals), "Undefined",
            ifelse(itc_vals >= 0.40, "Excellent (r >= .40)",
            ifelse(itc_vals >= 0.30, "Good (.30 - .39)",
            ifelse(itc_vals >= 0.20, "Fair (.20 - .29)", "Poor (r < .20)"))))

  data.frame(
    Item = item_names,
    Valid_N = as.integer(valid_n),
    Missing_N = as.integer(miss_n),
    Missing_Pct = paste0(round((miss_n / N) * 100, 1), "%"),
    Difficulty_P = round(p_vals, 3),
    SD = round(sd_vals, 3),
    Item_Total_Cor = round(itc_vals, 3),
    Discrimination = rating,
    stringsAsFactors = FALSE
  )
}

pcds_apply_preprocessing <- function(dat, policy = c("retain", "listwise", "zero_impute")) {
  policy <- match.arg(policy)
  X <- as.data.frame(dat)
  orig_n <- nrow(X)
  orig_na <- sum(is.na(X))

  if (policy == "listwise") {
    clean_dat <- X[complete.cases(X), , drop = FALSE]
    dropped <- orig_n - nrow(clean_dat)
    msg <- paste("Applied listwise deletion:", dropped, "examinees with missing responses excluded.", nrow(clean_dat), "complete examinees retained.")
    return(list(data = clean_dat, dropped = dropped, imputed = 0, message = msg, policy = policy))
  } else if (policy == "zero_impute") {
    clean_dat <- X
    clean_dat[is.na(clean_dat)] <- 0
    msg <- paste("Imputed", orig_na, "missing response cells as 0 (incorrect).")
    return(list(data = clean_dat, dropped = 0, imputed = orig_na, message = msg, policy = policy))
  } else {
    msg <- paste("Retaining all", orig_na, "missing responses as NA. MML-EM estimation will integrate over missing entries.")
    return(list(data = X, dropped = 0, imputed = 0, message = msg, policy = policy))
  }
}

data_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="page-intro",
      div(class="eyebrow","WORKFLOW 01"),
      h2("Data management & diagnostic screening"),
      p("Import empirical dichotomous response matrices, screen missingness and item statistics, or generate reproducible simulated benchmark data.")
    ),
    navset_card_tab(
      id = ns("data_tabs"),
      nav_panel(
        title = tagList(icon("database"), "Source & Response Validation"),
        fluidRow(
          column(5,
            pcds_card("Select data source", subtitle="Choose how to populate the research workspace", icon_name="database",
              radioButtons(ns("source"), NULL,
                choices = c("Upload empirical data" = "upload",
                            "Generate simulated data" = "simulate"),
                selected = "upload", inline = FALSE
              ),
              conditionalPanel(
                condition = sprintf("input['%s'] == 'upload'", ns("source")),
                fileInput(ns("file"), "Choose response file (.csv, .xlsx)", accept=c(".csv",".xlsx",".xls")),
                downloadButton(ns("template"), tagList(icon("file-arrow-down"), "Download CSV template"), class="btn btn-outline-primary btn-sm"),
                p(class="help-text mt-2","Format: rows = respondents; columns = items; values = numeric 0 or 1. Participant IDs must not be included.")
              ),
              conditionalPanel(
                condition = sprintf("input['%s'] == 'simulate'", ns("source")),
                div(class="sim-parameters",
                  numericInput(ns("n"), "Number of respondents (N)", 500, min=20, max=100000, step=50),
                  numericInput(ns("J"), "Number of items (J)", 20, min=2, max=200, step=1),
                  numericInput(ns("K"), "Number of attributes (K)", 5, min=2, max=20, step=1),
                  fluidRow(
                    column(6, numericInput(ns("guessing"), "Guessing (g)", 0.15, min=0, max=0.95, step=0.05)),
                    column(6, numericInput(ns("slipping"), "Slipping (s)", 0.10, min=0, max=0.95, step=0.05))
                  ),
                  numericInput(ns("prevalence"), "Attribute mastery prevalence", 0.60, min=0.05, max=0.95, step=0.05),
                  numericInput(ns("seed"), "Random seed", 2026, min=1, max=9999999, step=1),
                  actionButton(ns("simulate"), tagList(icon("wand-magic-sparkles"), "Generate simulated dataset"), class="btn btn-primary w-100"),
                  p(class="help-text mt-2","Generates responses under DINA with matched synthetic attributes and Q-matrix for software testing.")
                )
              ),
              uiOutput(ns("source_note"))
            ),
            pcds_card("Data validation screening", subtitle="Dichotomous response verification", icon_name="shield-halved",
              actionButton(ns("validate"), tagList(icon("circle-check"), "Validate response data"), class="btn btn-primary w-100 mb-2"),
              uiOutput(ns("validation_result"))
            )
          ),
          column(7,
            pcds_card("Response matrix preview", subtitle="Inspection of first 10 observed examinees", icon_name="table",
              DTOutput(ns("preview"))
            ),
            pcds_card("Dataset telemetry & parameters", subtitle="Descriptive matrix summary", icon_name="chart-simple",
              tableOutput(ns("summary")),
              uiOutput(ns("simulation_details"))
            )
          )
        )
      ),
      nav_panel(
        title = tagList(icon("list-check"), "Item Statistics & Screening"),
        pcds_card("Classical test theory item statistics", subtitle="Item difficulty p-values, standard deviations, and corrected item-total point-biserial correlations", icon_name="chart-column",
          DTOutput(ns("item_stats_table")),
          div(class="mt-3 pt-2 border-top d-flex justify-content-between align-items-center",
            span(class="text-muted small", "Difficulty P represents proportion correct. Item-Total Cor represents corrected point-biserial correlation with total rest score."),
            downloadButton(ns("download_item_stats"), tagList(icon("file-arrow-down"), "Export item statistics (CSV)"), class="btn btn-outline-primary btn-sm")
          )
        )
      ),
      nav_panel(
        title = tagList(icon("filter"), "Missingness & Preprocessing Decisions"),
        fluidRow(
          column(5,
            pcds_card("Data preprocessing policy", subtitle="Formalize handling of missing observations", icon_name="sliders",
              radioButtons(ns("na_policy"), "Missing Response Decision",
                choices = c("Retain missing entries as NA (Integrate via EM)" = "retain",
                            "Listwise deletion (Exclude incomplete examinees)" = "listwise",
                            "Impute missing responses as 0 (Incorrect)" = "zero_impute"),
                selected = "retain"
              ),
              actionButton(ns("apply_policy"), tagList(icon("check-double"), "Apply Preprocessing Decision"), class="btn btn-primary w-100 mt-2"),
              uiOutput(ns("preprocessing_audit_note"))
            ),
            pcds_notice("info", "Missingness assumption",
              "Cognitive diagnostic EM algorithms natively accommodate missing entries (Missing At Random / MAR) by omitting unobserved items from examinee likelihood products.")
          ),
          column(7,
            pcds_card("Data quality & anomaly screening", subtitle="Evaluation of missingness, duplicate response vectors, and extreme scores", icon_name="magnifying-glass-chart",
              uiOutput(ns("quality_telemetry")),
              tableOutput(ns("quality_summary_table"))
            )
          )
        )
      )
    )
  )
}

data_server <- function(id, state, input, session) {
  moduleServer(id, function(input, output, session) {
    sim_details <- reactiveVal(NULL)
    prep_audit_rv <- reactiveVal(NULL)

    observeEvent(input$file, {
      req(input$file)
      req(input$source == "upload")
      ext <- tools::file_ext(input$file$name) |> tolower()
      tryCatch({
        dat <- read_pcds_file(input$file$datapath, ext)
        state$data <- dat
        state$data_name <- input$file$name
        state$data_valid <- FALSE
        state$Q <- NULL
        state$q_valid <- FALSE
        state$q_validated <- FALSE
        state$fit <- NULL
        state$fit_model <- NULL
        state$fit_message <- NULL
        state$models <- list()
        sim_details(NULL)
        prep_audit_rv(NULL)
        showNotification("File imported. Run validation before continuing.", type="message")
      }, error=function(e) {
        state$data <- NULL
        showNotification(conditionMessage(e), type="error", duration=8)
      })
    })

    observeEvent(input$simulate, {
      req(input$source == "simulate")
      if (input$J < input$K) {
        showNotification("The number of items must be at least the number of attributes.", type="error")
        return()
      }
      if (input$guessing + input$slipping >= 1) {
        showNotification("Guessing plus slipping must be less than 1.", type="error")
        return()
      }
      tryCatch({
        sim <- simulate_dina_data(
          n=as.integer(input$n), J=as.integer(input$J), K=as.integer(input$K),
          guessing=input$guessing, slipping=input$slipping,
          prevalence=input$prevalence, seed=as.integer(input$seed)
        )
        state$data <- sim$data
        state$data_name <- paste0("Simulated_DINA_N", input$n, "_J", input$J, "_K", input$K)
        state$data_valid <- TRUE
        state$Q <- sim$Q
        state$q_valid <- TRUE
        state$q_validated <- FALSE
        state$fit <- NULL
        state$fit_model <- NULL
        state$fit_message <- NULL
        state$models <- list()
        state$attributes <- data.frame(
          code=colnames(sim$Q),
          name=paste("Simulated attribute", colnames(sim$Q)),
          definition="Synthetic attribute generated for software testing; replace with a theory-based operational definition for substantive research.",
          stringsAsFactors=FALSE
        )
        sim_details(sim$parameters)
        prep_audit_rv(NULL)
        showNotification("Simulated DINA dataset, attribute profiles, and matching Q-matrix generated.", type="message", duration=6)
      }, error=function(e) {
        showNotification(paste("Simulation failed:", conditionMessage(e)), type="error", duration=8)
      })
    })

    output$source_note <- renderUI({
      if (identical(input$source, "simulate")) {
        pcds_notice("warning","Simulation provenance",
          "Synthetic data are generated under the DINA model. This is useful for software testing and parameter-recovery studies, but it is not empirical evidence and should not be presented as real student data.")
      } else {
        pcds_notice("info","Empirical data",
          "Upload a respondent-by-item matrix. Keep participant identifiers and grouping variables in separate metadata files, not among item response columns.")
      }
    })

    output$preview <- renderDT({
      req(state$data)
      datatable(utils::head(state$data, 10), options=list(scrollX=TRUE, pageLength=5), rownames=FALSE)
    })

    output$summary <- renderTable({
      req(state$data)
      data.frame(
        Measure=c("Respondents","Items","Missing responses","Unique observed values"),
        Value=c(nrow(state$data), ncol(state$data), sum(is.na(state$data)),
                paste(sort(unique(na.omit(unlist(state$data)))), collapse=", "))
      )
    }, striped=TRUE, bordered=FALSE, spacing="s")

    output$simulation_details <- renderUI({
      p <- sim_details()
      if (is.null(p)) return(NULL)
      tagList(
        hr(),
        div(class="eyebrow","SIMULATION PARAMETERS"),
        div(class="info-row",span("Generating model",class="info-label"),strong(p$generating_model)),
        div(class="info-row",span("N / J / K",class="info-label"),strong(paste(p$sample_size,p$n_items,p$n_attributes,sep=" / "))),
        div(class="info-row",span("Guessing / slipping",class="info-label"),strong(paste(p$guessing,p$slipping,sep=" / "))),
        div(class="info-row",span("Mastery prevalence",class="info-label"),strong(p$mastery_prevalence)),
        div(class="info-row",span("Random seed",class="info-label"),strong(p$seed))
      )
    })

    observeEvent(input$validate, {
      req(state$data)
      result <- validate_binary_data(state$data)
      state$data_valid <- result$ok
      if (!result$ok) showNotification(result$message, type="error", duration=8)
      else showNotification(result$message, type="message")
    })

    output$validation_result <- renderUI({
      req(state$data)
      res <- validate_binary_data(state$data)
      if (isTRUE(state$data_valid) && res$ok) pcds_notice("success","Validation passed",res$message)
      else pcds_notice("warning","Validation required",res$message)
    })

    # ITEM STATISTICS TABLE
    output$item_stats_table <- renderDT({
      req(state$data)
      tab <- pcds_item_descriptives(state$data)
      datatable(tab, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })

    # DATA QUALITY & MISSINGNESS SCREENING
    output$quality_telemetry <- renderUI({
      req(state$data)
      X <- as.data.frame(state$data)
      N <- nrow(X); J <- ncol(X)
      total_cells <- N * J
      total_na <- sum(is.na(X))
      pct_na <- round((total_na / total_cells) * 100, 2)
      comp_cases <- sum(complete.cases(X))

      # Duplicate response vectors
      pats <- apply(X, 1, paste, collapse="")
      dup_count <- sum(duplicated(pats))

      fluidRow(
        column(4, div(class="metric-card", div(class="metric-label","Total Missing Cells"), div(class="metric-value", paste0(total_na, " (", pct_na, "%)")))),
        column(4, div(class="metric-card", div(class="metric-label","Complete Cases"), div(class="metric-value", paste0(comp_cases, " / ", N)))),
        column(4, div(class="metric-card", div(class="metric-label","Duplicate Patterns"), div(class="metric-value", dup_count)))
      )
    })

    output$quality_summary_table <- renderTable({
      req(state$data)
      X <- as.data.frame(state$data)
      tot_scores <- rowSums(X, na.rm = TRUE)
      data.frame(
        Screening_Indicator = c(
          "Complete Cases (No Missing Values)",
          "Incomplete Cases (>= 1 Missing)",
          "Examinees with Total Score = 0 (Zero Mastery)",
          "Examinees with Total Score = J (Perfect Score)",
          "Mean Raw Score",
          "Standard Deviation of Raw Scores"
        ),
        Value = c(
          as.character(sum(complete.cases(X))),
          as.character(sum(!complete.cases(X))),
          as.character(sum(tot_scores == 0)),
          as.character(sum(tot_scores == ncol(X))),
          sprintf("%.2f", mean(tot_scores)),
          sprintf("%.2f", sd(tot_scores))
        ),
        stringsAsFactors = FALSE
      )
    }, striped = TRUE, bordered = FALSE, spacing = "s")

    # PREPROCESSING DECISION
    observeEvent(input$apply_policy, {
      req(state$data)
      policy <- input$na_policy %||% "retain"
      prep_res <- pcds_apply_preprocessing(state$data, policy = policy)
      state$data <- prep_res$data
      if (prep_res$dropped > 0 || prep_res$imputed > 0) {
        state$fit <- NULL
        state$models <- list()
      }
      prep_audit_rv(prep_res$message)
      showNotification(prep_res$message, type = "message", duration = 8)
    })

    output$preprocessing_audit_note <- renderUI({
      msg <- prep_audit_rv()
      if (is.null(msg)) return(NULL)
      pcds_notice("success", "Decision Applied", msg)
    })

    output$template <- downloadHandler(
      filename=function() "pcds_response_template.csv",
      content=function(file) {
        template <- as.data.frame(matrix(0, nrow=5, ncol=5))
        names(template) <- paste0("Item_",1:5)
        write.csv(template, file, row.names=FALSE)
      }
    )

    output$download_item_stats <- downloadHandler(
      filename=function() "pcds_item_descriptive_statistics.csv",
      content=function(file) {
        tab <- if (!is.null(state$data)) pcds_item_descriptives(state$data) else data.frame()
        write.csv(tab, file, row.names=FALSE)
      }
    )
  })
}
