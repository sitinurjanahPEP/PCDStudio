# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Advanced Psychometric Analysis Suite -- Research Edition
#
# Module Coverage:
# 1. Advanced Q-Matrix Diagnostics (Identifiability, Reachability, Sparsity)
# 2. Empirical Q-Matrix Validation (PVAF Method; de la Torre & Chiu, 2016)
# 3. Multi-Model Information Criteria, Akaike Weights, and Likelihood Ratio Tests
# 4. Classification Uncertainty & Reliability (Wang et al., 2015; Cui et al., 2012)
# 5. Attribute Co-Mastery Association & Correlation Analysis
# ==========================================================================

#' Advanced Structural Q-Matrix Diagnostics
#'
#' @description Evaluates attribute identifiability, matrix density, and item complexity.
#' @details
#' - **Identifiability Assumption**: A Q-matrix provides complete identifiability if it contains
#'   an identity submatrix I_K (or each attribute has at least one single-attribute item; Chiu et al., 2009).
#'   Without single-attribute items, attribute estimates can be confounded.
#' - **Density Index**: Proportion of non-zero entries: sum(Q) / (J * K).
#' - **Complexity Distribution**: Proportion of items measuring 1, 2, or >=3 attributes.
#'
#' @param Q Binary numeric or integer Q-matrix (J x K)
#' @param item_names Optional vector of item names
#' @param attr_names Optional vector of attribute names
#' @return A list with identifiability status, complexity table, and density metrics.
pcds_qmatrix_advanced_diagnostics <- function(Q, item_names = NULL, attr_names = NULL) {
  Q <- as.matrix(Q)
  storage.mode(Q) <- "integer"
  J <- nrow(Q)
  K <- ncol(Q)
  if (is.null(item_names)) item_names <- rownames(Q) %||% paste0("Item_", seq_len(J))
  if (is.null(attr_names)) attr_names <- colnames(Q) %||% paste0("A", seq_len(K))

  # Single-attribute indicators
  row_weights <- rowSums(Q)
  single_attr_idx <- which(row_weights == 1L)
  single_attr_rep <- rep(FALSE, K)
  single_item_map <- setNames(vector("list", K), attr_names)

  for (i in single_attr_idx) {
    k_idx <- which(Q[i, ] == 1L)
    single_attr_rep[k_idx] <- TRUE
    single_item_map[[k_idx]] <- c(single_item_map[[k_idx]], item_names[i])
  }

  is_identifiable <- all(single_attr_rep)

  ident_df <- data.frame(
    Attribute = attr_names,
    Single_Attribute_Items = vapply(seq_len(K), function(k) {
      items <- single_item_map[[k]]
      if (length(items) > 0) paste(items, collapse = ", ") else "None (Under-identified)"
    }, character(1)),
    Identified_Isolated = single_attr_rep,
    Total_Items_Measuring = as.integer(colSums(Q)),
    stringsAsFactors = FALSE
  )

  # Item complexity breakdown
  comp_counts <- table(factor(row_weights, levels = 1:max(c(row_weights, 3))))
  comp_df <- data.frame(
    Attributes_Required = paste(names(comp_counts), "Attribute(s)"),
    Item_Count = as.integer(comp_counts),
    Proportion = as.numeric(comp_counts) / J,
    stringsAsFactors = FALSE
  )

  # Density index
  density <- sum(Q) / (J * K)

  list(
    is_identifiable = is_identifiable,
    identifiability_table = ident_df,
    complexity_table = comp_df,
    density = round(density, 4),
    mean_attributes_per_item = round(mean(row_weights), 2),
    items_total = J,
    attributes_total = K
  )
}

#' Empirical Q-Matrix Validation via Proportion of Variance Accounted For (PVAF)
#'
#' @description Evaluates empirical support for item q-vectors and identifies potentially misspecified entries.
#' @details
#' - **Statistical Definition**: The PVAF method (de la Torre & Chiu, 2016) evaluates how much variance
#'   in an item's success probabilities across latent attribute classes is accounted for by each candidate q-vector.
#' - **Cutoff Rule**: A candidate q-vector is selected if its PVAF exceeds eps (default = 0.95), selecting the
#'   simplest vector that accounts for at least eps of the maximum variance.
#' - **Package Dependencies**: If GDINA is installed and a fitted GDINA object is supplied, uses `GDINA::Qval()`.
#'   Otherwise computes empirical variance extraction via the native CDM engine.
#'
#' @param fit A fitted CDM object (pcds_model_fit or GDINA)
#' @param eps Cutoff threshold for PVAF (default = 0.95)
#' @return A list with suggested Q-matrix, item-level PVAF evaluations, and modification flags.
pcds_empirical_qval <- function(fit, eps = 0.95, Q = NULL, X = NULL) {
  if (is.null(fit)) {
    return(NULL)
  }

  # Path A: GDINA::Qval if GDINA package is available
  if (!is.null(fit$raw_fit) && requireNamespace("GDINA", quietly = TRUE)) {
    qval_res <- tryCatch(
      {
        GDINA::Qval(fit$raw_fit, method = "PVAF", eps = eps)
      },
      error = function(e) NULL
    )

    if (!is.null(qval_res)) {
      sug_q <- tryCatch(GDINA::extract(qval_res, "sug.Q"), error = function(e) NULL)
      pvaf_tab <- tryCatch(as.data.frame(GDINA::extract(qval_res, "PVAF")), error = function(e) NULL)
      orig_q <- tryCatch(GDINA::extract(fit$raw_fit, "Q"), error = function(e) NULL)

      diff_items <- if (!is.null(sug_q) && !is.null(orig_q)) {
        which(rowSums(abs(sug_q - orig_q)) > 0)
      } else {
        integer(0)
      }

      return(list(
        engine = "GDINA::Qval",
        eps = eps,
        suggested_Q = sug_q,
        original_Q = orig_q,
        flagged_items = diff_items,
        pvaf_table = pvaf_tab,
        n_flagged = length(diff_items)
      ))
    }
  }

  # Path B: native empirical PVAF (de la Torre & Chiu, 2016).
  # [PATCH] The previous version computed PVAF from the fitted P_matrix, which already obeys the
  # current Q-matrix (so every item had PVAF = 1 and nothing could ever be flagged), and it printed
  # an invented PVAF value for flagged items. This version uses the empirical success probability of
  # every latent class, P_lj = sum_i post_il x_ij / sum_i post_il, weighted by the class proportions.
  fit_obj <- if (inherits(fit, "pcds_model_fit")) fit else fit$fit %||% fit
  if (is.null(fit_obj) || is.null(fit_obj$posterior) || is.null(fit_obj$patterns)) {
    return(NULL)
  }
  patterns <- fit_obj$patterns # L x K
  L <- nrow(patterns)
  K <- ncol(patterns)
  post <- fit_obj$posterior    # N x L
  w <- fit_obj$class_probabilities %||% colMeans(post)
  w <- w / sum(w)
  Q_cur <- Q %||% fit_obj$Q
  if (is.null(X)) X <- fit_obj$data
  if (is.null(X) || is.null(Q_cur)) {
    warning("Empirical PVAF needs the response data and the Q-matrix; supply X and Q.")
    return(NULL)
  }
  X <- data.matrix(as.data.frame(X))
  Q_cur <- data.matrix(as.data.frame(Q_cur))
  J <- ncol(X)
  item_names <- colnames(X) %||% paste0("Item_", seq_len(J))
  obs <- !is.na(X); X0 <- X; X0[!obs] <- 0
  P_sat <- crossprod(post, X0) / pmax(crossprod(post, obs * 1), 1e-10) # L x J empirical

  wvar <- function(p) { m <- sum(w * p); sum(w * (p - m)^2) }
  cand <- patterns[rowSums(patterns) > 0, , drop = FALSE]
  cand <- cand[order(rowSums(cand), -seq_len(nrow(cand))), , drop = FALSE]
  pvaf_of <- function(p, q) {
    tot <- wvar(p); if (tot < 1e-12) return(1)
    req <- which(q == 1L)
    g <- apply(patterns[, req, drop = FALSE], 1, paste, collapse = "")
    m <- tapply(w * p, g, sum) / tapply(w, g, sum)
    min(wvar(as.numeric(m[g])) / tot, 1)
  }

  item_eval <- data.frame(Item = item_names, Current_Q = character(J), Suggested_Q = character(J),
                          PVAF_Current = numeric(J), PVAF_Selected = numeric(J), Flagged = logical(J),
                          Recommendation = character(J), stringsAsFactors = FALSE)
  sug_Q_mat <- matrix(0L, nrow = J, ncol = K, dimnames = list(item_names, colnames(patterns)))
  for (j in seq_len(J)) {
    p_j <- P_sat[, j]
    pv <- apply(cand, 1, function(q) pvaf_of(p_j, q))
    ok <- which(pv >= eps)
    if (length(ok)) {
      k_min <- min(rowSums(cand[ok, , drop = FALSE]))
      pool <- ok[rowSums(cand[ok, , drop = FALSE]) == k_min]
      sel <- pool[which.max(pv[pool])]
    } else {
      sel <- which.max(pv)
    }
    q_sel <- as.integer(cand[sel, ])
    q_cur <- as.integer(Q_cur[j, ])
    sug_Q_mat[j, ] <- q_sel
    flagged <- !identical(q_cur, q_sel)
    item_eval$Current_Q[j] <- paste(q_cur, collapse = "")
    item_eval$Suggested_Q[j] <- paste(q_sel, collapse = "")
    item_eval$PVAF_Current[j] <- round(pvaf_of(p_j, q_cur), 3)
    item_eval$PVAF_Selected[j] <- round(pv[sel], 3)
    item_eval$Flagged[j] <- flagged
    item_eval$Recommendation[j] <- if (flagged) paste("Review attributes; suggested:", item_eval$Suggested_Q[j]) else "Retain current specification"
  }
  list(
    engine = "PCDS::Native_PVAF",
    eps = eps,
    suggested_Q = sug_Q_mat,
    original_Q = Q_cur,
    flagged_items = which(item_eval$Flagged),
    n_flagged = sum(item_eval$Flagged),
    evaluation_table = item_eval
  )
}

#' Classification Uncertainty and Accuracy Evaluation
#'
#' @description Computes person-level uncertainty metrics and test-level accuracy indices.
#' @details
#' - **Individual Classification Certainty**: Maximum posterior probability max_l P(alpha_l | X_i).
#'   Values >= 0.80 indicate strong classification evidence.
#' - **Posterior Margin**: P_max - P_second_max. Small margins indicate classification ambiguity.
#' - **Normalized Posterior Entropy**: - sum_l (P_il * ln P_il) / ln(L). Range [0, 1].
#'   0 = complete certainty; 1 = uniform uncertainty.
#' - **Pattern-Level Classification Accuracy (tau_pattern)**: Mean of max posterior probabilities
#'   across all examinees (Wang et al., 2015; Cui et al., 2012).
#' - **Attribute-Level Accuracy (tau_k)**: Mean of max(P_ik, 1 - P_ik) across all examinees.
#'
#' @param fit A fitted CDM model object
#' @return A list containing overall accuracy indices, attribute accuracy, and person-level uncertainty.
pcds_classification_uncertainty <- function(fit) {
  if (is.null(fit)) {
    return(NULL)
  }
  fit_obj <- if (inherits(fit, "pcds_model_fit")) fit else fit$fit %||% fit
  if (is.null(fit_obj) || is.null(fit_obj$posterior)) {
    return(NULL)
  }

  post <- fit_obj$posterior # N x L
  N <- nrow(post)
  L <- ncol(post)
  K <- as.integer(round(log2(L)))

  p_max <- apply(post, 1, max)

  # Calculate second highest posterior probability per person
  p_second <- vapply(seq_len(N), function(i) {
    s <- sort(post[i, ], decreasing = TRUE)
    if (length(s) >= 2) s[2] else 0
  }, numeric(1))

  p_margin <- p_max - p_second

  # Normalized Shannon Entropy
  denom_entropy <- max(log(L), 1e-8)
  entropy <- -rowSums(post * log(pmin(pmax(post, 1e-12), 1))) / denom_entropy
  entropy <- pmin(pmax(entropy, 0), 1)

  # Test-level Accuracy Indices
  tau_pattern <- mean(p_max)
  mean_entropy <- mean(entropy)
  mean_margin <- mean(p_margin)

  # Attribute-level Accuracy
  mp <- fit_obj$mp %||% (post %*% generate_attribute_patterns(K))
  attr_names <- colnames(mp) %||% paste0("A", seq_len(K))
  colnames(mp) <- attr_names

  tau_k <- colMeans(pmax(mp, 1 - mp))
  attr_acc_df <- data.frame(
    Attribute = attr_names,
    Classification_Accuracy = round(tau_k, 4),
    Mean_Mastery_Probability = round(colMeans(mp), 4),
    Mastery_Prevalence = round(colMeans(fit_obj$map %||% (mp >= 0.5)), 4),
    stringsAsFactors = FALSE
  )

  # Individual Uncertainty Table
  person_df <- data.frame(
    Respondent = seq_len(N),
    Max_Posterior = round(p_max, 4),
    Second_Posterior = round(p_second, 4),
    Certainty_Margin = round(p_margin, 4),
    Normalized_Entropy = round(entropy, 4),
    Certainty_Level = ifelse(p_max >= 0.80 & entropy <= 0.35, "High Certainty",
      ifelse(p_max >= 0.50, "Moderate Certainty", "High Uncertainty (Ambiguous)")
    ),
    stringsAsFactors = FALSE
  )

  uncertain_count <- sum(person_df$Certainty_Level == "High Uncertainty (Ambiguous)")

  overall_summary <- data.frame(
    Metric = c(
      "Pattern-Level Classification Accuracy (tau_pattern)",
      "Mean Attribute-Level Accuracy (mean tau_k)",
      "Mean Posterior Certainty (P_max)",
      "Mean Certainty Margin (P_max - P_2nd)",
      "Mean Normalized Posterior Entropy",
      "Ambiguous Examinees Count (P_max < .50)",
      "Ambiguous Examinees Percentage"
    ),
    Value = c(
      sprintf("%.3f", tau_pattern),
      sprintf("%.3f", mean(tau_k)),
      sprintf("%.3f", mean(p_max)),
      sprintf("%.3f", mean_margin),
      sprintf("%.3f", mean_entropy),
      as.character(uncertain_count),
      sprintf("%.1f%%", (uncertain_count / N) * 100)
    ),
    stringsAsFactors = FALSE
  )

  list(
    summary = overall_summary,
    attribute_accuracy = attr_acc_df,
    person_uncertainty = person_df,
    tau_pattern = tau_pattern,
    mean_entropy = mean_entropy,
    n_uncertain = uncertain_count
  )
}

#' Attribute Co-Mastery Correlation & Association Analysis
#'
#' @description Computes pairwise phi-correlations and joint mastery rates between attributes.
#' @param map_matrix N x K binary matrix of MAP attribute classifications
#' @return A list with the correlation matrix and pairwise co-mastery percentages.
pcds_attribute_correlation <- function(map_matrix) {
  if (is.null(map_matrix)) {
    return(NULL)
  }
  X <- as.matrix(map_matrix)
  storage.mode(X) <- "numeric"
  K <- ncol(X)
  attr_names <- colnames(X) %||% paste0("A", seq_len(K))
  colnames(X) <- attr_names

  cor_mat <- tryCatch(cor(X), error = function(e) matrix(NA, K, K))
  colnames(cor_mat) <- attr_names
  rownames(cor_mat) <- attr_names

  # Pairwise co-mastery proportions
  co_mastery <- matrix(0, nrow = K, ncol = K, dimnames = list(attr_names, attr_names))
  for (i in seq_len(K)) {
    for (j in seq_len(K)) {
      co_mastery[i, j] <- mean(X[, i] == 1 & X[, j] == 1)
    }
  }

  list(
    correlation_matrix = round(cor_mat, 3),
    co_mastery_matrix = round(co_mastery, 3)
  )
}

#' Multi-Model Comparison & Likelihood Ratio Testing
#'
#' @description Compares competing CDM models via Information Criteria, Akaike weights, and LRT tests.
#' @details
#' - **Akaike Weights (w_AIC)**: Represents the conditional probability that model m is the best
#'   approximating model among the candidate set (Burnham & Anderson, 2002).
#'   w_m = exp(-0.5 * Delta_AIC_m) / sum(exp(-0.5 * Delta_AIC)).
#' - **BIC Weights (w_BIC)**: Represents posterior model probabilities given uniform model priors.
#'
#' @param models_list Named list of pcds_model_fit objects
#' @return A formatted comparison data frame.
pcds_model_comparison_table <- function(models_list) {
  if (is.null(models_list) || length(models_list) == 0) {
    return(data.frame())
  }

  mod_names <- names(models_list)
  if (is.null(mod_names) || any(mod_names == "")) {
    mod_names <- vapply(seq_along(models_list), function(i) models_list[[i]]$model %||% paste0("Model_", i), character(1))
  }

  dev_vals <- vapply(models_list, function(f) as.numeric(f$deviance %||% NA_real_), numeric(1))
  npar_vals <- vapply(models_list, function(f) as.integer(f$npar %||% NA_integer_), integer(1))
  aic_vals <- vapply(models_list, function(f) as.numeric(f$AIC %||% NA_real_), numeric(1))
  bic_vals <- vapply(models_list, function(f) as.numeric(f$BIC %||% NA_real_), numeric(1))
  caic_vals <- vapply(models_list, function(f) as.numeric(f$CAIC %||% NA_real_), numeric(1))
  sabic_vals <- vapply(models_list, function(f) as.numeric(f$SABIC %||% NA_real_), numeric(1))
  conv_vals <- vapply(models_list, function(f) if (isTRUE(f$converged)) "Yes" else "No", character(1))
  iter_vals <- vapply(models_list, function(f) f$n_iter %||% NA_integer_, integer(1))

  # Delta AIC and Akaike weights
  valid_aic <- aic_vals[!is.na(aic_vals)]
  min_aic <- if (length(valid_aic) > 0) min(valid_aic) else NA_real_
  delta_aic <- if (!is.na(min_aic)) aic_vals - min_aic else rep(NA_real_, length(models_list))
  w_aic <- if (!is.na(min_aic)) exp(-0.5 * delta_aic) / sum(exp(-0.5 * delta_aic)) else rep(NA_real_, length(models_list))

  # Delta BIC and BIC weights
  valid_bic <- bic_vals[!is.na(bic_vals)]
  min_bic <- if (length(valid_bic) > 0) min(valid_bic) else NA_real_
  delta_bic <- if (!is.na(min_bic)) bic_vals - min_bic else rep(NA_real_, length(models_list))
  w_bic <- if (!is.na(min_bic)) exp(-0.5 * delta_bic) / sum(exp(-0.5 * delta_bic)) else rep(NA_real_, length(models_list))

  # Ranks
  rank_aic <- if (!is.na(min_aic)) rank(aic_vals) else rep(NA_integer_, length(models_list))
  rank_bic <- if (!is.na(min_bic)) rank(bic_vals) else rep(NA_integer_, length(models_list))

  data.frame(
    Model = mod_names,
    Converged = conv_vals,
    Deviance = round(dev_vals, 2),
    Npar = npar_vals,
    AIC = round(aic_vals, 2),
    Delta_AIC = round(delta_aic, 2),
    AIC_Weight = round(w_aic, 3),
    Rank_AIC = as.integer(rank_aic),
    BIC = round(bic_vals, 2),
    Delta_BIC = round(delta_bic, 2),
    BIC_Weight = round(w_bic, 3),
    Rank_BIC = as.integer(rank_bic),
    CAIC = round(caic_vals, 2),
    SABIC = round(sabic_vals, 2),
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# PHASE II & PHASE III: ADVANCED Q-MATRIX LAB & VISUALIZATION ENGINE
# ==============================================================================

#' Difference and Concordance Analysis Between Two Q-Matrices
#'
#' @param orig_Q Baseline or specified Q-matrix (J x K)
#' @param new_Q Modified or suggested Q-matrix (J x K)
#' @return A list containing difference matrix, discrepancy items, concordance rate, and modifications.
pcds_qmatrix_diff <- function(orig_Q, new_Q) {
  if (is.null(orig_Q) || is.null(new_Q)) {
    return(NULL)
  }
  orig <- as.matrix(orig_Q)
  storage.mode(orig) <- "integer"
  new <- as.matrix(new_Q)
  storage.mode(new) <- "integer"
  if (!identical(dim(orig), dim(new))) {
    return(NULL)
  }

  J <- nrow(orig)
  K <- ncol(orig)
  item_names <- rownames(orig) %||% rownames(new) %||% paste0("Item_", seq_len(J))
  attr_names <- colnames(orig) %||% colnames(new) %||% paste0("A", seq_len(K))

  diff_mat <- new - orig # +1: added, -1: removed, 0: unchanged
  dimnames(diff_mat) <- list(item_names, attr_names)

  disc_idx <- which(rowSums(abs(diff_mat)) > 0)
  total_cells <- J * K
  matching_cells <- sum(diff_mat == 0)
  concordance_rate <- matching_cells / total_cells

  discrepancies <- if (length(disc_idx) > 0) {
    data.frame(
      Item = item_names[disc_idx],
      Original_Vector = apply(orig[disc_idx, , drop = FALSE], 1, paste, collapse = ""),
      Suggested_Vector = apply(new[disc_idx, , drop = FALSE], 1, paste, collapse = ""),
      Added_Attributes = vapply(disc_idx, function(i) {
        adds <- attr_names[diff_mat[i, ] == 1]
        if (length(adds) > 0) paste(adds, collapse = ", ") else "None"
      }, character(1)),
      Removed_Attributes = vapply(disc_idx, function(i) {
        rems <- attr_names[diff_mat[i, ] == -1]
        if (length(rems) > 0) paste(rems, collapse = ", ") else "None"
      }, character(1)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(Message = "Both Q-matrix specifications are 100% concordant (identical).", stringsAsFactors = FALSE)
  }

  list(
    diff_matrix = diff_mat,
    discrepancy_table = discrepancies,
    discrepancy_items = disc_idx,
    n_discrepancies = length(disc_idx),
    n_added = sum(diff_mat == 1),
    n_removed = sum(diff_mat == -1),
    concordance_rate = round(concordance_rate, 4),
    concordance_pct = paste0(round(concordance_rate * 100, 1), "%")
  )
}

#' Render Interactive and Publication-Ready Q-Matrix Heatmap (SVG)
#'
#' @param Q Binary Q-matrix (J x K)
#' @param item_names Optional row labels
#' @param attr_names Optional column labels
#' @param diff_matrix Optional difference matrix (+1 added, -1 removed)
#' @return SVG string
pcds_render_qmatrix_heatmap_svg <- function(Q, item_names = NULL, attr_names = NULL, diff_matrix = NULL) {
  if (is.null(Q)) {
    return("<div class='text-muted p-3 text-center'>No Q-matrix available.</div>")
  }
  Q <- as.matrix(Q)
  storage.mode(Q) <- "integer"
  J <- nrow(Q)
  K <- ncol(Q)
  if (is.null(item_names)) item_names <- rownames(Q) %||% paste0("Item_", seq_len(J))
  if (is.null(attr_names)) attr_names <- colnames(Q) %||% paste0("A", seq_len(K))

  cell_w <- max(min(round(480 / K), 70), 38)
  cell_h <- 28
  margin_l <- 95
  margin_t <- 60
  margin_r <- 75
  margin_b <- 50

  width <- margin_l + K * cell_w + margin_r
  height <- margin_t + J * cell_h + margin_b

  col_sums <- colSums(Q)
  row_sums <- rowSums(Q)

  svg_lines <- c(
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %d %d' style='width:100%%; max-width:%dpx; height:auto; font-family:-apple-system, BlinkMacSystemFont, Segoe UI, Roboto, sans-serif;'>",
      width, height, width
    ),
    "<defs>",
    "  <style>",
    "    .cell { stroke: #CBD5E1; stroke-width: 1px; transition: opacity 0.15s ease; }",
    "    .cell:hover { opacity: 0.82; cursor: pointer; stroke: #0F1E36; stroke-width: 2px; }",
    "    .lbl { font-size: 11px; fill: #475569; font-weight: 600; }",
    "    .hdr { font-size: 12px; fill: #0F1E36; font-weight: 750; letter-spacing: -0.2px; }",
    "    .txt { font-size: 11.5px; font-weight: 700; text-anchor: middle; dominant-baseline: central; }",
    "  </style>",
    "</defs>",
    sprintf("<rect width='%d' height='%d' fill='#FFFFFF' rx='8'/>", width, height)
  )

  # Column headers
  for (k in seq_len(K)) {
    cx <- margin_l + (k - 0.5) * cell_w
    svg_lines <- c(
      svg_lines,
      sprintf("<text x='%.1f' y='%d' class='hdr' text-anchor='middle'>%s</text>", cx, margin_t - 24, attr_names[k]),
      sprintf("<text x='%.1f' y='%d' class='lbl' text-anchor='middle' font-size='10' fill='#64748B'>(n=%d)</text>", cx, margin_t - 8, col_sums[k])
    )
  }
  # Header for row totals
  svg_lines <- c(
    svg_lines,
    sprintf(
      "<text x='%.1f' y='%d' class='lbl' text-anchor='middle' font-size='10.5' font-weight='700' fill='#0F1E36'>Demand</text>",
      margin_l + K * cell_w + 36, margin_t - 14
    )
  )

  # Rows
  for (j in seq_len(J)) {
    cy <- margin_t + (j - 0.5) * cell_h
    # Item label on left
    svg_lines <- c(
      svg_lines,
      sprintf(
        "<text x='%d' y='%.1f' class='lbl' text-anchor='end' dominant-baseline='central'>%s</text>",
        margin_l - 12, cy, item_names[j]
      )
    )

    # Cells
    for (k in seq_len(K)) {
      x_pos <- margin_l + (k - 1) * cell_w
      y_pos <- margin_t + (j - 1) * cell_h
      val <- Q[j, k]

      diff_val <- if (!is.null(diff_matrix) && identical(dim(diff_matrix), dim(Q))) diff_matrix[j, k] else 0

      fill_col <- if (diff_val == 1) {
        "#059669"
      } # Added
      else if (diff_val == -1) {
        "#DC2626"
      } # Removed
      else if (val == 1) {
        "#0F1E36"
      } # Present
      else {
        "#F8FAFC"
      } # Absent

      txt_col <- if (diff_val != 0 || val == 1) "#FFFFFF" else "#94A3B8"
      txt_label <- if (diff_val == 1) "+1" else if (diff_val == -1) "-1" else as.character(val)
      tip_desc <- if (diff_val == 1) {
        "Suggested Addition (+1)"
      } else if (diff_val == -1) {
        "Suggested Removal (-1)"
      } else if (val == 1) "Required Attribute (1)" else "Not Required (0)"

      tooltip <- sprintf("<title>%s x %s: %s</title>", item_names[j], attr_names[k], tip_desc)

      svg_lines <- c(
        svg_lines,
        sprintf(
          "<rect x='%d' y='%d' width='%d' height='%d' fill='%s' class='cell'>%s</rect>",
          x_pos, y_pos, cell_w, cell_h, fill_col, tooltip
        ),
        sprintf(
          "<text x='%.1f' y='%.1f' fill='%s' class='txt' pointer-events='none'>%s</text>",
          x_pos + cell_w / 2, y_pos + cell_h / 2, txt_col, txt_label
        )
      )
    }

    # Row total badge on right
    badge_bg <- if (row_sums[j] == 1) "#EFF6FF" else if (row_sums[j] >= 3) "#FEF3C7" else "#F1F5F9"
    badge_fg <- if (row_sums[j] == 1) "#1D4ED8" else if (row_sums[j] >= 3) "#B45309" else "#475569"
    svg_lines <- c(
      svg_lines,
      sprintf(
        "<rect x='%.1f' y='%.1f' width='42' height='20' rx='4' fill='%s'/>",
        margin_l + K * cell_w + 15, cy - 10, badge_bg
      ),
      sprintf(
        "<text x='%.1f' y='%.1f' fill='%s' font-size='10' font-weight='700' text-anchor='middle' dominant-baseline='central'>%d attr</text>",
        margin_l + K * cell_w + 36, cy, badge_fg, row_sums[j]
      )
    )
  }

  # Legend footer
  leg_y <- margin_t + J * cell_h + 26
  svg_lines <- c(
    svg_lines,
    sprintf("<rect x='%d' y='%d' width='14' height='14' fill='#0F1E36' rx='3'/>", margin_l, leg_y - 7),
    sprintf("<text x='%d' y='%d' class='lbl'>1 = Required</text>", margin_l + 20, leg_y + 4),
    sprintf("<rect x='%d' y='%d' width='14' height='14' fill='#F8FAFC' stroke='#CBD5E1' rx='3'/>", margin_l + 115, leg_y - 7),
    sprintf("<text x='%d' y='%d' class='lbl'>0 = Not Required</text>", margin_l + 135, leg_y + 4)
  )
  if (!is.null(diff_matrix) && any(diff_matrix != 0)) {
    svg_lines <- c(
      svg_lines,
      sprintf("<rect x='%d' y='%d' width='14' height='14' fill='#059669' rx='3'/>", margin_l + 260, leg_y - 7),
      sprintf("<text x='%d' y='%d' class='lbl' fill='#059669'>+1 Suggested Addition</text>", margin_l + 280, leg_y + 4),
      sprintf("<rect x='%d' y='%d' width='14' height='14' fill='#DC2626' rx='3'/>", margin_l + 420, leg_y - 7),
      sprintf("<text x='%d' y='%d' class='lbl' fill='#DC2626'>-1 Suggested Removal</text>", margin_l + 440, leg_y + 4)
    )
  }

  svg_lines <- c(svg_lines, "</svg>")
  paste(svg_lines, collapse = "\n")
}

#' Render Attribute Coverage Bar Visualization (SVG)
pcds_render_attribute_coverage_svg <- function(Q, attr_names = NULL) {
  if (is.null(Q)) {
    return("")
  }
  Q <- as.matrix(Q)
  storage.mode(Q) <- "integer"
  K <- ncol(Q)
  J <- nrow(Q)
  if (is.null(attr_names)) attr_names <- colnames(Q) %||% paste0("A", seq_len(K))

  col_sums <- colSums(Q)
  max_val <- max(c(col_sums, 1))

  # Single attribute items
  row_sums <- rowSums(Q)
  singles <- vapply(seq_len(K), function(k) sum(row_sums == 1 & Q[, k] == 1), integer(1))

  w <- 540
  row_h <- 34
  h <- 40 + K * row_h + 30

  svg <- c(
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %d %d' style='width:100%%; max-width:%dpx; height:auto; font-family:-apple-system, BlinkMacSystemFont, Segoe UI, sans-serif;'>",
      w, h, w
    ),
    sprintf("<rect width='%d' height='%d' fill='#FFFFFF' rx='6'/>", w, h),
    "<text x='15' y='25' font-size='12' font-weight='750' fill='#0F1E36'>Cognitive Attribute Saturation (Items Measuring Each Attribute)</text>"
  )

  for (k in seq_len(K)) {
    y <- 45 + (k - 1) * row_h
    bar_w <- round((col_sums[k] / max_val) * 300)
    has_anchor <- singles[k] > 0

    anchor_badge <- if (has_anchor) {
      sprintf("<tspan fill='#059669' font-weight='700'> [I_K Anchor: %d]</tspan>", singles[k])
    } else {
      "<tspan fill='#DC2626' font-weight='700'> [Under-Identified]</tspan>"
    }

    svg <- c(
      svg,
      sprintf("<text x='15' y='%d' font-size='11' font-weight='600' fill='#334155'>%s%s</text>", y + 14, attr_names[k], anchor_badge),
      sprintf("<rect x='210' y='%d' width='300' height='16' fill='#F1F5F9' rx='3'/>", y),
      sprintf(
        "<rect x='210' y='%d' width='%d' height='16' fill='%s' rx='3'/>",
        y, max(bar_w, 2), if (has_anchor) "#1E3A5F" else "#D97706"
      ),
      sprintf(
        "<text x='%d' y='%d' font-size='10.5' font-weight='700' fill='#0F1E36'>%d items (%d%%)</text>",
        215 + bar_w + 6, y + 12, col_sums[k], round((col_sums[k] / J) * 100)
      )
    )
  }

  svg <- c(svg, "</svg>")
  paste(svg, collapse = "\n")
}


#' Render Convergence Trajectory Chart (SVG)
#'
#' @description Generates an interactive SVG line chart of log-likelihood trajectory
#' across EM iterations to visually confirm convergence monotonicity and stability.
#' @param fit A fitted CDM model object (pcds_model_fit)
#' @return SVG string
pcds_render_convergence_trajectory_svg <- function(fit) {
  if (is.null(fit)) {
    return("<div class='text-muted p-4 text-center'>No model calibrated.</div>")
  }
  ll_hist <- fit$logLik_history %||% numeric(0)
  if (length(ll_hist) < 2) {
    return("<div class='p-3 text-muted border rounded bg-light text-center small'>Convergence trajectory tracking is available for native EM calibrated models.</div>")
  }

  n_pts <- length(ll_hist)
  min_ll <- min(ll_hist)
  max_ll <- max(ll_hist)
  ll_range <- max(max_ll - min_ll, 1e-4)

  w <- 560
  h <- 180
  m_l <- 65
  m_r <- 35
  m_t <- 35
  m_b <- 35
  plot_w <- w - m_l - m_r
  plot_h <- h - m_t - m_b

  pts_x <- m_l + ((seq_len(n_pts) - 1) / max(n_pts - 1, 1)) * plot_w
  pts_y <- m_t + plot_h * (1 - (ll_hist - min_ll) / ll_range)

  poly_pts <- paste(sprintf("%.1f,%.1f", pts_x, pts_y), collapse = " ")

  svg <- c(
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %d %d' style='width:100%%; max-width:%dpx; height:auto; font-family:-apple-system, BlinkMacSystemFont, Segoe UI, sans-serif;'>",
      w, h, w
    ),
    sprintf("<rect width='%d' height='%d' fill='#FFFFFF' rx='6'/>", w, h),
    sprintf("<text x='15' y='22' font-size='12' font-weight='750' fill='#0F1E36'>Log-Likelihood Convergence Trajectory (%s \u2014 %d Iterations)</text>", fit$model %||% "CDM", n_pts),
    # Axes
    sprintf("<line x1='%d' y1='%d' x2='%d' y2='%d' stroke='#CBD5E1' stroke-width='1'/>", m_l, m_t + plot_h, m_l + plot_w, m_t + plot_h),
    sprintf("<line x1='%d' y1='%d' x2='%d' y2='%d' stroke='#CBD5E1' stroke-width='1'/>", m_l, m_t, m_l, m_t + plot_h),
    # Labels
    sprintf("<text x='%d' y='%.1f' font-size='9' fill='#64748B' text-anchor='end'>%.1f</text>", m_l - 6, m_t + plot_h + 3, min_ll),
    sprintf("<text x='%d' y='%.1f' font-size='9' fill='#64748B' text-anchor='end'>%.1f</text>", m_l - 6, m_t + 3, max_ll),
    sprintf("<text x='%d' y='%d' font-size='9.5' fill='#64748B' text-anchor='middle'>Iter 1</text>", m_l, m_t + plot_h + 16),
    sprintf("<text x='%d' y='%d' font-size='9.5' fill='#64748B' text-anchor='middle'>Iter %d</text>", as.integer(m_l + plot_w), as.integer(m_t + plot_h + 16), as.integer(n_pts)),
    # Polyline
    sprintf("<polyline fill='none' stroke='#2563EB' stroke-width='2' points='%s'/>", poly_pts)
  )

  # Draw circles on points (sparse if n_pts > 40)
  step_draw <- max(1, round(n_pts / 30))
  for (i in seq(1, n_pts, by = step_draw)) {
    svg <- c(
      svg,
      sprintf("<circle cx='%.1f' cy='%.1f' r='3.5' fill='#0F1E36' stroke='#FFFFFF' stroke-width='1'>", pts_x[i], pts_y[i]),
      sprintf("<title>Iter %d: ln L = %.4f</title></circle>", i, ll_hist[i])
    )
  }

  svg <- c(svg, "</svg>")
  paste(svg, collapse = "\n")
}


#' Render Item Difficulty Spectrum Plot (SVG)
pcds_render_difficulty_spectrum_svg <- function(item_stats) {
  if (is.null(item_stats) || nrow(item_stats) == 0) {
    return("")
  }
  df <- as.data.frame(item_stats)
  p_col <- if ("Difficulty_P" %in% names(df)) "Difficulty_P" else "P_Value"
  if (!p_col %in% names(df)) {
    return("")
  }

  p_vals <- as.numeric(df[[p_col]])
  item_lbls <- df$Item %||% paste0("I", seq_along(p_vals))
  J <- length(p_vals)

  w <- 560
  h <- 160
  margin_l <- 45
  margin_r <- 30
  margin_t <- 35
  margin_b <- 35
  plot_w <- w - margin_l - margin_r
  plot_h <- h - margin_t - margin_b

  svg <- c(
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %d %d' style='width:100%%; max-width:%dpx; height:auto; font-family:-apple-system, BlinkMacSystemFont, Segoe UI, sans-serif;'>",
      w, h, w
    ),
    sprintf("<rect width='%d' height='%d' fill='#FFFFFF' rx='6'/>", w, h),
    "<text x='15' y='22' font-size='12' font-weight='750' fill='#0F1E36'>Item Difficulty Spectrum (Proportion Correct p)</text>",
    # Optimal psychometric zone [0.20, 0.80]
    sprintf(
      "<rect x='%d' y='%d' width='%d' height='%.1f' fill='#EFF6FF' opacity='0.7'/>",
      margin_l, margin_t + plot_h * (1 - 0.80), plot_w, plot_h * 0.60
    ),
    sprintf(
      "<text x='%d' y='%d' font-size='9.5' fill='#2563EB' font-weight='600'>Optimal Psychometric Range (0.20 - 0.80)</text>",
      margin_l + 10, margin_t + plot_h * (1 - 0.80) + 12
    ),
    # Grid lines at 0.0, 0.5, 1.0
    sprintf(
      "<line x1='%d' y1='%d' x2='%d' y2='%d' stroke='#CBD5E1' stroke-width='1'/>",
      margin_l, margin_t + plot_h, margin_l + plot_w, margin_t + plot_h
    ),
    sprintf(
      "<line x1='%d' y1='%.1f' x2='%d' y2='%.1f' stroke='#E2E8F0' stroke-dasharray='4,4'/>",
      margin_l, margin_t + plot_h * 0.5, margin_l + plot_w, margin_t + plot_h * 0.5
    ),
    sprintf("<text x='%d' y='%d' font-size='9' fill='#64748B' text-anchor='end'>0.0</text>", margin_l - 6, margin_t + plot_h + 3),
    sprintf("<text x='%d' y='%.1f' font-size='9' fill='#64748B' text-anchor='end'>0.5</text>", margin_l - 6, margin_t + plot_h * 0.5 + 3),
    sprintf("<text x='%d' y='%d' font-size='9' fill='#64748B' text-anchor='end'>1.0</text>", margin_l - 6, margin_t + 3)
  )

  # Plot dots
  dx <- plot_w / max(J - 1, 1)
  for (j in seq_len(J)) {
    cx <- margin_l + (j - 1) * dx
    p_val <- min(max(p_vals[j], 0), 1)
    cy <- margin_t + plot_h * (1 - p_val)
    dot_col <- if (p_val < 0.20 || p_val > 0.80) "#D97706" else "#0F1E36"

    svg <- c(
      svg,
      sprintf("<circle cx='%.1f' cy='%.1f' r='4.5' fill='%s' stroke='#FFFFFF' stroke-width='1.5'>", cx, cy, dot_col),
      sprintf("<title>%s: p = %.3f</title></circle>", item_lbls[j], p_val)
    )
  }

  svg <- c(svg, "</svg>")
  paste(svg, collapse = "\n")
}


#' Render Model Comparative Fit Chart (SVG)
pcds_render_model_comparison_svg <- function(models_list) {
  if (is.null(models_list) || length(models_list) == 0) {
    return("")
  }
  comp <- pcds_model_comparison_table(models_list)
  if (nrow(comp) == 0) {
    return("")
  }

  M <- nrow(comp)
  w <- 560
  h <- 40 + M * 38 + 25

  svg <- c(
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %d %d' style='width:100%%; max-width:%dpx; height:auto; font-family:-apple-system, BlinkMacSystemFont, Segoe UI, sans-serif;'>",
      w, h, w
    ),
    sprintf("<rect width='%d' height='%d' fill='#FFFFFF' rx='6'/>", w, h),
    "<text x='15' y='22' font-size='12' font-weight='750' fill='#0F1E36'>Akaike Weights & Relative Model Parsimony</text>"
  )

  for (i in seq_len(M)) {
    y <- 38 + (i - 1) * 38
    w_aic <- comp$AIC_Weight[i]
    is_best <- comp$Rank_AIC[i] == 1
    bar_w <- round(w_aic * 260)

    badge <- if (is_best) "<tspan fill='#059669' font-weight='700'> [Best Fit]</tspan>" else ""
    bar_col <- if (is_best) "#059669" else "#1E3A5F"

    svg <- c(
      svg,
      sprintf("<text x='15' y='%d' font-size='11' font-weight='600' fill='#334155'>%s%s</text>", y + 14, comp$Model[i], badge),
      sprintf("<rect x='160' y='%d' width='260' height='16' fill='#F1F5F9' rx='3'/>", y),
      sprintf("<rect x='160' y='%d' width='%d' height='16' fill='%s' rx='3'/>", y, max(bar_w, 2), bar_col),
      sprintf(
        "<text x='%d' y='%d' font-size='10.5' font-weight='700' fill='#0F1E36'>w(AIC)=%.3f (AIC=%.1f)</text>",
        165 + bar_w + 6, y + 12, w_aic, comp$AIC[i]
      )
    )
  }

  svg <- c(svg, "</svg>")
  paste(svg, collapse = "\n")
}

#' Global Model Fit & Bivariate Residual Diagnostics
#'
#' @description Computes global CDM fit indices including the M2* bivariate chi-square
#' approximation, RMSEA_2, and SRMSR (Standardized Root Mean Square Residual),
#' and diagnoses local dependence (LD) across all J*(J-1)/2 item pairs.
#' @param fit Fitted CDM object (pcds_model_fit)
#' @param X Empirical or simulated binary response matrix (N x J)
#' @return List containing summary metrics dataframe, bivariate residuals table, and LD flags
pcds_global_fit <- function(fit, X = NULL) {
  if (is.null(fit)) return(NULL)
  P_mat <- fit$P_matrix # L x J
  if (is.null(P_mat)) return(NULL)

  J <- ncol(P_mat)
  L <- nrow(P_mat)
  N <- fit$nobs %||% if (!is.null(X)) nrow(X) else 300
  pi_c <- fit$class_probabilities %||% rep(1/L, L)
  item_names <- colnames(P_mat) %||% paste0("Item_", seq_len(J))

  if (is.null(X)) {
    p_exp <- as.vector(pi_c %*% P_mat)
    P2_exp <- matrix(0, nrow = J, ncol = J)
    for (l in seq_len(L)) {
      P2_exp <- P2_exp + pi_c[l] * (P_mat[l, ] %o% P_mat[l, ])
    }
    P2_obs <- P2_exp
    p_obs <- p_exp
  } else {
    X_mat <- as.matrix(X)
    p_obs <- colMeans(X_mat, na.rm = TRUE)
    p_exp <- as.vector(pi_c %*% P_mat)

    P2_obs <- matrix(0, nrow = J, ncol = J)
    for (j1 in 1:(J - 1)) {
      for (j2 in (j1 + 1):J) {
        val <- mean(X_mat[, j1] * X_mat[, j2], na.rm = TRUE)
        P2_obs[j1, j2] <- val
        P2_obs[j2, j1] <- val
      }
    }
    diag(P2_obs) <- p_obs

    P2_exp <- matrix(0, nrow = J, ncol = J)
    for (l in seq_len(L)) {
      P2_exp <- P2_exp + pi_c[l] * (P_mat[l, ] %o% P_mat[l, ])
    }
  }

  n_pairs <- choose(J, 2)
  pair_table <- data.frame(
    Item_1 = character(n_pairs),
    Item_2 = character(n_pairs),
    Obs_P12 = numeric(n_pairs),
    Exp_P12 = numeric(n_pairs),
    Resid_P12 = numeric(n_pairs),
    Obs_Cor = numeric(n_pairs),
    Exp_Cor = numeric(n_pairs),
    Resid_Cor = numeric(n_pairs),
    Abs_Resid_Cor = numeric(n_pairs),
    LD_Flag = character(n_pairs),
    stringsAsFactors = FALSE
  )

  idx <- 1
  sum_sq_res_cor <- 0
  m2_stat <- 0

  for (j1 in 1:(J - 1)) {
    for (j2 in (j1 + 1):J) {
      p12_o <- P2_obs[j1, j2]
      p12_e <- P2_exp[j1, j2]
      d_p12 <- p12_o - p12_e

      denom_o <- sqrt(max(p_obs[j1] * (1 - p_obs[j1]) * p_obs[j2] * (1 - p_obs[j2]), 1e-6))
      denom_e <- sqrt(max(p_exp[j1] * (1 - p_exp[j1]) * p_exp[j2] * (1 - p_exp[j2]), 1e-6))

      r_o <- (p12_o - p_obs[j1] * p_obs[j2]) / denom_o
      r_e <- (p12_e - p_exp[j1] * p_exp[j2]) / denom_e
      d_r <- r_o - r_e
      abs_dr <- abs(d_r)
      sum_sq_res_cor <- sum_sq_res_cor + d_r^2

      var_p12 <- max(p12_e * (1 - p12_e), 1e-4)
      m2_stat <- m2_stat + N * (d_p12^2) / var_p12

      pair_table$Item_1[idx] <- item_names[j1]
      pair_table$Item_2[idx] <- item_names[j2]
      pair_table$Obs_P12[idx] <- round(p12_o, 4)
      pair_table$Exp_P12[idx] <- round(p12_e, 4)
      pair_table$Resid_P12[idx] <- round(d_p12, 4)
      pair_table$Obs_Cor[idx] <- round(r_o, 3)
      pair_table$Exp_Cor[idx] <- round(r_e, 3)
      pair_table$Resid_Cor[idx] <- round(d_r, 3)
      pair_table$Abs_Resid_Cor[idx] <- round(abs_dr, 3)
      pair_table$LD_Flag[idx] <- if (abs_dr > 0.10) "Local Dependence (|r| > 0.10)" else "Independent"
      idx <- idx + 1
    }
  }

  srmsr <- sqrt(sum_sq_res_cor / n_pairs)
  df_m2 <- max(n_pairs + J - (fit$npar %||% (2 * J)), 1)
  p_m2 <- 1 - stats::pchisq(m2_stat, df = df_m2)
  rmsea_2 <- sqrt(max(0, (m2_stat - df_m2) / (N * df_m2)))

  summary_df <- data.frame(
    Statistic = c("SRMSR", "Bivariate_Pearson_X2", "df", "p_value", "RMSEA_biv", "Max_Bivariate_Residual", "LD_Pairs_Count"),
    Value = c(
      round(srmsr, 4),
      round(m2_stat, 2),
      df_m2,
      round(p_m2, 4),
      round(rmsea_2, 4),
      round(max(pair_table$Abs_Resid_Cor), 4),
      sum(pair_table$LD_Flag != "Independent")
    ),
    Interpretation = c(
      if (srmsr < 0.05) "Close Fit (< 0.05)" else if (srmsr < 0.08) "Acceptable Fit (< 0.08)" else "Poor Fit (>= 0.08)",
      "Diagonal Pearson bivariate residual sum (Unweighted heuristic; does not invert full Maydeu-Olivares C2 matrix)",
      "Nominal degrees of freedom: J(J-1)/2 + J - npar",
      if (p_m2 >= 0.05) "Fit supported under nominal df (p >= 0.05)" else "Significant residual discrepancy under nominal df (p < 0.05)",
      if (rmsea_2 < 0.05) "Close Fit (< 0.05)" else if (rmsea_2 < 0.08) "Acceptable Fit (< 0.08)" else "Poor Fit (>= 0.08)",
      paste("Maximum correlation discrepancy max |r_obs - r_exp|"),
      paste("Item pairs flagged for local dependence (residual > 0.10)")
    ),
    stringsAsFactors = FALSE
  )

  list(
    summary = summary_df,
    srmsr = srmsr,
    bivariate_pearson_x2 = m2_stat,
    m2 = m2_stat, # Backward compatibility
    df = df_m2,
    p_value = p_m2,
    rmsea_biv = rmsea_2,
    rmsea_2 = rmsea_2, # Backward compatibility
    bivariate_table = pair_table
  )
}

#' Verify Hierarchical Nesting of Cognitive Diagnostic Models
#'
#' @description Checks whether two CDM models are genuinely nested under identical link functions.
#' Valid pairs: DINA vs G-DINA, DINO vs G-DINA, A-CDM vs G-DINA (Identity link), and LLM vs LCDM (Logit link).
#' @param model_red Name of reduced model
#' @param model_full Name of full model
#' @return List with logical 'nested' and character 'reason'
pcds_check_nesting <- function(model_red, model_full) {
  if (is.null(model_red) || is.null(model_full)) return(list(nested = FALSE, reason = "Null model specification."))
  model_red <- as.character(model_red)
  model_full <- as.character(model_full)

  if (identical(model_red, model_full)) {
    return(list(nested = FALSE, reason = "Identical models cannot be compared via Likelihood Ratio Test."))
  }

  valid_pairs <- list(
    c("DINA", "G-DINA"),
    c("DINO", "G-DINA"),
    c("A-CDM", "G-DINA"),
    c("LLM", "LCDM")
  )

  is_nested <- any(vapply(valid_pairs, function(p) {
    identical(p[1], model_red) && identical(p[2], model_full)
  }, logical(1)))

  if (!is_nested) {
    reason <- if ((model_red %in% c("DINA", "DINO", "A-CDM", "G-DINA")) && (model_full %in% c("LLM", "LCDM"))) {
      sprintf("Non-nested link families: %s uses Identity link while %s uses Logit link. Compare via AIC/BIC and Akaike weights instead of LRT.", model_red, model_full)
    } else if ((model_red %in% c("LLM", "LCDM")) && (model_full %in% c("DINA", "DINO", "A-CDM", "G-DINA"))) {
      sprintf("Non-nested link families: %s uses Logit link while %s uses Identity link. Compare via AIC/BIC and Akaike weights instead of LRT.", model_red, model_full)
    } else if ((model_red == "DINA" && model_full == "DINO") || (model_red == "DINO" && model_full == "DINA")) {
      "DINA (conjunctive) and DINO (disjunctive) are competing non-nested models with identical dimensionality (npar). Compare via AIC/BIC."
    } else if ((model_red == "LCDM" && model_full == "G-DINA") || (model_red == "G-DINA" && model_full == "LCDM")) {
      "G-DINA and LCDM are both saturated models spanning identical unconstrained parameter dimensionality under different links. Not hierarchically nested; compare via AIC/BIC."
    } else {
      sprintf("Model '%s' is not formally nested within '%s'. LRT requires hierarchical parameter subset restriction under a shared link function.", model_red, model_full)
    }
    return(list(nested = FALSE, reason = reason))
  }

  list(nested = TRUE, reason = sprintf("Statistically valid nested pair: %s is nested within %s.", model_red, model_full))
}

#' Nested Model Likelihood Ratio Test (LRT)
#'
#' @description Conducts a formal Likelihood Ratio Test comparing two nested cognitive
#' diagnostic models (e.g. DINA vs G-DINA, A-CDM vs G-DINA, LLM vs LCDM).
#' @param fit_reduced Reduced (parsimonious) model fit object
#' @param fit_full Full (more general) model fit object
#' @return List with LRT chi-square, df difference, p-value, and scientific decision
pcds_nested_lrt <- function(fit_reduced, fit_full) {
  if (is.null(fit_reduced) || is.null(fit_full)) return(NULL)

  m_red <- fit_reduced$model %||% "Reduced"
  m_full <- fit_full$model %||% "Full"

  nest_check <- pcds_check_nesting(m_red, m_full)
  if (!isTRUE(nest_check$nested)) {
    return(list(
      valid = FALSE,
      reduced_model = m_red,
      full_model = m_full,
      message = nest_check$reason
    ))
  }

  ll_red <- fit_reduced$logLik %||% NA
  ll_full <- fit_full$logLik %||% NA
  df_red <- fit_reduced$npar %||% NA
  df_full <- fit_full$npar %||% NA

  if (is.na(ll_red) || is.na(ll_full) || is.na(df_red) || is.na(df_full)) {
    return(list(valid = FALSE, message = "Missing log-likelihood or npar estimates in model objects."))
  }

  delta_g2 <- max(0, 2 * (ll_full - ll_red))
  delta_df <- df_full - df_red

  if (delta_df <= 0) {
    return(list(
      valid = FALSE,
      message = sprintf("Full model (%s, df=%d) must have strictly more parameters than reduced model (%s, df=%d).", m_full, df_full, m_red, df_red)
    ))
  }

  p_val <- 1 - stats::pchisq(delta_g2, df = delta_df)

  decision <- if (p_val < 0.05) {
    sprintf("Full model (%s) provides statistically significant improvement over reduced model (%s) (Delta G2 = %.3f, df = %d, p = %.4f). Reject parsimonious model.", m_full, m_red, delta_g2, delta_df, p_val)
  } else {
    sprintf("No significant fit difference (Delta G2 = %.3f, df = %d, p = %.4f >= 0.05). Retain parsimonious model (%s) by Occam's razor.", delta_g2, delta_df, p_val, m_red)
  }

  # [PATCH] Caution based on the PCDStudio 1.0 simulation study: with N = 500 and low item
  # quality the Type I error of this test reached .19 (DINA vs G-DINA) and .47 (A-CDM vs G-DINA).
  n_obs <- fit_full$nobs %||% NA
  caution <- if (is.na(n_obs) || n_obs < 1000) {
    "Caution: with fewer than 1,000 examinees, and especially with low item quality, this likelihood ratio test can reject the reduced model too often. Confirm the choice with AIC/BIC and substantive judgment."
  } else NULL
  list(
    valid = TRUE,
    reduced_model = m_red,
    full_model = m_full,
    delta_G2 = round(delta_g2, 3),
    delta_df = delta_df,
    p_value = round(p_val, 4),
    decision = if (is.null(caution)) decision else paste(decision, caution),
    caution = caution
  )
}

