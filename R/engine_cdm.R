# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Psychometric CDM Estimation Engine -- Research Edition
# Psychometric CDM Estimation Engine -- Research Edition v2.0.0
# Core Models: DINA, DINO, G-DINA, A-CDM, LLM, LCDM
# ==========================================================================

#' Generate complete 2^K binary attribute pattern matrix
#' @param K Number of cognitive attributes
#' @return A (2^K x K) binary numeric matrix with attribute column names
generate_attribute_patterns <- function(K) {
  stopifnot(is.numeric(K), length(K) == 1, K >= 1)
  pats <- as.matrix(expand.grid(lapply(seq_len(K), function(x) c(0L, 1L))))
  colnames(pats) <- paste0("A", seq_len(K))
  # Order lexically: 000, 100, 010, 110, ... or by sum score
  ord <- order(rowSums(pats), apply(pats, 1, paste, collapse = ""))
  pats[ord, , drop = FALSE]
}

#' Native Marginal Maximum Likelihood Expectation-Maximization (MML-EM) Engine
#' Supports DINA, DINO, G-DINA, A-CDM, LLM, LCDM
#'
#' @param dat Respondent-by-item response matrix (0/1)
#' @param Q Item-by-attribute incidence matrix (0/1)
#' @param model Character: DINA, DINO, G-DINA, A-CDM, LLM, LCDM
#' @param max_iter Maximum EM iterations
#' @param tol Convergence tolerance on parameter change or relative log-likelihood
#' @param estimator Character: "regularized" (Beta(1.05, 1.05) MAP smoothing) or "mle" (pure empirical MLE)
#' @param conv_crit Convergence criterion: "both", "relative_loglik", or "param_change"
#' @param start_values Optional list with P_matrix and class_probabilities for warm starts
#' @return A standardized pcds_model_fit S3 object
pcds_native_em <- function(dat, Q, model = c("DINA", "DINO", "G-DINA", "A-CDM", "LLM", "LCDM"),
                           max_iter = 5000, tol = 1e-6,
                           estimator = c("mle", "regularized"),
                           conv_crit = c("both", "relative_loglik", "param_change"),
                           start_values = NULL, acdm_wls_iter = 0) {
  # acdm_wls_iter: [PATCH] number of initial EM iterations in which A-CDM uses the fast weighted
  # least-squares update (as in CDM::gdina's default) before switching to the exact ML M-step.
  # Used only as an alternative start path in multi-start estimation.
  model <- match.arg(model)
  estimator <- match.arg(estimator)
  conv_crit <- match.arg(conv_crit)

  X <- data.matrix(as.data.frame(dat))
  storage.mode(X) <- "numeric"
  Q <- data.matrix(as.data.frame(Q))
  storage.mode(Q) <- "integer"

  N <- nrow(X)
  J <- ncol(X)
  K <- ncol(Q)

  item_names <- colnames(X) %||% paste0("Item_", seq_len(J))
  attr_names <- colnames(Q) %||% paste0("A", seq_len(K))
  colnames(X) <- item_names
  colnames(Q) <- attr_names

  patterns <- generate_attribute_patterns(K)
  colnames(patterns) <- attr_names
  L <- nrow(patterns)

  # Initial probability matrix P_mat: L x J
  if (!is.null(start_values$P_matrix) && all(dim(start_values$P_matrix) == c(L, J))) {
    P_mat <- start_values$P_matrix
    p_alpha <- start_values$class_probabilities %||% rep(1 / L, L)
  } else {
    P_mat <- matrix(0.5, nrow = L, ncol = J)
    for (j in seq_len(J)) {
      req_k <- which(Q[j, ] == 1L)
      k_req <- max(length(req_k), 1)
      ratio <- rowSums(patterns[, req_k, drop = FALSE]) / k_req
      # [PATCH] start inside the model space (DINA/DINO starts were additive, so the first
      # M-step projection showed up as an apparent log-likelihood decrease)
      if (model == "DINA") ratio <- as.numeric(ratio == 1)
      if (model == "DINO") ratio <- as.numeric(ratio > 0)
      P_mat[, j] <- 0.20 + 0.60 * ratio
    }
    p_alpha <- rep(1 / L, L)
  }

  converged <- FALSE
  final_change <- 0
  n_iter <- 0

  # [PATCH] Precompute item-level reduced-pattern groupings once (they do not change across iterations)
  item_grp <- lapply(seq_len(J), function(j) {
    req_k <- which(Q[j, ] == 1L)
    if (length(req_k) == 0) req_k <- seq_len(K)
    red_pat <- patterns[, req_k, drop = FALSE]
    red_keys <- apply(red_pat, 1, paste, collapse = "")
    uniq_keys <- unique(red_keys)
    uniq_mat <- do.call(rbind, lapply(uniq_keys, function(k) as.integer(strsplit(k, "")[[1]])))
    list(req_k = req_k, red_pat = red_pat, red_keys = red_keys, uniq_keys = uniq_keys,
         grp = match(red_keys, uniq_keys), uniq_mat = uniq_mat)
  })
  has_na <- anyNA(X)
  acdm_delta <- vector("list", J)  # [PATCH] warm-start coefficients for the constrained A-CDM M-step
  llm_beta <- vector("list", J)    # [PATCH] warm-start coefficients for the bounded LLM M-step

  # History vectors for convergence monitoring
  loglik_hist <- numeric(max_iter)
  delta_hist <- numeric(max_iter)

  # Prior parameters for regularized estimator (Beta(1.05, 1.05) conjugate smoothing)
  prior_a <- if (estimator == "regularized") 0.05 else 0.0
  prior_b <- if (estimator == "regularized") 0.10 else 0.0

  for (iter in seq_len(max_iter)) {
    n_iter <- iter

    # E-STEP: Compute posterior P(alpha_l | X_i)
    # Log-likelihood conditional on alpha_l: N x L
    # Handles missing responses (NAs) by omitting them from person likelihood
    log_P <- log(pmin(pmax(P_mat, 1e-12), 1 - 1e-12))
    log_1mP <- log(pmin(pmax(1 - P_mat, 1e-12), 1 - 1e-12))

    X_clean <- X
    X_clean[is.na(X_clean)] <- 0
    weights_valid <- (!is.na(X)) * 1

    log_L <- X_clean %*% t(log_P) + ((1 - X_clean) * weights_valid) %*% t(log_1mP)

    log_joint <- log_L + matrix(log(pmin(pmax(p_alpha, 1e-12), 1)), nrow = N, ncol = L, byrow = TRUE)
    max_log <- apply(log_joint, 1, max)
    joint_exp <- exp(log_joint - max_log)
    post <- joint_exp / rowSums(joint_exp)

    # Current iteration log-likelihood
    iter_loglik <- sum(max_log + log(rowSums(joint_exp)))
    loglik_hist[iter] <- iter_loglik

    # Expected counts for each latent class
    I_l <- colSums(post)
    p_alpha_new <- if (estimator == "regularized") {
      (I_l + 0.05) / (N + 0.05 * L)
    } else {
      pmax(I_l, 1e-6) / sum(pmax(I_l, 1e-6))
    }

    # M-STEP: Update item parameters based on selected model
    P_mat_new <- matrix(0, nrow = L, ncol = J)

    # [PATCH] Expected counts for all items at once: L x J matrices
    R_all <- crossprod(post, X_clean)
    I_all <- if (has_na) crossprod(post, weights_valid) else matrix(I_l, nrow = L, ncol = J)

    for (j in seq_len(J)) {
      ig <- item_grp[[j]]
      req_k <- ig$req_k; red_pat <- ig$red_pat; red_keys <- ig$red_keys; uniq_keys <- ig$uniq_keys

      I_l_j <- I_all[, j]
      R_j <- R_all[, j]

      I_m <- as.vector(rowsum(I_l_j, ig$grp, reorder = TRUE))
      R_m <- as.vector(rowsum(R_j, ig$grp, reorder = TRUE))

      P_cell <- if (estimator == "regularized") {
        (R_m + prior_a) / (I_m + prior_b)
      } else {
        ifelse(I_m > 1e-6, R_m / I_m, 0.5)
      }
      P_cell <- pmin(pmax(P_cell, 1e-4), 1 - 1e-4)   # [PATCH] was [0.001, 0.999]

      if (model == "DINA") {
        # Deterministic Input, Noisy 'And' Gate
        eta_j <- as.integer(rowSums(red_pat) == length(req_k))
        idx0 <- which(eta_j == 0L)
        idx1 <- which(eta_j == 1L)

        I0 <- sum(I_l_j[idx0]); R0 <- sum(R_j[idx0])
        I1 <- sum(I_l_j[idx1]); R1 <- sum(R_j[idx1])

        g_j <- if (estimator == "regularized") (R0 + prior_a) / (I0 + prior_b) else (if (I0 > 1e-6) R0 / I0 else 0.15)
        s_j <- if (estimator == "regularized") 1 - (R1 + prior_a) / (I1 + prior_b) else (if (I1 > 1e-6) 1 - R1 / I1 else 0.10)
        g_j <- min(max(g_j, 1e-4), 1 - 1e-4)   # [PATCH] bound 1e-4 (as GDINA); 0.001 biased boundary items
        s_j <- min(max(s_j, 1e-4), 1 - 1e-4)

        # Monotonicity constraint g <= 1 - s. [PATCH] When violated, the constrained ML solution
        # is the pooled proportion (g = 1 - s); the old ad-hoc "midpoint - 0.01" adjustment was not
        # an ML step and could make the EM log-likelihood decrease.
        if (g_j > (1 - s_j)) {
          pooled <- min(max((R0 + R1) / max(I0 + I1, 1e-10), 1e-4), 1 - 1e-4)
          g_j <- pooled
          s_j <- 1 - pooled
        }
        P_mat_new[, j] <- g_j + (1 - s_j - g_j) * eta_j

      } else if (model == "DINO") {
        # Deterministic Input, Noisy 'Or' Gate
        omega_j <- as.integer(rowSums(red_pat) > 0L)
        idx0 <- which(omega_j == 0L)
        idx1 <- which(omega_j == 1L)

        I0 <- sum(I_l_j[idx0]); R0 <- sum(R_j[idx0])
        I1 <- sum(I_l_j[idx1]); R1 <- sum(R_j[idx1])

        g_j <- if (estimator == "regularized") (R0 + prior_a) / (I0 + prior_b) else (if (I0 > 1e-6) R0 / I0 else 0.15)
        s_j <- if (estimator == "regularized") 1 - (R1 + prior_a) / (I1 + prior_b) else (if (I1 > 1e-6) 1 - R1 / I1 else 0.10)
        g_j <- min(max(g_j, 1e-4), 1 - 1e-4)   # [PATCH] bound 1e-4 (as GDINA); 0.001 biased boundary items
        s_j <- min(max(s_j, 1e-4), 1 - 1e-4)

        if (g_j > (1 - s_j)) {  # [PATCH] constrained ML (pooled proportion), as for DINA
          pooled <- min(max((R0 + R1) / max(I0 + I1, 1e-10), 1e-4), 1 - 1e-4)
          g_j <- pooled
          s_j <- 1 - pooled
        }
        P_mat_new[, j] <- g_j + (1 - s_j - g_j) * omega_j

      } else if (model == "G-DINA") {
        # Unconstrained saturated M-step (de la Torre, 2011)
        P_dict <- setNames(P_cell, uniq_keys)
        P_mat_new[, j] <- P_dict[red_keys]

      } else if (model == "A-CDM") {
        # [PATCH] Additive CDM (identity link): maximise the expected complete-data
        # log-likelihood  sum_m R_m log P_m + (I_m - R_m) log(1 - P_m),  P_m = D_m %*% delta,
        # subject to eps <= P_m <= 1 - eps (constrOptim, warm-started from the previous iteration).
        # The previous WLS-on-proportions update was not a valid EM step (log-likelihood could decrease).
        D_u <- cbind(1, ig$uniq_mat)
        D_r <- cbind(1, red_pat)
        eps <- 1e-4
        if (iter <= acdm_wls_iter) {
          fit_lm <- tryCatch(stats::lm.wfit(x = D_u, y = P_cell, w = pmax(I_m, 1e-4)), error = function(e) NULL)
          if (!is.null(fit_lm) && all(is.finite(fit_lm$coefficients))) {
            P_mat_new[, j] <- pmin(pmax(as.vector(D_r %*% fit_lm$coefficients), 0.001), 0.999)
          } else {
            P_mat_new[, j] <- P_cell[ig$grp]
          }
          acdm_delta[j] <- list(NULL)   # ML phase re-derives a feasible start from the current P
          next
        }
        nll_acdm <- function(d) { p <- as.vector(D_u %*% d); -sum(R_m * log(p) + (I_m - R_m) * log(1 - p)) }
        grd_acdm <- function(d) { p <- as.vector(D_u %*% d); -as.vector(crossprod(D_u, R_m / p - (I_m - R_m) / (1 - p))) }
        d0 <- acdm_delta[[j]]
        if (is.null(d0)) {
          # feasible additive start from the current P column
          d0 <- tryCatch(stats::lm.wfit(D_u, pmin(pmax(as.vector(rowsum(P_mat[, j] * I_l_j, ig$grp)) /
                                                         pmax(I_m, 1e-10), 0.05), 0.95), w = pmax(I_m, 1e-4))$coefficients,
                         error = function(e) NULL)
          if (is.null(d0) || any(!is.finite(d0)) || any(D_u %*% d0 <= eps) || any(D_u %*% d0 >= 1 - eps)) {
            d0 <- c(0.2, rep(0.6 / length(req_k), length(req_k)))
          }
        }
        ui <- rbind(D_u, -D_u)
        ci <- c(rep(eps, nrow(D_u)), rep(-(1 - eps), nrow(D_u)))
        # nudge start strictly inside the feasible region
        if (any(ui %*% d0 - ci <= 0)) d0 <- 0.9 * d0 + 0.1 * c(0.5, rep(0, length(req_k)))
        opt <- tryCatch(stats::constrOptim(d0, nll_acdm, grd_acdm, ui = ui, ci = ci, method = "BFGS",
                                           control = list(reltol = 1e-12, maxit = 200)),
                        error = function(e) NULL)
        if (!is.null(opt) && all(is.finite(opt$par)) && opt$value <= nll_acdm(d0) + 1e-10) {
          acdm_delta[[j]] <- opt$par
        } else {
          acdm_delta[[j]] <- d0
        }
        P_mat_new[, j] <- pmin(pmax(as.vector(D_r %*% acdm_delta[[j]]), eps), 1 - eps)

      } else if (model == "LLM") {
        # Linear Logistic Model (additive with logit link) via fast GLM engine
        uniq_mat <- do.call(rbind, lapply(uniq_keys, function(k) as.integer(strsplit(k, "")[[1]])))
        var_names <- paste0("Att_", seq_along(req_k))
        colnames(uniq_mat) <- var_names
        # [PATCH] unclipped expected proportions: exact weighted-binomial ML M-step (clipping made the EM step inexact)
        p_target <- ifelse(I_m > 1e-10, pmin(pmax(R_m / I_m, 0), 1), 0.5)
        weights_m <- pmax(I_m, 1e-4)
        des_mat_uniq <- cbind(1, uniq_mat)
        des_mat_red <- cbind(1, red_pat)

        # [PATCH] Bounded ML M-step, warm-started from the previous iteration's coefficients.
        # With many latent classes some cells are (almost) empty and plain IRLS lets the logits
        # diverge; that made the EM log-likelihood decrease (e.g. 508 times on fraction subtraction).
        # Bounding |beta| <= 15 (P within about 3e-7 of 0 or 1) and starting at the previous solution
        # guarantees the expected complete-data log-likelihood never decreases.
        nll_llm <- function(b) {
          eta <- as.vector(des_mat_uniq %*% b)
          -sum(R_m * stats::plogis(eta, log.p = TRUE) + (I_m - R_m) * stats::plogis(-eta, log.p = TRUE))
        }
        grd_llm <- function(b) {
          p <- stats::plogis(as.vector(des_mat_uniq %*% b))
          -as.vector(crossprod(des_mat_uniq, R_m - I_m * p))
        }
        b0 <- llm_beta[[j]]
        if (is.null(b0)) {
          fit_glm <- tryCatch(suppressWarnings(stats::glm.fit(x = des_mat_uniq, y = p_target, weights = weights_m,
                                                              family = stats::binomial())), error = function(e) NULL)
          b0 <- if (!is.null(fit_glm) && all(is.finite(fit_glm$coefficients))) fit_glm$coefficients else
            c(stats::qlogis(0.2), rep(stats::qlogis(0.8) - stats::qlogis(0.2), length(req_k)) / length(req_k))
          b0 <- pmin(pmax(b0, -15), 15)
        }
        opt <- tryCatch(stats::optim(b0, nll_llm, grd_llm, method = "L-BFGS-B", lower = -15, upper = 15,
                                     control = list(factr = 1e5, maxit = 500)),
                        error = function(e) NULL)
        llm_beta[[j]] <- if (!is.null(opt) && all(is.finite(opt$par)) && opt$value <= nll_llm(b0) + 1e-10) opt$par else b0
        eta_pred <- as.vector(des_mat_red %*% llm_beta[[j]])
        P_mat_new[, j] <- pmin(pmax(stats::plogis(eta_pred), 1e-6), 1 - 1e-6)

      } else if (model == "LCDM") {
        # Log-Linear CDM (saturated with logit link and all higher-order interactions)
        uniq_mat <- do.call(rbind, lapply(uniq_keys, function(k) as.integer(strsplit(k, "")[[1]])))
        var_names <- paste0("Att_", seq_along(req_k))
        colnames(uniq_mat) <- var_names
        des_df <- as.data.frame(uniq_mat)
        pred_df <- as.data.frame(red_pat)
        colnames(pred_df) <- var_names

        # Mathematical Saturated Expansion: Att_1 * Att_2 * ... * Att_K_j (all 2^K_j interaction terms)
        rhs <- if (length(var_names) > 1) paste(var_names, collapse = " * ") else var_names[1]
        des_mat_uniq <- stats::model.matrix(stats::as.formula(paste("~", rhs)), data = des_df)
        des_mat_red <- stats::model.matrix(stats::as.formula(paste("~", rhs)), data = pred_df)
        p_target <- pmin(pmax(R_m / pmax(I_m, 1e-4), 0.001), 0.999)
        weights_m <- pmax(I_m, 1e-4)

        fit_glm <- tryCatch(suppressWarnings(stats::glm.fit(x = des_mat_uniq, y = p_target, weights = weights_m, family = stats::binomial())), error = function(e) NULL)

        if (!is.null(fit_glm) && !any(is.na(fit_glm$coefficients))) {
          eta_pred <- as.vector(des_mat_red %*% fit_glm$coefficients)
          P_mat_new[, j] <- 1 / (1 + exp(-eta_pred))
        } else {
          P_dict <- setNames(P_cell, uniq_keys)
          P_mat_new[, j] <- P_dict[red_keys]
        }
      }
    }

    final_change <- max(abs(c(P_mat_new - P_mat, p_alpha_new - p_alpha)))
    delta_hist[iter] <- final_change
    rel_ll_step <- if (iter > 1) abs(iter_loglik - loglik_hist[iter - 1]) / (abs(loglik_hist[iter - 1]) + 1) else 1.0
    abs_ll_step <- if (iter > 1) abs(iter_loglik - loglik_hist[iter - 1]) else Inf

    P_mat <- P_mat_new
    p_alpha <- p_alpha_new

    # Convergence criterion: parameter infinity-norm change < tol OR relative log-likelihood step change < tol
    is_conv <- switch(
      conv_crit,
      # [PATCH] require BOTH a small parameter change and a small absolute log-likelihood change
      "both" = (final_change < tol) && (abs_ll_step < 1e-4),
      "relative_loglik" = (rel_ll_step < tol),
      "param_change" = (final_change < tol)
    )

    if (isTRUE(is_conv)) {
      converged <- TRUE
      break
    }
  }

  loglik_hist <- loglik_hist[seq_len(n_iter)]
  delta_hist <- delta_hist[seq_len(n_iter)]

  # FINAL STATISTICS & FIT CRITERIA
  log_P <- log(pmin(pmax(P_mat, 1e-12), 1 - 1e-12))
  log_1mP <- log(pmin(pmax(1 - P_mat, 1e-12), 1 - 1e-12))
  X_clean <- X; X_clean[is.na(X_clean)] <- 0
  weights_valid <- (!is.na(X)) * 1

  log_L <- X_clean %*% t(log_P) + ((1 - X_clean) * weights_valid) %*% t(log_1mP)
  log_joint <- log_L + matrix(log(pmin(pmax(p_alpha, 1e-12), 1)), nrow = N, ncol = L, byrow = TRUE)
  max_log <- apply(log_joint, 1, max)
  loglik <- sum(max_log + log(rowSums(exp(log_joint - max_log))))
  deviance <- -2 * loglik

  # Objective functions: Unpenalized marginal sample likelihood vs Penalized MAP objective
  log_prior <- 0
  if (estimator == "regularized") {
    # Beta(1.05, 1.05) conjugate prior: log prior density = 0.05 * log(P) + 0.05 * log(1 - P) - log(Beta(1.05, 1.05))
    beta_const <- lbeta(1.05, 1.05)
    log_prior_cells <- 0.05 * log_P + 0.05 * log_1mP - beta_const
    log_prior <- sum(log_prior_cells)
  }
  log_posterior <- loglik + log_prior
  penalized_deviance <- -2 * log_posterior

  # Parameter counts
  if (model %in% c("DINA", "DINO")) {
    npar_items <- 2 * J
  } else if (model %in% c("A-CDM", "LLM")) {
    npar_items <- sum(rowSums(Q) + 1)
  } else { # G-DINA, LCDM
    npar_items <- sum(2^(rowSums(Q)))
  }
  npar_dist <- L - 1
  npar_total <- npar_items + npar_dist

  aic <- deviance + 2 * npar_total
  bic <- deviance + log(N) * npar_total
  caic <- deviance + (log(N) + 1) * npar_total
  sabic <- deviance + log((N + 2) / 24) * npar_total

  # Posteriors, MAP, and MP
  post_final <- exp(log_joint - max_log) / rowSums(exp(log_joint - max_log))
  map_idx <- max.col(post_final)
  map_matrix <- patterns[map_idx, , drop = FALSE]
  rownames(map_matrix) <- rownames(X) %||% paste0("P", seq_len(N))

  mp_matrix <- post_final %*% patterns
  rownames(mp_matrix) <- rownames(map_matrix)

  # Item parameter summary table
  # Model-Specific Parameter Summary Table with Uncertainty Quantification (Full MML & Conditional SEs)
  item_params <- if (model %in% c("DINA", "DINO")) {
    g_est <- numeric(J); s_est <- numeric(J)
    se_cond_g <- numeric(J); se_cond_s <- numeric(J)
    mono_gap <- numeric(J); bound_status <- character(J)

    for (j in seq_len(J)) {
      req_k <- which(Q[j, ] == 1L)
      red_pat <- patterns[, req_k, drop = FALSE]
      cond <- if (model == "DINA") (rowSums(red_pat) == length(req_k)) else (rowSums(red_pat) > 0)
      idx0 <- which(!cond); idx1 <- which(cond)
      g_j <- mean(P_mat[idx0, j])
      s_j <- 1 - mean(P_mat[idx1, j])

      g_est[j] <- g_j
      s_est[j] <- s_j
      mono_gap[j] <- 1 - s_j - g_j

      valid_j <- which(!is.na(X[, j]))
      I_l_j <- colSums(post_final[valid_j, , drop = FALSE])
      I0 <- max(sum(I_l_j[idx0]), 1e-4)
      I1 <- max(sum(I_l_j[idx1]), 1e-4)

      # Conditional SE (treating posterior weights as deterministic)
      se_cond_g[j] <- sqrt(g_j * (1 - g_j) / I0)
      se_cond_s[j] <- sqrt(s_j * (1 - s_j) / I1)

      is_bound <- isTRUE(g_j <= 0.015 || s_j <= 0.015 || g_j >= 0.985 || s_j >= 0.985)
      bound_status[j] <- if (is_bound) "Boundary Flag" else "Interior"
    }

    # Full MML Standard Errors via Outer Product of Gradients (OPG / Louis' Score Covariance)
    eta_mat <- matrix(0L, nrow = L, ncol = J)
    for (j in seq_len(J)) {
      req_k <- which(Q[j, ] == 1L)
      if (model == "DINA") {
        eta_mat[, j] <- as.integer(rowSums(patterns[, req_k, drop = FALSE]) == length(req_k))
      } else {
        eta_mat[, j] <- as.integer(rowSums(patterns[, req_k, drop = FALSE]) > 0)
      }
    }

    grad_mat <- matrix(0, nrow = N, ncol = 2 * J)
    for (j in seq_len(J)) {
      g_j <- max(min(g_est[j], 0.999), 0.001)
      s_j <- max(min(s_est[j], 0.999), 0.001)
      x_j <- X[, j]
      idx0 <- which(eta_mat[, j] == 0L)
      idx1 <- which(eta_mat[, j] == 1L)
      p0_i <- rowSums(post_final[, idx0, drop = FALSE])
      p1_i <- rowSums(post_final[, idx1, drop = FALSE])
      grad_mat[, 2 * j - 1] <- ifelse(is.na(x_j), 0, p0_i * (x_j - g_j) / (g_j * (1 - g_j)))
      grad_mat[, 2 * j]     <- ifelse(is.na(x_j), 0, p1_i * ((1 - x_j) - s_j) / (s_j * (1 - s_j)))
    }

    I_full <- t(grad_mat) %*% grad_mat
    rc_full <- tryCatch(rcond(I_full), error = function(e) 0)
    se_mml_g <- numeric(J)
    se_mml_s <- numeric(J)
    status_vec <- character(J)

    cov_full <- if (!is.na(rc_full) && rc_full > 1e-12) {
      tryCatch(solve(I_full), error = function(e) NULL)
    } else {
      NULL
    }

    if (!is.null(cov_full) && all(diag(cov_full) > 0)) {
      se_full_vec <- sqrt(diag(cov_full))
      se_mml_g <- se_full_vec[seq(1, 2 * J, 2)]
      se_mml_s <- se_full_vec[seq(2, 2 * J, 2)]
      status_vec[] <- "Identified"
    } else {
      # Fallback to robust per-item block inversion
      for (j in seq_len(J)) {
        G_j <- grad_mat[, c(2 * j - 1, 2 * j)]
        I_j <- t(G_j) %*% G_j
        rc_j <- tryCatch(rcond(I_j), error = function(e) 0)
        cov_j <- if (!is.na(rc_j) && rc_j > 1e-12) {
          tryCatch(solve(I_j), error = function(e) NULL)
        } else {
          NULL
        }

        if (!is.null(cov_j) && cov_j[1, 1] > 0 && cov_j[2, 2] > 0) {
          se_mml_g[j] <- sqrt(cov_j[1, 1])
          se_mml_s[j] <- sqrt(cov_j[2, 2])
          status_vec[j] <- "Block-Diagonal (Fallback)"
        } else {
          # Singularity safeguard: do NOT fabricate arbitrary values
          se_mml_g[j] <- NA_real_
          se_mml_s[j] <- NA_real_
          status_vec[j] <- "Singular Information Matrix"
          warning(paste("Information matrix is singular for item", item_names[j], "- Standard error set to NA."))
        }
      }
    }

    # Annotate boundary status
    for (j in seq_len(J)) {
      if (bound_status[j] == "Boundary Flag") {
        status_vec[j] <- paste(status_vec[j], "[Boundary]")
      }
    }

    # 95% Confidence Intervals (Wald truncated to [0, 1])
    ci95_l_g <- pmax(0, round(g_est - 1.96 * se_mml_g, 4))
    ci95_u_g <- pmin(1, round(g_est + 1.96 * se_mml_g, 4))
    ci95_l_s <- pmax(0, round(s_est - 1.96 * se_mml_s, 4))
    ci95_u_s <- pmin(1, round(s_est + 1.96 * se_mml_s, 4))

    data.frame(
      Item = item_names,
      Guessing = round(g_est, 4),
      SE_MML_g = round(se_mml_g, 4),
      SE_cond_g = round(se_cond_g, 4),
      CI95_Lower_g = ci95_l_g,
      CI95_Upper_g = ci95_u_g,
      Slipping = round(s_est, 4),
      SE_MML_s = round(se_mml_s, 4),
      SE_cond_s = round(se_cond_s, 4),
      CI95_Lower_s = ci95_l_s,
      CI95_Upper_s = ci95_u_s,
      P_0 = round(g_est, 4),
      P_1 = round(1 - s_est, 4),
      Monotonicity_Gap = round(mono_gap, 4),
      Boundary_Status = bound_status,
      SE_Type = "OPG, item parameters (equivalent to GDINA SE.type = 2)",
      SE_Status = status_vec,
      # Backwards-compatible aliases:
      Approx_SE_g = round(se_cond_g, 4),
      SE_Guessing = round(se_mml_g, 4),
      Approx_SE_s = round(se_cond_s, 4),
      SE_Slipping = round(se_mml_s, 4),
      g = round(g_est, 4),
      s = round(s_est, 4),
      SE_g = round(se_mml_g, 4),
      SE_s = round(se_mml_s, 4),
      Boundary_Flag = ifelse(bound_status == "Interior", "Normal", "Boundary Flag"),
      stringsAsFactors = FALSE
    )
  } else if (model == "G-DINA") {
    # [PATCH] P_Min / P_Max now mean P(X=1 | no required attribute) and P(X=1 | all required
    # attributes): the groups 0...0 and 1...1, whose SEs are computed below. Previously the values
    # were the minimum/maximum over groups while the SEs referred to groups 0...0 and 1...1, which
    # mismatched for non-monotone items. (patterns row 1 = all zeros, row L = all ones.)
    p_min <- P_mat[1, ]
    p_max <- P_mat[L, ]
    p_mean <- colMeans(P_mat)
    se_cond_mean <- numeric(J)
    bound_status <- character(J)
    status_vec <- character(J)

    for (j in seq_len(J)) {
      valid_j <- which(!is.na(X[, j]))
      I_l_j <- colSums(post_final[valid_j, , drop = FALSE])
      se_cells <- sqrt(P_mat[, j] * (1 - P_mat[, j]) / pmax(I_l_j, 1))
      se_cond_mean[j] <- mean(se_cells)
      is_bound <- any(P_mat[, j] <= 0.015 | P_mat[, j] >= 0.985)
      bound_status[j] <- if (is_bound) "Boundary Flag" else "Interior"
    }

    # Build per-item gradient matrices and assemble full joint gradient matrix
    grad_list <- vector("list", J)
    col_idx_list <- vector("list", J)
    cursor <- 0L

    for (j in seq_len(J)) {
      req_k <- which(Q[j, ] == 1L)
      red_pat <- patterns[, req_k, drop = FALSE]
      uniq_keys <- sort(unique(apply(red_pat, 1, paste0, collapse = "")))
      red_keys <- apply(red_pat, 1, paste0, collapse = "")
      M_j <- length(uniq_keys)
      W_im <- matrix(0, nrow = N, ncol = M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        W_im[, m] <- rowSums(post_final[, match_l, drop = FALSE])
      }
      x_j <- X[, j]
      P_m <- numeric(M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        P_m[m] <- mean(P_mat[match_l, j])
      }
      P_m_safe <- pmin(pmax(P_m, 0.001), 0.999)
      G_j <- matrix(0, nrow = N, ncol = M_j)
      for (m in seq_len(M_j)) {
        G_j[, m] <- ifelse(is.na(x_j), 0, W_im[, m] * (x_j - P_m_safe[m]) / (P_m_safe[m] * (1 - P_m_safe[m])))
      }
      grad_list[[j]] <- G_j
      col_idx_list[[j]] <- seq(cursor + 1L, cursor + M_j)
      cursor <- cursor + M_j
    }

    G_full <- do.call(cbind, grad_list)
    I_full <- t(G_full) %*% G_full
    rc_full <- tryCatch(rcond(I_full), error = function(e) 0)
    cov_full <- if (!is.na(rc_full) && rc_full > 1e-12) tryCatch(solve(I_full), error = function(e) NULL) else NULL
    use_full <- (!is.null(cov_full) && all(diag(cov_full) > 0))

    se_p0 <- numeric(J)
    se_pmax <- numeric(J)
    se_gap <- numeric(J)
    se_mml_mean <- numeric(J)

    for (j in seq_len(J)) {
      M_j <- length(col_idx_list[[j]])
      cov_j <- if (use_full) {
        cov_full[col_idx_list[[j]], col_idx_list[[j]], drop = FALSE]
      } else {
        G_j <- grad_list[[j]]
        I_j <- t(G_j) %*% G_j
        rc_j <- tryCatch(rcond(I_j), error = function(e) 0)
        if (!is.na(rc_j) && rc_j > 1e-12) tryCatch(solve(I_j), error = function(e) NULL) else NULL
      }

      if (!is.null(cov_j) && all(diag(cov_j) > 0)) {
        ses <- sqrt(diag(cov_j))
        se_p0[j] <- ses[1]
        se_pmax[j] <- ses[M_j]
        se_mml_mean[j] <- mean(ses)
        # Delta Method for Saturated Gap: P_max - P_0
        grad_gap <- numeric(M_j)
        grad_gap[1] <- -1
        grad_gap[M_j] <- 1
        var_gap <- as.numeric(t(grad_gap) %*% cov_j %*% grad_gap)
        se_gap[j] <- sqrt(max(var_gap, 1e-8))
        status_vec[j] <- "Identified"
      } else {
        se_p0[j] <- NA_real_; se_pmax[j] <- NA_real_; se_gap[j] <- NA_real_; se_mml_mean[j] <- NA_real_
        status_vec[j] <- "Singular Information Matrix"
      }
    }

    # Bounded 95% Confidence Intervals via Delta Logit Transform
    p0_safe <- pmin(pmax(p_min, 0.001), 0.999)
    se_eta0 <- se_p0 / (p0_safe * (1 - p0_safe))
    ci95_l_p0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) - 1.96 * se_eta0))), 4)
    ci95_u_p0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) + 1.96 * se_eta0))), 4)

    pmax_safe <- pmin(pmax(p_max, 0.001), 0.999)
    se_etamax <- se_pmax / (pmax_safe * (1 - pmax_safe))
    ci95_l_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) - 1.96 * se_etamax))), 4)
    ci95_u_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) + 1.96 * se_etamax))), 4)

    gap_val <- p_max - p_min
    ci95_l_gap <- round(pmax(gap_val - 1.96 * se_gap, 0), 4)
    ci95_u_gap <- round(pmin(gap_val + 1.96 * se_gap, 1), 4)

    data.frame(
      Item = item_names,
      Attributes_Required = as.integer(rowSums(Q)),
      P_Min = round(p_min, 4),
      SE_P_Min = round(se_p0, 4),
      CI95_Lower_P0 = ci95_l_p0,
      CI95_Upper_P0 = ci95_u_p0,
      P_Max = round(p_max, 4),
      SE_P_Max = round(se_pmax, 4),
      CI95_Lower_Pmax = ci95_l_pmax,
      CI95_Upper_Pmax = ci95_u_pmax,
      P_Mean = round(p_mean, 4),
      SE_MML_Mean = round(se_mml_mean, 4),
      SE_cond_Mean = round(se_cond_mean, 4),
      SE_Mean = round(se_mml_mean, 4),
      Discrimination_Gap = round(gap_val, 4),
      SE_Discrimination_Gap = round(se_gap, 4),
      CI95_Lower_Gap = ci95_l_gap,
      CI95_Upper_Gap = ci95_u_gap,
      Boundary_Status = bound_status,
      SE_Type = if (use_full) "OPG, item parameters jointly (equivalent to GDINA SE.type = 2)" else "OPG, item-wise blocks (fallback when the joint information matrix is singular)",
      SE_Status = status_vec,
      stringsAsFactors = FALSE
    )
  } else if (model == "A-CDM") {
    # [PATCH] P_Min / P_Max now mean P(X=1 | no required attribute) and P(X=1 | all required
    # attributes): the groups 0...0 and 1...1, whose SEs are computed below. Previously the values
    # were the minimum/maximum over groups while the SEs referred to groups 0...0 and 1...1, which
    # mismatched for non-monotone items. (patterns row 1 = all zeros, row L = all ones.)
    p_min <- P_mat[1, ]
    p_max <- P_mat[L, ]
    p_0 <- P_mat[1, ]
    se_b0 <- numeric(J); se_pmax <- numeric(J); se_effects <- numeric(J); se_gap <- numeric(J); status_vec <- character(J)

    grad_list <- vector("list", J)
    col_idx_list <- vector("list", J)
    des_list <- vector("list", J)
    cursor <- 0L

    for (j in seq_len(J)) {
      req_k <- which(Q[j, ] == 1L)
      red_pat <- patterns[, req_k, drop = FALSE]
      uniq_keys <- sort(unique(apply(red_pat, 1, paste0, collapse = "")))
      red_keys <- apply(red_pat, 1, paste0, collapse = "")
      M_j <- length(uniq_keys)
      W_im <- matrix(0, nrow = N, ncol = M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        W_im[, m] <- rowSums(post_final[, match_l, drop = FALSE])
      }
      uniq_mat <- do.call(rbind, lapply(uniq_keys, function(k) as.integer(strsplit(k, "")[[1]])))
      des_mat <- cbind(1, uniq_mat)
      des_list[[j]] <- des_mat
      P_m <- numeric(M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        P_m[m] <- mean(P_mat[match_l, j])
      }
      P_m_safe <- pmin(pmax(P_m, 0.001), 0.999)
      G_j <- matrix(0, nrow = N, ncol = ncol(des_mat))
      x_j <- X[, j]
      for (m in seq_len(M_j)) {
        d_m <- des_mat[m, ]
        score_m <- ifelse(is.na(x_j), 0, W_im[, m] * (x_j - P_m_safe[m]) / (P_m_safe[m] * (1 - P_m_safe[m])))
        G_j <- G_j + outer(score_m, d_m)
      }
      grad_list[[j]] <- G_j
      col_idx_list[[j]] <- seq(cursor + 1L, cursor + ncol(des_mat))
      cursor <- cursor + ncol(des_mat)
    }

    G_full <- do.call(cbind, grad_list)
    I_full <- t(G_full) %*% G_full
    rc_full <- tryCatch(rcond(I_full), error = function(e) 0)
    cov_full <- if (!is.na(rc_full) && rc_full > 1e-12) tryCatch(solve(I_full), error = function(e) NULL) else NULL
    use_full <- (!is.null(cov_full) && all(diag(cov_full) > 0))

    for (j in seq_len(J)) {
      cov_j <- if (use_full) {
        cov_full[col_idx_list[[j]], col_idx_list[[j]], drop = FALSE]
      } else {
        G_j <- grad_list[[j]]
        I_j <- t(G_j) %*% G_j
        rc_j <- tryCatch(rcond(I_j), error = function(e) 0)
        if (!is.na(rc_j) && rc_j > 1e-12) tryCatch(solve(I_j), error = function(e) NULL) else NULL
      }

      des_mat <- des_list[[j]]
      d_max <- des_mat[nrow(des_mat), ]

      if (!is.null(cov_j) && all(diag(cov_j) > 0)) {
        ses <- sqrt(diag(cov_j))
        se_b0[j] <- ses[1]
        var_pmax <- as.numeric(t(d_max) %*% cov_j %*% d_max)
        se_pmax[j] <- sqrt(max(var_pmax, 1e-8))
        d_gap <- d_max - des_mat[1, ]
        var_gap <- as.numeric(t(d_gap) %*% cov_j %*% d_gap)
        se_gap[j] <- sqrt(max(var_gap, 1e-8))
        se_effects[j] <- se_gap[j] / max(sum(Q[j, ]), 1)
        status_vec[j] <- "Identified"
      } else {
        se_b0[j] <- NA_real_; se_pmax[j] <- NA_real_; se_gap[j] <- NA_real_; se_effects[j] <- NA_real_
        status_vec[j] <- "Singular Information Matrix"
      }
    }

    p0_safe <- pmin(pmax(p_0, 0.001), 0.999)
    se_eta0 <- se_b0 / (p0_safe * (1 - p0_safe))
    ci95_l_b0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) - 1.96 * se_eta0))), 4)
    ci95_u_b0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) + 1.96 * se_eta0))), 4)

    pmax_safe <- pmin(pmax(p_max, 0.001), 0.999)
    se_etamax <- se_pmax / (pmax_safe * (1 - pmax_safe))
    ci95_l_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) - 1.96 * se_etamax))), 4)
    ci95_u_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) + 1.96 * se_etamax))), 4)

    gap_val <- p_max - p_min
    ci95_l_gap <- round(pmax(gap_val - 1.96 * se_gap, 0), 4)
    ci95_u_gap <- round(pmin(gap_val + 1.96 * se_gap, 1), 4)

    data.frame(
      Item = item_names,
      Attributes_Required = as.integer(rowSums(Q)),
      Baseline_P0 = round(p_0, 4),
      SE_Baseline = round(se_b0, 4),
      CI95_Lower_Baseline = ci95_l_b0,
      CI95_Upper_Baseline = ci95_u_b0,
      P_Max = round(p_max, 4),
      SE_P_Max = round(se_pmax, 4),
      CI95_Lower_Pmax = ci95_l_pmax,
      CI95_Upper_Pmax = ci95_u_pmax,
      Main_Effects_Mean = round((p_max - p_0) / pmax(rowSums(Q), 1), 4),
      SE_Main_Effects_Mean = round(se_effects, 4),
      Discrimination_Gap = round(gap_val, 4),
      SE_Discrimination_Gap = round(se_gap, 4),
      CI95_Lower_Gap = ci95_l_gap,
      CI95_Upper_Gap = ci95_u_gap,
      Boundary_Status = ifelse(p_min <= 0.015 | p_max >= 0.985, "Boundary Flag", "Interior"),
      SE_Type = if (use_full) "OPG, item parameters jointly (equivalent to GDINA SE.type = 2)" else "OPG, item-wise blocks (fallback when the joint information matrix is singular)",
      SE_Status = status_vec,
      stringsAsFactors = FALSE
    )
  } else if (model == "LLM") {
    # [PATCH] P_Min / P_Max now mean P(X=1 | no required attribute) and P(X=1 | all required
    # attributes): the groups 0...0 and 1...1, whose SEs are computed below. Previously the values
    # were the minimum/maximum over groups while the SEs referred to groups 0...0 and 1...1, which
    # mismatched for non-monotone items. (patterns row 1 = all zeros, row L = all ones.)
    p_min <- P_mat[1, ]
    p_max <- P_mat[L, ]
    logit_p0 <- log(pmin(pmax(P_mat[1, ], 1e-6), 1 - 1e-6) / (1 - pmin(pmax(P_mat[1, ], 1e-6), 1 - 1e-6)))
    se_b0 <- numeric(J); se_effects <- numeric(J); est_effects <- numeric(J)
    se_p0 <- numeric(J); se_pmax <- numeric(J); se_gap <- numeric(J); status_vec <- character(J)

    grad_list <- vector("list", J)
    col_idx_list <- vector("list", J)
    des_list <- vector("list", J)
    cursor <- 0L

    for (j in seq_len(J)) {
      req_k <- which(Q[j, ] == 1L)
      red_pat <- patterns[, req_k, drop = FALSE]
      uniq_keys <- sort(unique(apply(red_pat, 1, paste0, collapse = "")))
      red_keys <- apply(red_pat, 1, paste0, collapse = "")
      M_j <- length(uniq_keys)
      W_im <- matrix(0, nrow = N, ncol = M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        W_im[, m] <- rowSums(post_final[, match_l, drop = FALSE])
      }
      uniq_mat <- do.call(rbind, lapply(uniq_keys, function(k) as.integer(strsplit(k, "")[[1]])))
      des_mat <- cbind(1, uniq_mat)
      des_list[[j]] <- des_mat
      P_m <- numeric(M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        P_m[m] <- mean(P_mat[match_l, j])
      }
      G_j <- matrix(0, nrow = N, ncol = ncol(des_mat))
      x_j <- X[, j]
      for (m in seq_len(M_j)) {
        d_m <- des_mat[m, ]
        score_m <- ifelse(is.na(x_j), 0, W_im[, m] * (x_j - P_m[m]))
        G_j <- G_j + outer(score_m, d_m)
      }
      grad_list[[j]] <- G_j
      col_idx_list[[j]] <- seq(cursor + 1L, cursor + ncol(des_mat))
      cursor <- cursor + ncol(des_mat)
    }

    G_full <- do.call(cbind, grad_list)
    I_full <- t(G_full) %*% G_full
    rc_full <- tryCatch(rcond(I_full), error = function(e) 0)
    cov_full <- if (!is.na(rc_full) && rc_full > 1e-12) tryCatch(solve(I_full), error = function(e) NULL) else NULL
    use_full <- (!is.null(cov_full) && all(diag(cov_full) > 0))

    for (j in seq_len(J)) {
      cov_j <- if (use_full) {
        cov_full[col_idx_list[[j]], col_idx_list[[j]], drop = FALSE]
      } else {
        G_j <- grad_list[[j]]
        I_j <- t(G_j) %*% G_j
        rc_j <- tryCatch(rcond(I_j), error = function(e) 0)
        if (!is.na(rc_j) && rc_j > 1e-12) tryCatch(solve(I_j), error = function(e) NULL) else NULL
      }

      des_mat <- des_list[[j]]
      K_j <- length(which(Q[j, ] == 1L))
      d0 <- des_mat[1, ]                 # group 0...0 (uniq_keys are sorted)
      d_max <- des_mat[nrow(des_mat), ]  # group 1...1
      p0_val <- p_min[j]
      pmax_val <- p_max[j]

      logit_diff <- log(pmax(pmax_val, 1e-6) / (1 - pmin(pmax_val, 1 - 1e-6))) - logit_p0[j]
      est_effects[j] <- logit_diff / max(K_j, 1)

      if (!is.null(cov_j) && all(diag(cov_j) > 0)) {
        ses <- sqrt(diag(cov_j))
        se_b0[j] <- ses[1]
        w_eff <- c(0, rep(1 / max(K_j, 1), K_j))
        se_effects[j] <- sqrt(max(as.numeric(t(w_eff) %*% cov_j %*% w_eff), 1e-8))

        # Delta Method for Probability Scale
        grad_p0 <- p0_val * (1 - p0_val) * d0
        grad_pmax <- pmax_val * (1 - pmax_val) * d_max
        grad_gap <- grad_pmax - grad_p0

        se_p0[j] <- sqrt(max(as.numeric(t(grad_p0) %*% cov_j %*% grad_p0), 1e-8))
        se_pmax[j] <- sqrt(max(as.numeric(t(grad_pmax) %*% cov_j %*% grad_pmax), 1e-8))
        se_gap[j] <- sqrt(max(as.numeric(t(grad_gap) %*% cov_j %*% grad_gap), 1e-8))
        status_vec[j] <- "Identified"
      } else {
        se_b0[j] <- NA_real_; se_effects[j] <- NA_real_
        se_p0[j] <- NA_real_; se_pmax[j] <- NA_real_; se_gap[j] <- NA_real_
        status_vec[j] <- "Singular Information Matrix"
      }
    }

    # Bounded Delta Logit CIs
    p0_safe <- pmin(pmax(p_min, 0.001), 0.999)
    se_eta0 <- se_p0 / (p0_safe * (1 - p0_safe))
    ci95_l_p0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) - 1.96 * se_eta0))), 4)
    ci95_u_p0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) + 1.96 * se_eta0))), 4)

    pmax_safe <- pmin(pmax(p_max, 0.001), 0.999)
    se_etamax <- se_pmax / (pmax_safe * (1 - pmax_safe))
    ci95_l_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) - 1.96 * se_etamax))), 4)
    ci95_u_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) + 1.96 * se_etamax))), 4)

    gap_val <- p_max - p_min
    ci95_l_gap <- round(pmax(gap_val - 1.96 * se_gap, 0), 4)
    ci95_u_gap <- round(pmin(gap_val + 1.96 * se_gap, 1), 4)

    data.frame(
      Item = item_names,
      Attributes_Required = as.integer(rowSums(Q)),
      # Link Scale
      Logit_Intercept = round(logit_p0, 3),
      SE_Intercept = round(se_b0, 4),
      Main_Effects_Mean = round(est_effects, 4),
      SE_Main_Effects_Mean = round(se_effects, 4),
      # Probability Scale
      P_Min = round(p_min, 4),
      SE_P_Min = round(se_p0, 4),
      CI95_Lower_Pmin = ci95_l_p0,
      CI95_Upper_Pmin = ci95_u_p0,
      P_Max = round(p_max, 4),
      SE_P_Max = round(se_pmax, 4),
      CI95_Lower_Pmax = ci95_l_pmax,
      CI95_Upper_Pmax = ci95_u_pmax,
      Discrimination_Gap = round(gap_val, 4),
      SE_Discrimination_Gap = round(se_gap, 4),
      CI95_Lower_Gap = ci95_l_gap,
      CI95_Upper_Gap = ci95_u_gap,
      Boundary_Status = ifelse(p_min <= 0.015 | p_max >= 0.985, "Boundary Flag", "Interior"),
      SE_Type = if (use_full) "OPG, item parameters jointly (equivalent to GDINA SE.type = 2)" else "OPG, item-wise blocks (fallback when the joint information matrix is singular)",
      SE_Status = status_vec,
      stringsAsFactors = FALSE
    )
  } else { # LCDM
    # [PATCH] P_Min / P_Max now mean P(X=1 | no required attribute) and P(X=1 | all required
    # attributes): the groups 0...0 and 1...1, whose SEs are computed below. Previously the values
    # were the minimum/maximum over groups while the SEs referred to groups 0...0 and 1...1, which
    # mismatched for non-monotone items. (patterns row 1 = all zeros, row L = all ones.)
    p_min <- P_mat[1, ]
    p_max <- P_mat[L, ]
    logit_p0 <- log(pmin(pmax(P_mat[1, ], 1e-6), 1 - 1e-6) / (1 - pmin(pmax(P_mat[1, ], 1e-6), 1 - 1e-6)))
    se_b0 <- numeric(J); se_effects <- numeric(J); est_effects <- numeric(J)
    se_p0 <- numeric(J); se_pmax <- numeric(J); se_gap <- numeric(J); status_vec <- character(J)

    grad_list <- vector("list", J)
    col_idx_list <- vector("list", J)
    des_list <- vector("list", J)
    cursor <- 0L

    for (j in seq_len(J)) {
      req_k <- which(Q[j, ] == 1L)
      red_pat <- patterns[, req_k, drop = FALSE]
      uniq_keys <- sort(unique(apply(red_pat, 1, paste0, collapse = "")))
      red_keys <- apply(red_pat, 1, paste0, collapse = "")
      M_j <- length(uniq_keys)
      W_im <- matrix(0, nrow = N, ncol = M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        W_im[, m] <- rowSums(post_final[, match_l, drop = FALSE])
      }
      uniq_mat <- do.call(rbind, lapply(uniq_keys, function(k) as.integer(strsplit(k, "")[[1]])))
      var_df <- as.data.frame(uniq_mat)
      colnames(var_df) <- paste0("Att_", seq_along(req_k))
      rhs <- if (length(req_k) > 1) paste(colnames(var_df), collapse = " * ") else colnames(var_df)[1]
      des_mat <- stats::model.matrix(as.formula(paste("~", rhs)), data = var_df)
      des_list[[j]] <- des_mat

      P_m <- numeric(M_j)
      for (m in seq_len(M_j)) {
        match_l <- which(red_keys == uniq_keys[m])
        P_m[m] <- mean(P_mat[match_l, j])
      }
      G_j <- matrix(0, nrow = N, ncol = ncol(des_mat))
      x_j <- X[, j]
      for (m in seq_len(M_j)) {
        d_m <- des_mat[m, ]
        score_m <- ifelse(is.na(x_j), 0, W_im[, m] * (x_j - P_m[m]))
        G_j <- G_j + outer(score_m, d_m)
      }
      grad_list[[j]] <- G_j
      col_idx_list[[j]] <- seq(cursor + 1L, cursor + ncol(des_mat))
      cursor <- cursor + ncol(des_mat)
    }

    G_full <- do.call(cbind, grad_list)
    I_full <- t(G_full) %*% G_full
    rc_full <- tryCatch(rcond(I_full), error = function(e) 0)
    cov_full <- if (!is.na(rc_full) && rc_full > 1e-12) tryCatch(solve(I_full), error = function(e) NULL) else NULL
    use_full <- (!is.null(cov_full) && all(diag(cov_full) > 0))

    for (j in seq_len(J)) {
      cov_j <- if (use_full) {
        cov_full[col_idx_list[[j]], col_idx_list[[j]], drop = FALSE]
      } else {
        G_j <- grad_list[[j]]
        I_j <- t(G_j) %*% G_j
        rc_j <- tryCatch(rcond(I_j), error = function(e) 0)
        if (!is.na(rc_j) && rc_j > 1e-12) tryCatch(solve(I_j), error = function(e) NULL) else NULL
      }

      des_mat <- des_list[[j]]
      K_j <- length(which(Q[j, ] == 1L))
      d0 <- des_mat[1, ]                 # group 0...0 (uniq_keys are sorted)
      d_max <- des_mat[nrow(des_mat), ]  # group 1...1
      p0_val <- p_min[j]
      pmax_val <- p_max[j]

      logit_diff <- log(pmax(pmax_val, 1e-6) / (1 - pmin(pmax_val, 1 - 1e-6))) - logit_p0[j]
      est_effects[j] <- logit_diff / max(K_j, 1)

      if (!is.null(cov_j) && all(diag(cov_j) > 0)) {
        ses <- sqrt(diag(cov_j))
        se_b0[j] <- ses[1]
        main_indices <- seq(2, min(K_j + 1, ncol(des_mat)))
        se_effects[j] <- mean(ses[main_indices])

        # Multivariate Delta Method for Probability Scale
        grad_p0 <- p0_val * (1 - p0_val) * d0
        grad_pmax <- pmax_val * (1 - pmax_val) * d_max
        grad_gap <- grad_pmax - grad_p0

        se_p0[j] <- sqrt(max(as.numeric(t(grad_p0) %*% cov_j %*% grad_p0), 1e-8))
        se_pmax[j] <- sqrt(max(as.numeric(t(grad_pmax) %*% cov_j %*% grad_pmax), 1e-8))
        se_gap[j] <- sqrt(max(as.numeric(t(grad_gap) %*% cov_j %*% grad_gap), 1e-8))
        status_vec[j] <- "Identified"
      } else {
        se_b0[j] <- NA_real_; se_effects[j] <- NA_real_
        se_p0[j] <- NA_real_; se_pmax[j] <- NA_real_; se_gap[j] <- NA_real_
        status_vec[j] <- "Singular Information Matrix"
      }
    }

    # Bounded Delta Logit CIs
    p0_safe <- pmin(pmax(p_min, 0.001), 0.999)
    se_eta0 <- se_p0 / (p0_safe * (1 - p0_safe))
    ci95_l_p0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) - 1.96 * se_eta0))), 4)
    ci95_u_p0 <- round(1 / (1 + exp(-(log(p0_safe / (1 - p0_safe)) + 1.96 * se_eta0))), 4)

    pmax_safe <- pmin(pmax(p_max, 0.001), 0.999)
    se_etamax <- se_pmax / (pmax_safe * (1 - pmax_safe))
    ci95_l_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) - 1.96 * se_etamax))), 4)
    ci95_u_pmax <- round(1 / (1 + exp(-(log(pmax_safe / (1 - pmax_safe)) + 1.96 * se_etamax))), 4)

    gap_val <- p_max - p_min
    ci95_l_gap <- round(pmax(gap_val - 1.96 * se_gap, 0), 4)
    ci95_u_gap <- round(pmin(gap_val + 1.96 * se_gap, 1), 4)

    data.frame(
      Item = item_names,
      Attributes_Required = as.integer(rowSums(Q)),
      # Link Scale
      Logit_Intercept = round(logit_p0, 3),
      SE_Intercept = round(se_b0, 4),
      Main_Effects_Mean = round(est_effects, 4),
      SE_Main_Effects_Mean = round(se_effects, 4),
      # Probability Scale
      P_Min = round(p_min, 4),
      SE_P_Min = round(se_p0, 4),
      CI95_Lower_Pmin = ci95_l_p0,
      CI95_Upper_Pmin = ci95_u_p0,
      P_Max = round(p_max, 4),
      SE_P_Max = round(se_pmax, 4),
      CI95_Lower_Pmax = ci95_l_pmax,
      CI95_Upper_Pmax = ci95_u_pmax,
      Saturated_Gap = round(gap_val, 4),
      SE_Saturated_Gap = round(se_gap, 4),
      CI95_Lower_Gap = ci95_l_gap,
      CI95_Upper_Gap = ci95_u_gap,
      Discrimination_Gap = round(gap_val, 4),
      SE_Discrimination_Gap = round(se_gap, 4),
      Boundary_Status = ifelse(p_min <= 0.015 | p_max >= 0.985, "Boundary Flag", "Interior"),
      SE_Type = if (use_full) "OPG, item parameters jointly (equivalent to GDINA SE.type = 2)" else "OPG, item-wise blocks (fallback when the joint information matrix is singular)",
      SE_Status = status_vec,
      stringsAsFactors = FALSE
    )
  }

  # Structural parameters per item (intercept, main effects, interactions, or category probabilities)
  structural_params <- vector("list", J)
  names(structural_params) <- item_names
  for (j in seq_len(J)) {
    req_k <- which(Q[j, ] == 1L)
    K_j <- length(req_k)
    if (K_j == 0) next
    red_pat <- patterns[, req_k, drop = FALSE]
    uniq_keys <- sort(unique(apply(red_pat, 1, paste0, collapse = "")))
    red_keys <- apply(red_pat, 1, paste0, collapse = "")
    valid_j <- which(!is.na(X[, j]))
    X_valid_j <- X[valid_j, j]
    post_valid_j <- post_final[valid_j, , drop = FALSE]
    I_m <- numeric(length(uniq_keys))
    R_m <- numeric(length(uniq_keys))
    for (m_idx in seq_along(uniq_keys)) {
      match_rows <- which(red_keys == uniq_keys[m_idx])
      post_sub <- post_valid_j[, match_rows, drop = FALSE]
      exp_count <- sum(post_sub)
      I_m[m_idx] <- exp_count
      R_m[m_idx] <- sum(rowSums(post_sub) * X_valid_j)
    }
    P_obs <- ifelse(I_m > 1e-4, R_m / I_m, 0.5)
    uniq_mat <- do.call(rbind, lapply(uniq_keys, function(k) as.integer(strsplit(k, "")[[1]])))
    var_names <- paste0("Att_", seq_along(req_k))
    colnames(uniq_mat) <- var_names
    des_df <- as.data.frame(uniq_mat)

    if (model == "LCDM") {
      des_df$succ <- round(R_m)
      des_df$fail <- pmax(round(I_m - R_m), 0)
      rhs <- if (length(var_names) > 1) paste(var_names, collapse = " * ") else var_names[1]
      form <- as.formula(paste("cbind(succ, fail) ~", rhs))
      fit_glm <- tryCatch(suppressWarnings(glm(form, data = des_df, family = binomial())), error = function(e) NULL)
      structural_params[[j]] <- if (!is.null(fit_glm)) coef(fit_glm) else numeric(0)
    } else if (model == "LLM") {
      des_df$succ <- round(R_m)
      des_df$fail <- pmax(round(I_m - R_m), 0)
      form <- as.formula(paste("cbind(succ, fail) ~", paste(var_names, collapse = " + ")))
      fit_glm <- tryCatch(suppressWarnings(glm(form, data = des_df, family = binomial())), error = function(e) NULL)
      structural_params[[j]] <- if (!is.null(fit_glm)) coef(fit_glm) else numeric(0)
    } else if (model == "A-CDM") {
      # [PATCH] report the fitted ML additive coefficients (P_mat is exactly additive), not a WLS refit
      des_df$P_target <- vapply(uniq_keys, function(k) P_mat[which(red_keys == k)[1], j], numeric(1))
      form <- as.formula(paste("P_target ~", paste(var_names, collapse = " + ")))
      fit_lm <- tryCatch(lm(form, data = des_df), error = function(e) NULL)
      structural_params[[j]] <- if (!is.null(fit_lm)) coef(fit_lm) else numeric(0)
    } else if (model %in% c("DINA", "DINO")) {
      cond <- if (model == "DINA") (rowSums(red_pat) == length(req_k)) else (rowSums(red_pat) > 0)
      idx0 <- which(!cond); idx1 <- which(cond)
      structural_params[[j]] <- c(Guessing = mean(P_mat[idx0, j]), Slipping = 1 - mean(P_mat[idx1, j]))
    } else if (model == "G-DINA") {
      structural_params[[j]] <- setNames(P_obs, uniq_keys)
    }
  }

  n_bound <- sum(item_params$Boundary_Status == "Boundary Flag")

  # Model summary string
  summary_text <- c(
    paste("Model:", model),
    paste("Engine: PCDS Native MML-EM Engine"),
    paste("Sample Size (N):", N),
    paste("Items (J):", J),
    paste("Attributes (K):", K),
    paste("Latent Classes (2^K):", L),
    paste("Converged:", if (converged) "Yes" else "No (Max iterations reached)"),
    paste("EM Iterations:", n_iter),
    paste("Final Parameter Change:", sprintf("%.6f", final_change)),
    paste("Log-Likelihood:", sprintf("%.4f", loglik)),
    paste("Initial Log-Likelihood:", sprintf("%.4f", loglik_hist[1])),
    paste("Final Log-Likelihood:", sprintf("%.4f", loglik)),
    paste("Deviance (-2LL):", sprintf("%.4f", deviance)),
    paste("Parameters (npar):", npar_total),
    paste("AIC:", sprintf("%.4f", aic)),
    paste("BIC:", sprintf("%.4f", bic)),
    paste("CAIC:", sprintf("%.4f", caic)),
    paste("SABIC:", sprintf("%.4f", sabic)),
    paste("Boundary Parameters Flagged:", n_bound),
    paste("Standard Errors Note:", if (model %in% c("DINA", "DINO")) "Standard errors from the outer product of individual score vectors for the item parameters (empirically equal to GDINA SE.type = 2; they do not include uncertainty in the latent-class proportions, so they are about 1-6% smaller than GDINA SE.type = 3); conditional SEs (SE_cond) also reported" else "Item-parameter OPG standard errors (empirically equal to GDINA SE.type = 2; about 1-6% smaller than SE.type = 3). P_Min/P_Max are P(X=1) for the groups mastering none / all required attributes")
  )

  # Standardized result S3 object
  structure(
    list(
      model = model,
      engine = "PCDS::Native_EM",
      estimator = estimator,
      conv_crit = conv_crit,
      converged = converged,
      n_iter = n_iter,
      iterations = n_iter,
      max_change = final_change,
      delta = final_change,
      logLik = loglik,
      logPosterior = log_posterior,
      deviance = deviance,
      penalized_deviance = penalized_deviance,
      prior_penalty = penalized_deviance - deviance,
      npar = npar_total,
      nobs = N,
      AIC = aic,
      BIC = bic,
      CAIC = caic,
      SABIC = sabic,
      P_matrix = P_mat,
      class_probabilities = p_alpha,
      patterns = patterns,
      posterior = post_final,
      Q = Q,          # [PATCH] stored for empirical Q-matrix validation
      data = X,
      map = map_matrix,
      mp = mp_matrix,
      item_params = item_params,
      structural_params = structural_params,
      logLik_history = loglik_hist,
      delta_history = delta_hist,
      n_boundary = n_bound,
      summary = summary_text,
      raw_fit = NULL
    ),
    class = c("pcds_model_fit", "list")
  )
}

# ---------------------------------------------------------------------------
# GDINA-package result standardisation
# The GDINA package orders latent classes with the FIRST attribute varying
# fastest, while PCDS orders patterns by sum score. All GDINA-derived matrices
# are therefore expressed in GDINA's own pattern order (stored in $patterns) so
# posterior / P_matrix / class_probabilities stay mutually aligned.
# ---------------------------------------------------------------------------
pcds_gdina_patterns <- function(fit, K) {
  att <- tryCatch(as.matrix(GDINA::extract(fit, "attributepattern")), error = function(e) NULL)
  ok <- !is.null(att) && nrow(att) == 2^K && ncol(att) == K && all(att %in% c(0, 1))
  pats <- if (ok) att else {
    g <- as.matrix(expand.grid(lapply(seq_len(K), function(x) c(0L, 1L))))
    g
  }
  storage.mode(pats) <- "integer"
  colnames(pats) <- paste0("A", seq_len(K))
  rownames(pats) <- NULL
  pats
}

pcds_gdina_group_probs <- function(fit, Q, patterns, model, item_names) {
  cf <- tryCatch(stats::coef(fit, what = "catprob"), error = function(e) NULL)
  if (is.null(cf)) cf <- tryCatch(GDINA::extract(fit, "catprob.parm"), error = function(e) NULL)
  J <- nrow(Q); L <- nrow(patterns)
  if (is.null(cf) || length(cf) != J) return(NULL)
  P <- matrix(NA_real_, L, J)
  for (j in seq_len(J)) {
    v <- cf[[j]]
    if (is.list(v)) v <- v[[length(v)]]
    v <- unlist(v)
    req <- which(Q[j, ] == 1L); Kj <- length(req)
    if (Kj == 0 || is.null(v)) return(NULL)
    red <- patterns[, req, drop = FALSE]
    nm <- names(v)
    if (length(v) == 2^Kj) {
      key_l <- apply(red, 1, paste0, collapse = "")
      keys <- if (!is.null(nm)) sub("^P\\(([01]+)\\).*$", "\\1", nm) else NULL
      if (!is.null(keys) && all(grepl("^[01]+$", keys)) && all(nchar(keys) == Kj) && setequal(keys, key_l)) {
        P[, j] <- as.numeric(v[match(key_l, keys)])
      } else {
        idx <- 1 + as.vector(red %*% (2^(seq_len(Kj) - 1)))   # first attribute fastest
        P[, j] <- as.numeric(v)[idx]
      }
    } else if (length(v) == 2 && model %in% c("DINA", "DINO")) {
      eta <- if (model == "DINA") rowSums(red) == Kj else rowSums(red) > 0
      P[, j] <- as.numeric(v)[ifelse(eta, 2, 1)]
    } else {
      return(NULL)
    }
  }
  if (any(!is.finite(P))) return(NULL)
  P <- pmin(pmax(P, 1e-6), 1 - 1e-6)
  colnames(P) <- item_names
  P
}

pcds_posterior_from_P <- function(X, P, prior) {
  N <- nrow(X); L <- nrow(P)
  logP <- log(P); log1P <- log(1 - P)
  Xo <- X; Xo[is.na(Xo)] <- 0; obs <- !is.na(X)
  ll <- (Xo * obs) %*% t(logP) + ((1 - Xo) * obs) %*% t(log1P)   # N x L
  lj <- sweep(ll, 2, log(pmax(prior, 1e-12)), "+")
  mx <- apply(lj, 1, max)
  e <- exp(lj - mx)
  e / rowSums(e)
}

pcds_gdina_item_table <- function(P, Q, patterns, model, item_names) {
  J <- ncol(P)
  g <- vapply(seq_len(J), function(j) { r <- which(Q[j, ] == 1L); P[which(rowSums(patterns[, r, drop = FALSE]) == 0)[1], j] }, numeric(1))
  hi <- vapply(seq_len(J), function(j) { r <- which(Q[j, ] == 1L); P[which(rowSums(patterns[, r, drop = FALSE]) == length(r))[1], j] }, numeric(1))
  out <- data.frame(
    Item = item_names,
    Attributes_Required = rowSums(Q),
    P_0 = round(g, 4),
    P_1 = round(hi, 4),
    Discrimination = round(hi - g, 4),
    stringsAsFactors = FALSE
  )
  if (model %in% c("DINA", "DINO")) {
    out$Guessing <- round(g, 4); out$Slipping <- round(1 - hi, 4)
    out$g <- out$Guessing; out$s <- out$Slipping
    out$Monotonicity_Gap <- round(hi - g, 4)
    out$Boundary_Status <- ifelse(g <= 0.015 | (1 - hi) <= 0.015 | g >= 0.985 | (1 - hi) >= 0.985, "Boundary Flag", "Interior")
  }
  rownames(out) <- item_names
  out
}


#' Universal CDM estimation dispatcher
#' Attempts GDINA package first if available and requested; otherwise uses native EM engine.
#'
#' @param dat Respondent matrix (0/1)
#' @param Q Q-matrix (0/1)
#' @param model Model type
#' @param engine "auto", "GDINA", or "native"
#' @param max_iter Maximum EM iterations
#' @param tol Convergence tolerance on parameter change or relative log-likelihood
#' @param seed Random seed
#' @param estimator Character: "regularized" (Beta(1.05, 1.05) MAP smoothing) or "mle" (pure empirical MLE)
#' @param conv_crit Convergence criterion: "both", "relative_loglik", or "param_change"
#' @param start_values Optional list with P_matrix and class_probabilities for warm starts
#' @param n_starts Number of EM starts for the native engine (1 = deterministic start only).
#'   Additional starts use random item parameters and class proportions; the solution with the
#'   highest log-likelihood is returned and all starts are listed in $multistart.
#' @return A standardized pcds_model_fit S3 object
pcds_fit_cdm <- function(dat, Q, model = c("DINA", "DINO", "G-DINA", "A-CDM", "LLM", "LCDM"),
                         engine = c("auto", "GDINA", "native"),
                         max_iter = 5000, tol = 1e-6, seed = 2026,
                         estimator = c("mle", "regularized"),
                         conv_crit = c("both", "relative_loglik", "param_change"),
                         start_values = NULL, n_starts = 1) {
  model <- match.arg(model)
  engine <- match.arg(engine)
  estimator <- match.arg(estimator)
  conv_crit <- match.arg(conv_crit)

  dat <- data.matrix(as.data.frame(dat))
  Q <- data.matrix(as.data.frame(Q))
  storage.mode(dat) <- "numeric"
  storage.mode(Q) <- "integer"

  has_gdina <- requireNamespace("GDINA", quietly = TRUE)

  # Choose execution path
  use_gdina <- (engine == "GDINA") || (engine == "auto" && has_gdina)

  if (engine == "GDINA" && !has_gdina) {
    stop("Package 'GDINA' is not installed. Choose 'native' engine or install GDINA.")
  }

  if (use_gdina) {
    pcds_local_seed(seed)
    gdina_model_map <- c(
      DINA = "DINA",
      DINO = "DINO",
      `G-DINA` = "GDINA",
      `A-CDM` = "ACDM",
      LLM = "LLM",          # [PATCH] GDINA's LLM is the additive logit model; no linkfunc needed
      LCDM = "logitGDINA"   # [PATCH] saturated logit-link G-DINA (= LCDM); was "GDINA" + linkfunc
    )

    fit <- tryCatch({
      GDINA::GDINA(
        dat = dat,
        Q = Q,
        model = unname(gdina_model_map[[model]]),
        # [PATCH] 'linkfunc' removed: GDINA only uses it for model = "UDF". Passing
        # linkfunc = "identity" made model = "LLM" return the A-CDM solution.
        control = list(maxitr = max_iter, conv.crit = tol),
        verbose = 0  # [PATCH 1.1.0] no per-iteration console output
      )
    }, error = function(e) e)

    if (inherits(fit, "error")) {
      # If GDINA encounters numerical issues, fallback to native engine with informative notice
      warning(paste("GDINA failed:", conditionMessage(fit), "- Falling back to PCDS native EM engine."))
      return(pcds_native_em(dat, Q, model = model, max_iter = max_iter, tol = tol,
                            estimator = estimator, conv_crit = conv_crit, start_values = start_values))
    }

    # Extract standardized fields from GDINA object
    loglik <- tryCatch(pcds_scalar(GDINA::extract(fit, "logLik")), error = function(e) NA_real_)
    dev <- tryCatch(pcds_scalar(GDINA::extract(fit, "deviance")), error = function(e) NA_real_)
    aic <- tryCatch(pcds_scalar(GDINA::extract(fit, "AIC")), error = function(e) NA_real_)
    bic <- tryCatch(pcds_scalar(GDINA::extract(fit, "BIC")), error = function(e) NA_real_)
    caic <- tryCatch(pcds_scalar(GDINA::extract(fit, "CAIC")), error = function(e) NA_real_)
    sabic <- tryCatch(pcds_scalar(GDINA::extract(fit, "SABIC")), error = function(e) NA_real_)
    npar <- tryCatch(as.integer(pcds_scalar(GDINA::extract(fit, "npar"))), error = function(e) NA_integer_)
    nobs <- tryCatch(as.integer(pcds_scalar(GDINA::extract(fit, "nobs"))), error = function(e) nrow(dat))
    nitr <- tryCatch(as.integer(pcds_scalar(GDINA::extract(fit, "nitr"))), error = function(e) NA_integer_)
    # [PATCH 1.0.3] GDINA::extract(fit, "convergence") returns TRUE/FALSE (or NA when
    # undetermined), not an integer code. Earlier versions tested for 0L, so every
    # GDINA fit was reported as not converged. NA falls back to the iteration count.
    conv <- tryCatch({
      cv <- as.logical(pcds_scalar(GDINA::extract(fit, "convergence")))
      if (length(cv) == 1 && !is.na(cv)) cv else (!is.na(nitr) && nitr < max_iter)
    }, error = function(e) !is.na(nitr) && nitr < max_iter)

    # Person classifications & posteriors (standardised to GDINA's own pattern order)
    K <- ncol(Q); J <- ncol(dat)
    item_names <- colnames(dat) %||% paste0("Item_", seq_len(J))
    patterns <- pcds_gdina_patterns(fit, K)
    L <- nrow(patterns)

    P_mat <- pcds_gdina_group_probs(fit, Q, patterns, model, item_names)

    # [PATCH] Estimated latent-class proportions. GDINA stores them as extract(fit, "posterior.prob")
    # (a 1 x L vector in attributepattern order); extract(fit, "prior") does not exist, so the old code
    # always fell back to a UNIFORM prior when classifying examinees (MAP agreement 52-92% with GDINA).
    valid_prior <- function(v) !is.null(v) && length(v) == L && all(is.finite(v)) && abs(sum(v) - 1) < 1e-3
    prior <- NULL
    for (w in c("posterior.prob", "att.prior")) {
      cand <- tryCatch(as.numeric(GDINA::extract(fit, w)), error = function(e) NULL)
      if (valid_prior(cand)) { prior <- cand; break }
    }
    if (is.null(prior)) {
      warning("GDINA latent-class proportions could not be extracted - falling back to PCDS native EM engine.")
      return(pcds_native_em(dat, Q, model = model, max_iter = max_iter, tol = tol,
                            estimator = estimator, conv_crit = conv_crit, start_values = start_values))
    }
    # Individual posteriors from the final item parameters and the estimated class proportions
    post_raw <- if (!is.null(P_mat)) pcds_posterior_from_P(dat, P_mat, prior) else NULL
    if (!is.null(post_raw)) { colnames(post_raw) <- NULL; rownames(post_raw) <- rownames(dat) }

    # MAP / MP: prefer values derived from the aligned posterior (always consistent with $patterns)
    if (!is.null(post_raw)) {
      map <- patterns[max.col(post_raw, ties.method = "first"), , drop = FALSE]
      mp <- post_raw %*% patterns
      rownames(map) <- rownames(mp) <- rownames(dat) %||% paste0("P", seq_len(nrow(dat)))
      storage.mode(map) <- "integer"
    } else {
      map_raw <- tryCatch(GDINA::personparm(fit, what = "MAP"), error = function(e) NULL)
      map <- pcds_normalize_person_matrix(map_raw, nrow(dat), ncol(Q), binary = TRUE)
      mp_raw <- tryCatch(GDINA::personparm(fit, what = "mp"), error = function(e) NULL)
      mp <- pcds_normalize_person_matrix(mp_raw, nrow(dat), ncol(Q), binary = FALSE)
    }

    item_par <- if (!is.null(P_mat)) {
      pcds_gdina_item_table(P_mat, Q, patterns, model, item_names)
    } else {
      tryCatch({
        cf <- stats::coef(fit, what = "gs")
        df <- as.data.frame(cf)
        if (!all(c("guessing", "slip") %in% names(df))) df <- data.frame()
        df
      }, error = function(e) data.frame())
    }
    p_mat_raw <- P_mat

    # Safety net: if GDINA output could not be standardised, never return a half-empty
    # object (it would blank Diagnostics) - use the PCDS native engine instead.
    if (is.null(post_raw) || is.null(map) || is.null(mp) || is.null(P_mat)) {
      warning("GDINA output could not be standardised (posterior/P-matrix missing) - falling back to PCDS native EM engine.")
      return(pcds_native_em(dat, Q, model = model, max_iter = max_iter, tol = tol,
                            estimator = estimator, conv_crit = conv_crit, start_values = start_values))
    }

    structure(
      list(
        model = model,
        engine = "GDINA::GDINA",
        estimator = "mle",
        conv_crit = "param_change",
        converged = conv,
        n_iter = nitr,
        iterations = nitr,
        max_change = NA_real_,
        delta = NA_real_,
        logLik = loglik,
        logPosterior = loglik,
        deviance = dev,
        penalized_deviance = dev,
        prior_penalty = 0,
        npar = npar,
        nobs = nobs,
        AIC = aic,
        BIC = bic,
        CAIC = caic,
        SABIC = sabic,
        P_matrix = p_mat_raw,
        class_probabilities = prior,
        patterns = patterns,
        posterior = post_raw,
        map = map,
        mp = mp,
        item_params = item_par,
        logLik_history = numeric(0),
        delta_history = numeric(0),
        n_boundary = 0,
        summary = capture.output(print(fit)),
        raw_fit = fit
      ),
      class = c("pcds_model_fit", "list")
    )
  } else {
    # Warm-start heuristic for saturated models: start from a short A-CDM run
    if (model %in% c("G-DINA", "LCDM") && is.null(start_values)) {
      warm_fit <- tryCatch(
        pcds_native_em(dat, Q, model = "A-CDM", max_iter = 80, tol = tol * 2,
                       estimator = estimator, conv_crit = conv_crit),
        error = function(e) NULL
      )
      if (!is.null(warm_fit) && isTRUE(warm_fit$converged)) {
        start_values <- list(P_matrix = warm_fit$P_matrix, class_probabilities = warm_fit$class_probabilities)
      }
    }

    # Native EM Engine execution (start 1 = deterministic / warm start)
    fit <- pcds_native_em(dat, Q, model = model, max_iter = max_iter, tol = tol,
                          estimator = estimator, conv_crit = conv_crit, start_values = start_values)

    # [PATCH] Multi-start: with many latent classes relative to N the likelihood is often multimodal
    n_starts <- max(1L, as.integer(n_starts))
    ms <- data.frame(start = 1L, type = if (is.null(start_values)) "default" else "warm",
                     logLik = fit$logLik, converged = fit$converged, n_iter = fit$n_iter,
                     stringsAsFactors = FALSE)
    if (n_starts > 1) {
      K <- ncol(Q); J <- ncol(dat)
      pats <- generate_attribute_patterns(K); L <- nrow(pats)
      old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
      on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
      set.seed(seed)
      for (st in 2:n_starts) {
        if (model == "A-CDM" && st == 2) {
          # [PATCH] alternative start path: least-squares updates first (CDM-style), then exact ML
          f_s <- tryCatch(pcds_native_em(dat, Q, model = model, max_iter = max_iter, tol = tol,
                                         estimator = estimator, conv_crit = conv_crit, acdm_wls_iter = 200),
                          error = function(e) NULL)
          if (!is.null(f_s)) {
            ms <- rbind(ms, data.frame(start = st, type = "wls_path", logLik = f_s$logLik,
                                       converged = f_s$converged, n_iter = f_s$n_iter, stringsAsFactors = FALSE))
            if (is.finite(f_s$logLik) && f_s$logLik > fit$logLik + 1e-8) fit <- f_s
          }
          next
        }
        P0 <- matrix(0.5, L, J)
        for (j in seq_len(J)) {
          rk <- which(Q[j, ] == 1L); if (length(rk) == 0) rk <- seq_len(K)
          ratio <- rowSums(pats[, rk, drop = FALSE]) / length(rk)
          g <- stats::runif(1, 0.05, 0.35); top <- stats::runif(1, 0.65, 0.95)
          P0[, j] <- g + (top - g) * ratio^exp(stats::runif(1, -1, 1))
          if (model %in% c("G-DINA", "LCDM")) P0[, j] <- P0[, j] + stats::rnorm(L, 0, 0.03)
          P0[, j] <- pmin(pmax(P0[, j], 0.02), 0.98)
        }
        w <- stats::rgamma(L, 1); w <- w / sum(w)
        f_s <- tryCatch(pcds_native_em(dat, Q, model = model, max_iter = max_iter, tol = tol,
                                       estimator = estimator, conv_crit = conv_crit,
                                       start_values = list(P_matrix = P0, class_probabilities = w)),
                        error = function(e) NULL)
        if (is.null(f_s)) next
        ms <- rbind(ms, data.frame(start = st, type = "random", logLik = f_s$logLik,
                                   converged = f_s$converged, n_iter = f_s$n_iter, stringsAsFactors = FALSE))
        if (is.finite(f_s$logLik) && f_s$logLik > fit$logLik + 1e-8) fit <- f_s
      }
    }
    ms$selected <- seq_len(nrow(ms)) == which.max(ms$logLik)
    fit$multistart <- ms
    best <- max(ms$logLik)
    fit$multistart_summary <- list(
      n_starts = nrow(ms),
      n_at_best = sum(ms$logLik > best - 0.01),
      logLik_range = diff(range(ms$logLik))
    )

    # [PATCH] Sparse latent-class warning: many classes per examinee -> multimodal likelihood
    L_cls <- 2^ncol(Q)
    notes <- character(0)
    if (nrow(dat) / L_cls < 20) {
      notes <- c(notes, sprintf(paste0(
        "Only %.1f examinees per latent class (N = %d, 2^K = %d). The likelihood may have several ",
        "local maxima; %s"), nrow(dat) / L_cls, nrow(dat), L_cls,
        if (n_starts > 1) sprintf("%d of %d starts reached the best log-likelihood.",
                                  fit$multistart_summary$n_at_best, nrow(ms))
        else "use n_starts >= 10 and compare solutions."))
    }
    if (nrow(ms) > 1 && fit$multistart_summary$n_at_best < 2) {
      notes <- c(notes, "The best log-likelihood was reached by only one start; consider more starts.")
    }
    fit$diagnostic_notes <- notes
    if (length(notes)) fit$summary <- c(fit$summary, paste("Note:", notes))
    fit
  }
}

