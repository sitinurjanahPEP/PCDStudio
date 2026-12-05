`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# DT is a package dependency (Imports), so the former fallback renderer is no longer needed.


pcds_card <- function(title, ..., subtitle = NULL, icon_name = NULL, header_badge = NULL, footer = NULL, class = NULL) {
  card_cls <- paste(c("pcds-card", class), collapse = " ")
  div(class = card_cls,
    div(class = "card-heading",
      div(class = "card-title-group",
        div(class = "card-title", title),
        if (!is.null(subtitle)) div(class = "card-subtitle", subtitle)
      ),
      div(class = "card-actions",
        if (!is.null(header_badge)) div(class = "card-badge", header_badge),
        if (!is.null(icon_name)) div(class = "card-icon", icon(icon_name))
      )
    ),
    div(class = "card-body-content", ...),
    if (!is.null(footer)) div(class = "card-footer-content", footer)
  )
}

pcds_notice <- function(type = c("info", "warning", "success", "danger"), title, message, icon_name = NULL) {
  type <- match.arg(type)
  default_icons <- c(
    info = "circle-info",
    warning = "triangle-exclamation",
    success = "circle-check",
    danger = "circle-xmark"
  )
  ic <- icon_name %||% default_icons[[type]]
  div(class = paste("pcds-notice", type),
    div(class = "notice-icon-wrapper", icon(ic)),
    div(class = "notice-content",
      div(class = "notice-title", title),
      div(class = "notice-message", message)
    )
  )
}

pcds_stat_card <- function(label, value_ui, foot_text = NULL, icon_name = "chart-simple", is_text = FALSE) {
  val_cls <- if (is_text) "metric-value metric-text" else "metric-value"
  div(class = "metric-card",
    div(class = "metric-card-header",
      div(class = "metric-label", label),
      div(class = "metric-icon-box", icon(icon_name))
    ),
    div(class = val_cls, value_ui),
    if (!is.null(foot_text)) div(class = "metric-foot", foot_text)
  )
}

validate_binary_data <- function(dat) {
  if (!is.data.frame(dat) || nrow(dat) < 2 || ncol(dat) < 2) {
    return(list(ok = FALSE, message = "Response data must contain at least two respondents and two items."))
  }
  if (anyDuplicated(names(dat))) {
    return(list(ok = FALSE, message = "Item names must be unique. Rename duplicated item columns."))
  }
  numeric_cols <- vapply(dat, function(x) is.numeric(x) || is.integer(x), logical(1))
  if (!all(numeric_cols)) {
    return(list(ok = FALSE, message = "All response columns must be numeric 0/1. Remove IDs and non-response variables."))
  }
  vals <- unlist(dat, use.names = FALSE)
  vals <- vals[!is.na(vals)]
  if (!length(vals)) return(list(ok = FALSE, message = "No observed responses were found."))
  if (!all(vals %in% c(0, 1))) {
    return(list(ok = FALSE, message = "Responses must be coded 0 and 1."))
  }
  if (any(colSums(!is.na(dat)) == 0)) {
    return(list(ok = FALSE, message = "At least one item contains only missing responses."))
  }
  list(ok = TRUE, message = "Data satisfy the basic dichotomous-response checks.")
}

validate_qmatrix <- function(Q, item_names = NULL, attribute_names = NULL) {
  if (is.null(Q) || !is.matrix(Q) || nrow(Q) < 1 || ncol(Q) < 1) {
    return(list(ok = FALSE, message = "Q-matrix must be a non-empty matrix."))
  }
  if (!is.numeric(Q) && !is.integer(Q)) {
    return(list(ok = FALSE, message = "Q-matrix entries must be numeric binary values (0/1)."))
  }
  if (anyNA(Q) || !all(Q %in% c(0, 1))) {
    return(list(ok = FALSE, message = "Q-matrix entries must be complete and binary (0/1)."))
  }
  if (!is.null(item_names) && length(item_names) != nrow(Q)) {
    return(list(ok = FALSE, message = sprintf(
      "Q-matrix has %d rows, but response data contain %d items.", nrow(Q), length(item_names)
    )))
  }
  if (!is.null(attribute_names) && length(attribute_names) != ncol(Q)) {
    return(list(ok = FALSE, message = sprintf(
      "Q-matrix has %d columns, but %d attributes are defined.", ncol(Q), length(attribute_names)
    )))
  }
  if (any(rowSums(Q) == 0)) {
    return(list(ok = FALSE, message = "At least one item has no assigned attribute."))
  }
  if (any(colSums(Q) == 0)) {
    return(list(ok = FALSE, message = "At least one attribute is not represented by any item."))
  }
  list(ok = TRUE, message = "Q-matrix passes basic structural checks.")
}

qmatrix_diagnostics <- function(Q, item_names = NULL, attribute_names = NULL) {
  basic <- validate_qmatrix(Q, item_names, attribute_names)
  if (!basic$ok) return(list(ok = FALSE, message = basic$message))
  if (is.null(rownames(Q))) rownames(Q) <- item_names %||% paste0("Item_", seq_len(nrow(Q)))
  if (is.null(colnames(Q))) colnames(Q) <- attribute_names %||% paste0("A", seq_len(ncol(Q)))

  item_coverage <- data.frame(
    Item = rownames(Q),
    Attributes_assigned = as.integer(rowSums(Q)),
    Assigned_attributes = apply(Q, 1, function(z) paste(colnames(Q)[z == 1], collapse = ", ")),
    stringsAsFactors = FALSE
  )
  attr_coverage <- data.frame(
    Attribute = colnames(Q),
    Items_assigned = as.integer(colSums(Q)),
    stringsAsFactors = FALSE
  )
  patterns <- apply(Q, 1, paste0, collapse = "")
  duplicate_patterns <- unique(patterns[duplicated(patterns) | duplicated(patterns, fromLast = TRUE)])
  duplicate_rows <- if (length(duplicate_patterns)) {
    data.frame(
      Pattern = duplicate_patterns,
      Items = vapply(duplicate_patterns, function(p) paste(rownames(Q)[patterns == p], collapse = ", "), character(1)),
      stringsAsFactors = FALSE
    )
  } else data.frame(Pattern = character(), Items = character())

  list(
    ok = TRUE, message = basic$message,
    item_coverage = item_coverage,
    attribute_coverage = attr_coverage,
    duplicate_patterns = duplicate_rows,
    n_items = nrow(Q), n_attributes = ncol(Q),
    n_unique_patterns = length(unique(patterns))
  )
}

read_pcds_file <- function(path, ext) {
  if (ext == "csv") {
    as.data.frame(read.csv(path, check.names = FALSE))
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Install package 'readxl' to import Excel files.")
    as.data.frame(readxl::read_excel(path))
  } else {
    stop("Supported formats: CSV and XLSX.")
  }
}


# Model metric extraction adapter. Supports both standardized pcds_model_fit
# objects and raw GDINA fitted model objects.
pcds_extract <- function(fit, what) {
  if (is.null(fit)) return(NULL)
  if (inherits(fit, "pcds_model_fit")) {
    switch(what,
      logLik = fit$logLik,
      deviance = fit$deviance,
      AIC = fit$AIC,
      BIC = fit$BIC,
      CAIC = fit$CAIC,
      SABIC = fit$SABIC,
      npar = fit$npar,
      nobs = fit$nobs,
      convergence = if (isTRUE(fit$converged)) 0L else 1L,
      nitr = fit$n_iter,
      NULL
    )
  } else if (requireNamespace("GDINA", quietly = TRUE)) {
    tryCatch(GDINA::extract(fit, what = what), error = function(e) NULL)
  } else {
    NULL
  }
}

pcds_scalar <- function(x) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || !is.finite(x)) return(NA_real_)
  as.numeric(x)
}

pcds_model_metrics <- function(result) {
  if (is.null(result)) return(data.frame())
  fit_obj <- if (inherits(result, "pcds_model_fit")) result else result$fit %||% result
  if (is.null(fit_obj)) return(data.frame())

  if (inherits(fit_obj, "pcds_model_fit")) {
    fields <- c("logLik", "deviance", "AIC", "BIC", "CAIC", "SABIC", "npar", "nobs", "convergence", "nitr")
    vals <- list(
      fit_obj$logLik, fit_obj$deviance, fit_obj$AIC, fit_obj$BIC,
      fit_obj$CAIC, fit_obj$SABIC, fit_obj$npar, fit_obj$nobs,
      if (isTRUE(fit_obj$converged)) 0 else 1, fit_obj$n_iter
    )
    num_vals <- vapply(vals, pcds_scalar, numeric(1))
    keep <- !is.na(num_vals)
    if (!any(keep)) return(data.frame())
    return(data.frame(Statistic = fields[keep], Value = num_vals[keep], stringsAsFactors = FALSE))
  }

  fields <- c("logLik", "deviance", "AIC", "BIC", "CAIC", "SABIC", "npar", "nobs", "convergence", "nitr")
  vals <- lapply(fields, function(nm) pcds_extract(fit_obj, nm))
  numeric_vals <- vapply(vals, function(x) pcds_scalar(x), numeric(1))
  keep <- !is.na(numeric_vals)
  if (!any(keep)) return(data.frame())
  data.frame(Statistic = fields[keep], Value = numeric_vals[keep], stringsAsFactors = FALSE)
}

pcds_item_fit <- function(result, N.resampling = 5000, randomseed = 2026, X = NULL) {
  if (is.null(result)) return(NULL)
  fit_obj <- if (inherits(result, "pcds_model_fit")) result else result$fit %||% result
  if (is.null(fit_obj)) return(NULL)

  # Path A: Raw GDINA object or pcds_model_fit with GDINA engine
  if (!is.null(fit_obj$raw_fit) && requireNamespace("GDINA", quietly = TRUE)) {
    fit_res <- tryCatch(
      GDINA::itemfit(
        fit_obj$raw_fit,
        person.sim = "post",
        p.adjust.methods = "holm",
        N.resampling = N.resampling,
        randomseed = randomseed
      ),
      error = function(e) structure(list(message = conditionMessage(e)), class = "pcds_itemfit_error")
    )
    if (inherits(fit_res, "pcds_itemfit_error")) return(fit_res)
    maxfit <- tryCatch(GDINA::extract(fit_res, what = "maxitemfit"), error = function(e) NULL)
    pfit <- tryCatch(GDINA::extract(fit_res, what = "p"), error = function(e) NULL)
    return(list(object = fit_res, maxitemfit = maxfit, proportion_correct = pfit))
  }

  # Path B: Native CDM Engine Item-Fit Diagnostic Evaluation
  if (inherits(fit_obj, "pcds_model_fit") && !is.null(fit_obj$P_matrix) && !is.null(fit_obj$posterior)) {
    P_mat <- fit_obj$P_matrix # L x J
    post <- fit_obj$posterior # N x L
    N <- fit_obj$nobs
    J <- ncol(P_mat)
    L <- nrow(P_mat)
    item_names <- colnames(P_mat) %||% paste0("Item_", seq_len(J))

    # Expected response proportion per item: sum_l P_lj * (sum_i post_il / N)
    class_weights <- colMeans(post) # Length L
    exp_prop <- as.vector(class_weights %*% P_mat)

    # Observed response proportion per item (from response matrix X or item_params)
    obs_prop <- if (!is.null(X)) {
      colMeans(as.matrix(X), na.rm = TRUE)
    } else if (!is.null(fit_obj$item_params$P_Mean)) {
      fit_obj$item_params$P_Mean
    } else {
      colMeans(P_mat)
    }

    resids <- obs_prop - exp_prop
    se_prop <- sqrt(pmax(exp_prop * (1 - exp_prop) / max(N, 1), 1e-8))
    z_scores <- resids / se_prop
    p_values <- 2 * (1 - pnorm(abs(z_scores)))
    adj_p <- p.adjust(p_values, method = "holm")
    rmsea <- sqrt(resids^2)

    # Compute item-pair bivariate correlation residuals
    mabr <- rep(0, J)
    maxbr <- rep(0, J)
    ld_count <- rep(0L, J)

    if (!is.null(X) && nrow(as.matrix(X)) == N) {
      X_mat <- as.matrix(X)
      P2_obs <- t(X_mat) %*% X_mat / max(N, 1)
      P2_exp <- matrix(0, J, J)
      for (l in seq_len(L)) {
        P2_exp <- P2_exp + class_weights[l] * (P_mat[l, ] %o% P_mat[l, ])
      }
      denom_o <- sqrt(pmax(obs_prop * (1 - obs_prop), 1e-6))
      denom_e <- sqrt(pmax(exp_prop * (1 - exp_prop), 1e-6))
      R_obs <- (P2_obs - (obs_prop %o% obs_prop)) / (denom_o %o% denom_o)
      R_exp <- (P2_exp - (exp_prop %o% exp_prop)) / (denom_e %o% denom_e)
      R_diff <- abs(R_obs - R_exp)
      diag(R_diff) <- 0

      mabr <- if (J > 1) rowMeans(R_diff) * J / (J - 1) else rep(0, J)
      maxbr <- apply(R_diff, 1, max)
      ld_count <- rowSums(R_diff > 0.10)
    }

    # Multi-criteria diagnostic evaluation
    status_flags <- vapply(seq_len(J), function(j) {
      if (adj_p[j] < 0.05 && maxbr[j] > 0.10) {
        "Misfit (Marginal & LD)"
      } else if (adj_p[j] < 0.05) {
        "Marginal Discrepancy (adj. p < .05)"
      } else if (maxbr[j] > 0.10) {
        sprintf("Local Dependence (%d pairs > .10)", ld_count[j])
      } else {
        "Adequate"
      }
    }, character(1))

    diag_table <- data.frame(
      Item = item_names,
      Observed_Prop = round(obs_prop, 4),
      Expected_Prop = round(exp_prop, 4),
      Residual = round(resids, 4),
      Z_Score = round(z_scores, 3),
      p_value = round(p_values, 4),
      adj_p_value = round(adj_p, 4),
      RMSEA = round(rmsea, 4),
      MABR = round(mabr, 3),
      MaxBR = round(maxbr, 3),
      LD_Flag_Count = as.integer(ld_count),
      Flag = ifelse(adj_p < 0.05, "Misfit (p < .05)", "Adequate"),
      Diagnostic_Status = status_flags,
      stringsAsFactors = FALSE
    )

    prop_table <- data.frame(
      Item = item_names,
      Observed = round(obs_prop, 4),
      Expected = round(exp_prop, 4),
      Difference = round(resids, 4),
      stringsAsFactors = FALSE
    )

    return(list(object = "PCDS_ItemFit", maxitemfit = diag_table, proportion_correct = prop_table))
  }

  NULL
}

pcds_normalize_person_matrix <- function(x, n_person, n_attr, binary=FALSE) {
  if (is.null(x)) return(NULL)

  # GDINA::personparm(..., what = "MAP") returns the K attribute
  # classifications plus an additional logical "multimodes" column.
  # Keep only the attribute columns before coercing to a numeric matrix.
  if (is.data.frame(x)) {
    attr_cols <- grep("^A[0-9]+$", names(x))
    if (length(attr_cols) >= n_attr) {
      x <- x[, attr_cols[seq_len(n_attr)], drop=FALSE]
    } else if ("multimodes" %in% names(x)) {
      x <- x[, setdiff(names(x), "multimodes"), drop=FALSE]
    }
  } else if (is.matrix(x) && !is.null(colnames(x))) {
    attr_cols <- grep("^A[0-9]+$", colnames(x))
    if (length(attr_cols) >= n_attr) {
      x <- x[, attr_cols[seq_len(n_attr)], drop=FALSE]
    } else if ("multimodes" %in% colnames(x)) {
      x <- x[, setdiff(colnames(x), "multimodes"), drop=FALSE]
    }
  }

  x <- tryCatch(as.matrix(x), error=function(e) NULL)
  if (is.null(x)) return(NULL)

  # Convert numeric-like columns safely; reject character labels or mixed data.
  suppressWarnings(storage.mode(x) <- "numeric")
  if (!is.numeric(x)) return(NULL)

  dx <- as.integer(dim(x))
  if (identical(dx, as.integer(c(n_attr, n_person)))) x <- t(x)
  if (!identical(as.integer(dim(x)), as.integer(c(n_person, n_attr)))) return(NULL)

  if (binary) {
    if (any(!is.finite(x)) || any(!(x %in% c(0,1)))) return(NULL)
  } else {
    if (any(!is.finite(x)) || any(x < 0 | x > 1)) return(NULL)
  }
  storage.mode(x) <- "numeric"
  x
}

pcds_person_classification <- function(result, n_person=NULL, n_attr=NULL) {
  if (is.null(result)) return(NULL)
  fit_obj <- if (inherits(result, "pcds_model_fit")) result else result$fit %||% result
  if (is.null(fit_obj)) return(NULL)

  # Direct retrieval from standardized pcds_model_fit object
  if (inherits(fit_obj, "pcds_model_fit") && !is.null(fit_obj$map)) {
    x <- fit_obj$map
    if (!is.null(n_person) && !is.null(n_attr)) {
      x <- pcds_normalize_person_matrix(x, n_person, n_attr, binary = TRUE)
    }
    if (!is.null(x)) colnames(x) <- paste0("A", seq_len(ncol(x)))
    return(x)
  }

  if (requireNamespace("GDINA", quietly = TRUE)) {
    raw_target <- if (!is.null(fit_obj$raw_fit)) fit_obj$raw_fit else fit_obj
    x <- tryCatch(GDINA::personparm(raw_target, what = "MAP"), error = function(e) NULL)
    if (is.null(n_person) || is.null(n_attr)) return(NULL)
    x <- pcds_normalize_person_matrix(x, n_person, n_attr, binary = TRUE)
    if (!is.null(x)) colnames(x) <- paste0("A", seq_len(ncol(x)))
    return(x)
  }
  NULL
}

pcds_person_mp <- function(result, n_person=NULL, n_attr=NULL) {
  if (is.null(result)) return(NULL)
  fit_obj <- if (inherits(result, "pcds_model_fit")) result else result$fit %||% result
  if (is.null(fit_obj)) return(NULL)

  # Direct retrieval from standardized pcds_model_fit object
  if (inherits(fit_obj, "pcds_model_fit") && !is.null(fit_obj$mp)) {
    x <- fit_obj$mp
    if (!is.null(n_person) && !is.null(n_attr)) {
      x <- pcds_normalize_person_matrix(x, n_person, n_attr, binary = FALSE)
    }
    if (!is.null(x)) colnames(x) <- paste0("A", seq_len(ncol(x)))
    return(x)
  }

  if (requireNamespace("GDINA", quietly = TRUE)) {
    raw_target <- if (!is.null(fit_obj$raw_fit)) fit_obj$raw_fit else fit_obj
    x <- tryCatch(GDINA::personparm(raw_target, what = "mp"), error = function(e) NULL)
    if (is.null(n_person) || is.null(n_attr)) return(NULL)
    x <- pcds_normalize_person_matrix(x, n_person, n_attr, binary = FALSE)
    if (!is.null(x)) colnames(x) <- paste0("A", seq_len(ncol(x)))
    return(x)
  }
  NULL
}


# [PATCH 1.1.1] Set a seed without leaving the user's random number stream changed.
# Saves .Random.seed and registers its restoration in the calling function.
pcds_local_seed <- function(seed, envir = parent.frame()) {
  old <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
    get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
  restore <- function() {
    if (is.null(old)) {
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
        rm(".Random.seed", envir = globalenv())
    } else assign(".Random.seed", old, envir = globalenv())
  }
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = envir)
  set.seed(seed)
  invisible(NULL)
}
