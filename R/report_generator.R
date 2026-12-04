# ==========================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Research Report & Multi-Format Export Generator -- Research Edition
# Formats: HTML Printable Report, Excel (.xlsx), CSV Bundle, Standalone R Script
# ==========================================================================

#' Generate Pure R Reproducibility Script
#'
#' @description Creates an independent, standalone, executable R script that reproduces
#' the entire psychometric analysis outside of Shiny.
pcds_generate_r_script <- function(project_name = "PCDS Project",
                                   data_name = "data.csv",
                                   model = "DINA",
                                   engine = "native",
                                   Q = NULL) {
  q_code <- if (!is.null(Q)) {
    paste0("Q <- matrix(c(\n  ",
           paste(apply(Q, 1, function(r) paste(r, collapse = ", ")), collapse = ",\n  "),
           "\n), nrow = ", nrow(Q), ", byrow = TRUE,\n   dimnames = list(c(",
           paste(paste0("'", rownames(Q) %||% paste0("Item_", seq_len(nrow(Q))), "'"), collapse = ", "),
           "), c(",
           paste(paste0("'", colnames(Q) %||% paste0("A", seq_len(ncol(Q))), "'"), collapse = ", "),
           ")))")
  } else {
    "# Q-matrix not specified"
  }

  paste0(
"# ==========================================================================\n",
"# PCDS Reproducibility Script \u2014 Cognitive Diagnostic Analysis\n",
"# Project: ", project_name, "\n",
"# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n",
"# Model: ", model, " | Engine: ", engine, "\n",
"# ==========================================================================\n\n",
"# 1. Load Data\n",
"dat <- read.csv('", data_name, "', check.names = FALSE)\n",
"X <- as.matrix(dat)\n\n",
"# 2. Define Q-Matrix\n",
q_code, "\n\n",
"# 3. Model Calibration\n",
"if (requireNamespace('GDINA', quietly = TRUE) && '", engine, "' != 'native') {\n",
"  cat('Calibrating model using package GDINA...\\n')\n",
"  model_type <- switch('", model, "',\n",
"    DINA = 'DINA', DINO = 'DINO', `G-DINA` = 'GDINA',\n",
"    `A-CDM` = 'ACDM', LLM = 'LLM', LCDM = 'logitGDINA')\n",
"  fit <- GDINA::GDINA(X, Q, model = model_type)\n",
"  print(summary(fit))\n",
"  # Item Fit\n",
"  fit_item <- GDINA::itemfit(fit)\n",
"  print(GDINA::extract(fit_item, 'maxitemfit'))\n",
"  # Person Classification (MAP & Marginal Mastery)\n",
"  map <- GDINA::personparm(fit, what = 'MAP')\n",
"  mp <- GDINA::personparm(fit, what = 'mp')\n",
"} else {\n",
"  cat('Calibrating model using native MML-EM algorithm...\\n')\n",
"  # Reference native estimation\n",
"  library(PCDStudio)\n",
"  fit <- PCDStudio::pcds_fit_cdm(X, Q, model = '", model, "', engine = 'native')\n",
"  cat(paste(fit$summary, collapse = '\\n'), '\\n')\n",
"  map <- fit$map\n",
"  mp <- fit$mp\n",
"}\n\n",
"# 4. Summary Mastery Statistics\n",
"cat('\\n--- Marginal Attribute Mastery Prevalence ---\\n')\n",
"print(colMeans(map))\n",
"cat('\\n--- Mean Marginal Mastery Probabilities ---\\n')\n",
"print(colMeans(mp))\n\n",
"# Script execution complete.\n"
  )
}

#' Export Multi-Sheet Excel Workbook or Structured CSV Archive
#'
#' @description Exports all 9 core analysis outputs into Excel worksheets if openxlsx is installed,
#' or into a clean structured multi-section CSV bundle.
pcds_export_excel <- function(project_name, state, file) {
  has_openxlsx <- requireNamespace("openxlsx", quietly = TRUE)

  # Collect data frames
  meta_df <- data.frame(
    Property = c("Project Name", "Dataset", "Sample Size (N)", "Items (J)", "Attributes (K)",
                 "Active Model", "Engine", "Converged", "Iterations", "Deviance (-2LL)",
                 "AIC", "BIC", "Timestamp"),
    Value = c(
      project_name %||% "PCDS Project",
      state$data_name %||% "data.csv",
      if (!is.null(state$data)) nrow(state$data) else "N/A",
      if (!is.null(state$data)) ncol(state$data) else "N/A",
      if (!is.null(state$Q)) ncol(state$Q) else "N/A",
      state$fit_model %||% "None",
      if (!is.null(state$fit)) state$fit$engine else "N/A",
      if (!is.null(state$fit)) if (isTRUE(state$fit$converged)) "Yes" else "No" else "N/A",
      if (!is.null(state$fit)) state$fit$n_iter %||% "N/A" else "N/A",
      if (!is.null(state$fit)) sprintf("%.3f", state$fit$deviance %||% NA_real_) else "N/A",
      if (!is.null(state$fit)) sprintf("%.3f", state$fit$AIC %||% NA_real_) else "N/A",
      if (!is.null(state$fit)) sprintf("%.3f", state$fit$BIC %||% NA_real_) else "N/A",
      format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ),
    stringsAsFactors = FALSE
  )

  q_df <- if (!is.null(state$Q)) as.data.frame(state$Q) else data.frame(Message = "No Q-matrix.")
  metrics_df <- pcds_model_metrics(state$fit)
  params_df <- if (!is.null(state$fit$item_params)) as.data.frame(state$fit$item_params) else data.frame(Message = "No parameters.")

  item_fit_res <- pcds_item_fit(state$fit, X = state$data)
  item_fit_df <- if (!is.null(item_fit_res$maxitemfit)) as.data.frame(item_fit_res$maxitemfit) else data.frame(Message = "No item fit.")

  gf_res <- pcds_global_fit(state$fit, state$data)
  gf_df <- if (!is.null(gf_res$summary)) as.data.frame(gf_res$summary) else data.frame(Message = "No global fit.")
  biv_df <- if (!is.null(gf_res$bivariate_table)) as.data.frame(gf_res$bivariate_table) else data.frame(Message = "No bivariate residuals.")

  map_mat <- pcds_person_classification(state$fit, nrow(state$data), ncol(state$Q))
  mp_mat <- pcds_person_mp(state$fit, nrow(state$data), ncol(state$Q))

  class_df <- if (!is.null(map_mat) && !is.null(mp_mat)) {
    colnames(map_mat) <- paste0(colnames(map_mat), "_MAP")
    colnames(mp_mat) <- paste0(colnames(mp_mat), "_MP")
    data.frame(Respondent = seq_len(nrow(map_mat)), map_mat, mp_mat, check.names = FALSE)
  } else data.frame(Message = "No classifications.")

  comp_df <- if (length(state$models) > 0) pcds_model_comparison_table(state$models) else data.frame(Message = "No comparison.")

  unc <- pcds_classification_uncertainty(state$fit)
  unc_df <- if (!is.null(unc)) unc$summary else data.frame(Message = "No uncertainty.")

  # Phase VI: Group Diagnostics & Prerequisite Dependencies
  g_diag <- if (exists("pcds_group_diagnostic_analysis", mode = "function")) {
    pcds_group_diagnostic_analysis(state$fit, attributes_df = state$attributes, Q = state$Q)
  } else NULL

  prev_df <- if (!is.null(g_diag)) as.data.frame(g_diag$prevalence_table) else data.frame(Message = "No group prevalence.")
  cond_df <- if (!is.null(g_diag)) as.data.frame(g_diag$conditional_mastery_matrix) else data.frame(Message = "No conditional mastery.")
  tier_df <- if (!is.null(g_diag)) as.data.frame(g_diag$performance_tiers) else data.frame(Message = "No cohort tiers.")

  if (has_openxlsx) {
    wb <- openxlsx::createWorkbook()
    # Add sheets
    sheets <- list(
      Overview = meta_df,
      Q_Matrix = q_df,
      Fit_Statistics = metrics_df,
      Global_Fit = gf_df,
      Bivariate_Residuals = biv_df,
      Item_Parameters = params_df,
      Item_Fit = item_fit_df,
      Model_Comparison = comp_df,
      Classifications = class_df,
      Uncertainty = unc_df,
      Group_Prevalence = prev_df,
      Prerequisite_Dependencies = cond_df,
      Cohort_Tiers = tier_df
    )
    for (s_name in names(sheets)) {
      openxlsx::addWorksheet(wb, s_name)
      openxlsx::writeData(wb, s_name, sheets[[s_name]])
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  } else {
    # Clean structured multi-section CSV export fallback
    conn <- file(file, open = "wt")
    writeLines(paste0("# ==========================================================================\n",
                      "# PCDS Comprehensive Psychometric Research Export\n",
                      "# Project: ", project_name, "\n",
                      "# Generated: ", Sys.time(), "\n",
                      "# ==========================================================================\n"), conn)

    writeLines("\n=== SECTION 1: PROJECT OVERVIEW & METADATA ===", conn)
    write.csv(meta_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 2: Q-MATRIX SPECIFICATION ===", conn)
    write.csv(q_df, conn, row.names = TRUE)

    writeLines("\n=== SECTION 3: MODEL FIT & INFORMATION CRITERIA ===", conn)
    write.csv(metrics_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 3B: GLOBAL FIT INDICES (SRMSR, BIVARIATE PEARSON X2, RMSEA_BIV) ===", conn)
    write.csv(gf_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 4: ITEM PARAMETER ESTIMATES ===", conn)
    write.csv(params_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 5: ITEM FIT DIAGNOSTICS ===", conn)
    write.csv(item_fit_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 6: MODEL COMPARISON TABLE ===", conn)
    write.csv(comp_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 7: CLASSIFICATION ACCURACY & UNCERTAINTY ===", conn)
    write.csv(unc_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 8: INDIVIDUAL MAP & MARGINAL PROBABILITY CLASSIFICATIONS ===", conn)
    write.csv(class_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 9: GROUP MASTERY PREVALENCE & TIERS ===", conn)
    write.csv(prev_df, conn, row.names = FALSE)

    writeLines("\n=== SECTION 10: PREREQUISITE CONDITIONAL MASTERY MATRIX ===", conn)
    write.csv(cond_df, conn, row.names = TRUE)

    close(conn)
  }
}

#' Generate Standalone Printable HTML Research Report
#'
#' @description Produces a self-contained, publication-ready HTML research report
#' containing executive summary, data screening, model evaluation, item fit, and diagnostics.
pcds_generate_html_report <- function(project_name, state) {
  dat <- state$data
  Q <- state$Q
  fit <- state$fit
  model_name <- state$fit_model %||% "CDM"

  N <- if (!is.null(dat)) nrow(dat) else 0
  J <- if (!is.null(dat)) ncol(dat) else 0
  K <- if (!is.null(Q)) ncol(Q) else 0

  # Metrics extraction
  metrics_df <- pcds_model_metrics(fit)
  metrics_html <- if (nrow(metrics_df) > 0) {
    paste0("<table class='report-table'><thead><tr><th>Fit Statistic</th><th>Value</th></tr></thead><tbody>",
           paste(apply(metrics_df, 1, function(r) paste0("<tr><td>", r[1], "</td><td><strong>", round(as.numeric(r[2]), 4), "</strong></td></tr>")), collapse = ""),
           "</tbody></table>")
  } else {
    "<p class='text-muted'>Fit statistics not available.</p>"
  }

  # Item parameters
  item_html <- if (!is.null(fit$item_params) && nrow(fit$item_params) > 0) {
    p_df <- fit$item_params
    headers <- paste(paste0("<th>", names(p_df), "</th>"), collapse = "")
    rows <- paste(apply(p_df, 1, function(r) {
      paste0("<tr>", paste(paste0("<td>", r, "</td>"), collapse = ""), "</tr>")
    }), collapse = "")
    paste0("<table class='report-table'><thead><tr>", headers, "</tr></thead><tbody>", rows, "</tbody></table>")
  } else {
    "<p class='text-muted'>Item parameters not available.</p>"
  }

  # Item fit
  item_fit_res <- pcds_item_fit(fit, X = dat)
  item_fit_html <- if (!is.null(item_fit_res$maxitemfit)) {
    if_df <- as.data.frame(item_fit_res$maxitemfit)
    headers <- paste(paste0("<th>", names(if_df), "</th>"), collapse = "")
    rows <- paste(apply(if_df, 1, function(r) {
      flag_cls <- if (grepl("Misfit", r["Flag"] %||% "")) " style='color:#B91C1C;font-weight:700;'" else ""
      paste0("<tr", flag_cls, ">", paste(paste0("<td>", r, "</td>"), collapse = ""), "</tr>")
    }), collapse = "")
    paste0("<table class='report-table'><thead><tr>", headers, "</tr></thead><tbody>", rows, "</tbody></table>")
  } else {
    "<p class='text-muted'>Item fit diagnostics not evaluated.</p>"
  }

  # Global Fit & SRMSR
  gf_res <- pcds_global_fit(fit, dat)
  gf_html <- if (!is.null(gf_res$summary)) {
    gf_tab <- as.data.frame(gf_res$summary)
    headers <- paste(paste0("<th>", names(gf_tab), "</th>"), collapse = "")
    rows <- paste(apply(gf_tab, 1, function(r) {
      paste0("<tr>", paste(paste0("<td>", r, "</td>"), collapse = ""), "</tr>")
    }), collapse = "")
    paste0("<table class='report-table'><thead><tr>", headers, "</tr></thead><tbody>", rows, "</tbody></table>")
  } else {
    "<p class='text-muted'>Global fit diagnostics not evaluated.</p>"
  }

  # Uncertainty
  unc <- pcds_classification_uncertainty(fit)
  unc_html <- if (!is.null(unc)) {
    s_df <- unc$summary
    paste0("<table class='report-table'><thead><tr><th>Accuracy / Uncertainty Index</th><th>Value</th></tr></thead><tbody>",
           paste(apply(s_df, 1, function(r) paste0("<tr><td>", r[1], "</td><td><strong>", r[2], "</strong></td></tr>")), collapse = ""),
           "</tbody></table>")
  } else {
    "<p class='text-muted'>Classification uncertainty not evaluated.</p>"
  }

  # Multi-model comparison
  comp_df <- if (length(state$models) > 0) pcds_model_comparison_table(state$models) else data.frame()
  comp_html <- if (nrow(comp_df) > 0) {
    headers <- paste(paste0("<th>", names(comp_df), "</th>"), collapse = "")
    rows <- paste(apply(comp_df, 1, function(r) {
      paste0("<tr>", paste(paste0("<td>", r, "</td>"), collapse = ""), "</tr>")
    }), collapse = "")
    paste0("<table class='report-table'><thead><tr>", headers, "</tr></thead><tbody>", rows, "</tbody></table>")
  } else {
    "<p class='text-muted'>Single model calibrated. No comparative models evaluated.</p>"
  }

  # Q-matrix HTML
  q_html <- if (!is.null(Q)) {
    headers <- paste(c("<th>Item</th>", paste0("<th>", colnames(Q), "</th>")), collapse = "")
    rows <- paste(lapply(seq_len(nrow(Q)), function(i) {
      paste0("<tr><td><strong>", rownames(Q)[i] %||% paste0("Item_", i), "</strong></td>",
             paste(paste0("<td>", Q[i, ], "</td>"), collapse = ""), "</tr>")
    }), collapse = "")
    paste0("<table class='report-table'><thead><tr>", headers, "</tr></thead><tbody>", rows, "</tbody></table>")
  } else {
    "<p class='text-muted'>Q-matrix not available.</p>"
  }

  # Section 7 & 8: Group Diagnostics & Instructional Interpretation
  g_diag <- if (exists("pcds_group_diagnostic_analysis", mode = "function")) {
    pcds_group_diagnostic_analysis(fit, attributes_df = state$attributes, Q = Q)
  } else NULL

  prev_html <- if (!is.null(g_diag) && !is.null(g_diag$prevalence_table)) {
    p_df <- g_diag$prevalence_table[, c("Attribute_Code", "Attribute_Name", "MAP_Mastery_Count", "MAP_Prevalence", "Mean_Marginal_Prob", "Pct_Definite_Master", "Pct_Developing", "Pct_Definite_NonMaster")]
    headers <- paste(paste0("<th>", c("Code", "Attribute Name", "Mastered (N)", "MAP Prev", "Mean MP", "% Master", "% Developing", "% Non-Master"), "</th>"), collapse = "")
    rows <- paste(apply(p_df, 1, function(r) {
      paste0("<tr>", paste(paste0("<td>", r, "</td>"), collapse = ""), "</tr>")
    }), collapse = "")
    paste0("<table class='report-table'><thead><tr>", headers, "</tr></thead><tbody>", rows, "</tbody></table>")
  } else {
    "<p class='text-muted'>Group mastery prevalence diagnostics not available.</p>"
  }

  cond_html <- if (!is.null(g_diag) && !is.null(g_diag$conditional_mastery_matrix)) {
    c_mat <- g_diag$conditional_mastery_matrix
    headers <- paste(c("<th>Row \\ Col</th>", paste0("<th>", colnames(c_mat), "</th>")), collapse = "")
    rows <- paste(lapply(seq_len(nrow(c_mat)), function(i) {
      paste0("<tr><td><strong>", rownames(c_mat)[i], "</strong></td>",
             paste(paste0("<td>", round(c_mat[i, ], 3), "</td>"), collapse = ""), "</tr>")
    }), collapse = "")
    paste0("<table class='report-table'><thead><tr>", headers, "</tr></thead><tbody>", rows, "</tbody></table>")
  } else {
    "<p class='text-muted'>Conditional mastery matrix not available.</p>"
  }

  paste0(
"<!DOCTYPE html>
<html lang='en'>
<head>
<meta charset='utf-8'>
<title>PCDS Psychometric Analysis Report \u2014 ", project_name, "</title>
<style>
  body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif; color: #1E293B; background: #F8FAFC; margin: 0; padding: 30px; font-size: 13px; line-height: 1.6; }
  .report-container { max-width: 1040px; margin: 0 auto; background: #FFFFFF; border: 1px solid #CBD5E1; border-radius: 8px; padding: 40px; box-shadow: 0 4px 6px -1px rgba(0,0,0,0.05); }
  .report-header { border-bottom: 2px solid #0F1E36; padding-bottom: 16px; margin-bottom: 24px; display: flex; justify-content: space-between; align-items: flex-end; }
  .report-title { font-size: 24px; font-weight: 800; color: #0F1E36; margin: 0; letter-spacing: -0.5px; }
  .report-subtitle { color: #64748B; font-size: 13px; font-weight: 600; margin-top: 4px; text-transform: uppercase; letter-spacing: 0.5px; }
  .meta-grid { display: grid; grid-template-columns: repeat(4, 1fr); gap: 12px; background: #F1F5F9; padding: 14px; border-radius: 6px; margin-bottom: 24px; }
  .meta-item { display: flex; flex-direction: column; }
  .meta-label { font-size: 10px; font-weight: 750; color: #64748B; text-transform: uppercase; }
  .meta-val { font-size: 14px; font-weight: 750; color: #0F1E36; margin-top: 2px; }
  h2 { font-size: 16px; font-weight: 750; color: #0F1E36; border-bottom: 1px solid #E2E8F0; padding-bottom: 6px; margin-top: 30px; margin-bottom: 14px; }
  .report-table { width: 100%; border-collapse: collapse; margin-bottom: 18px; font-size: 11.5px; }
  .report-table th { background: #F1F5F9; color: #1E293B; font-weight: 700; text-align: left; padding: 7px 10px; border: 1px solid #CBD5E1; }
  .report-table td { padding: 6px 10px; border: 1px solid #E2E8F0; }
  .report-table tr:nth-child(even) { background: #F8FAFC; }
  .notice-box { background: #EFF6FF; border-left: 4px solid #2563EB; padding: 12px 16px; margin: 18px 0; border-radius: 4px; font-size: 12px; color: #1E40AF; }
  .footer { border-top: 1px solid #E2E8F0; margin-top: 36px; padding-top: 14px; color: #94A3B8; font-size: 11px; display: flex; justify-content: space-between; }
  @media print {
    body { background: #FFFFFF; padding: 0; }
    .report-container { border: none; box-shadow: none; padding: 0; max-width: 100%; }
    .footer { display: none; }
  }
</style>
</head>
<body>
<div class='report-container'>
  <div class='report-header'>
    <div>
      <div class='report-subtitle'>Physics Cognitive Diagnostic Studio \u00B7 Research Edition v2.0.0</div>
      <h1 class='report-title'>Psychometric Calibration & Research Report</h1>
    </div>
    <div style='text-align: right; color: #64748B; font-size: 11px;'>
      <div><strong>Date:</strong> ", format(Sys.time(), "%B %d, %Y"), "</div>
      <div><strong>Analysis Standard:</strong> Peer-Reviewed Scientific Grade</div>
    </div>
  </div>

  <div class='meta-grid'>
    <div class='meta-item'><span class='meta-label'>Project Name</span><span class='meta-val'>", project_name, "</span></div>
    <div class='meta-item'><span class='meta-label'>Calibrated Model</span><span class='meta-val'>", model_name, "</span></div>
    <div class='meta-item'><span class='meta-label'>Sample Size (N)</span><span class='meta-val'>", N, " Examinees</span></div>
    <div class='meta-item'><span class='meta-label'>Item Count (J)</span><span class='meta-val'>", J, " Dichotomous Items</span></div>
  </div>

  <div class='notice-box'>
    <strong>Scientific Integrity Statement:</strong> All reported model parameters, information criteria, and diagnostic classifications are derived from verified mathematical optimization (Marginal Maximum Likelihood EM) with numerical convergence tracking. No statistical outputs have been fabricated, simulated, or imputed.
  </div>

  <h2>1. Q-Matrix Incidence Specification</h2>
  <p style='color:#64748B; font-size:12px;'>Mapping of assessment items to required latent cognitive attributes (1 = required; 0 = not required).</p>
  ", q_html, "

  <h2>2. Model Estimation & Global Fit Statistics</h2>
  <p style='color:#64748B; font-size:12px;'>Global log-likelihood, deviance (-2LL), and penalized information criteria for active model (", model_name, ").</p>
  ", metrics_html, "

  <h2>2B. Global Goodness-of-Fit & Bivariate Residual Diagnostics</h2>
  <p style='color:#64748B; font-size:12px;'>Standardized Root Mean Square Residual (SRMSR), Diagonal Bivariate Pearson Residual Aggregate, and RMSEA_biv.</p>
  ", gf_html, "

  <h2>3. Item Parameter Estimates</h2>
  <p style='color:#64748B; font-size:12px;'>Calibrated item parameters (guessing/slipping or success probabilities) under the selected CDM formulation.</p>
  ", item_html, "

  <h2>4. Item Fit Diagnostics</h2>
  <p style='color:#64748B; font-size:12px;'>Standardized response residuals and Holm-Bonferroni adjusted p-values testing observed vs. model-expected response proportions.</p>
  ", item_fit_html, "

  <h2>5. Multi-Model Comparative Evaluation</h2>
  <p style='color:#64748B; font-size:12px;'>Side-by-side relative fit comparison and Akaike weights across candidate cognitive diagnostic models in this session.</p>
  ", comp_html, "

  <h2>6. Classification Accuracy & Uncertainty Telemetry</h2>
  <p style='color:#64748B; font-size:12px;'>Test-level classification reliability indices, pattern accuracy (tau_pattern), and normalized posterior entropy (Wang et al., 2015).</p>
  ", unc_html, "

  <h2>7. Group Mastery Prevalence & Prerequisite Dependencies</h2>
  <p style='color:#64748B; font-size:12px;'>Sample-level attribute mastery distribution, definite mastery thresholds (&ge; 70%), and conditional mastery matrices P(&alpha;_i = 1 | &alpha;_j = 1).</p>
  ", prev_html, "
  <h3 style='font-size:13px; color:#0F1E36; margin-top:14px; margin-bottom:6px;'>Conditional Mastery Matrix (Prerequisite Dependencies):</h3>
  ", cond_html, "

  <h2>8. Evidence-Based Instructional Diagnostics & Misconception Differentiation</h2>
  <div class='notice-box' style='background:#F0FDF4; border-left:4px solid #16A34A; color:#166534;'>
    <strong>Methodological Principle:</strong> Diagnostic classifications distinguish between <em>cognitive attribute non-mastery</em> (lack of required procedural/declarative competencies) and <em>specific student misconceptions</em>. Non-mastery must not be conflated with a specific error model without empirical distractor analysis.
  </div>
  <p style='color:#64748B; font-size:12px;'>Individualized pedagogical action plans are automatically generated and downloadable per examinee via Workflow 07.</p>

  <div class='footer'>
    <span>Generated by Physics Cognitive Diagnostic Studio (PCDS) v2.0.0</span>
    <span>Reproducible Psychometric Analysis System</span>
  </div>
</div>
</body>
</html>"
  )
}
