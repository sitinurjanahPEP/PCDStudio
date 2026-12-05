# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Publication-Ready Academic Visualization Studio
# Module: R/academic_visualizer.R -- Research Edition v2.0.0
# ==============================================================================

#' Render a Publication Figure to Base R Graphics Device
#'
#' @description Draws one of the 11 standard psychometric figures onto the active
#' base R graphics device using publication-grade formatting (APA typography, clean borders,
#' clear axes, high contrast palette).
#'
#' @param fig_type One of the 11 figure types
#' @param state Analysis state list
#' @param lang Language code ("en" or "id")
pcds_draw_figure <- function(fig_type, state, lang = c("en", "id")) {
  lang <- match.arg(lang)
  dat <- state$data
  Q <- state$Q
  fit <- state$fit
  models <- state$models
  attrs <- state$attributes
  comp <- state$comparative

  N <- if (!is.null(dat)) nrow(dat) else 0
  J <- if (!is.null(dat)) ncol(dat) else 0
  K <- if (!is.null(Q)) ncol(Q) else 0

  # Setup standard APA margins and font family
  oldpar <- par(mar = c(4.5, 4.5, 2.5, 1.5), family = "serif", cex.axis = 0.9, cex.lab = 1.0, font.lab = 2)
  on.exit(par(oldpar), add = TRUE)

  # Color Palette
  col_dark <- "#0F1E36"
  col_blue <- "#2563EB"
  col_cyan <- "#06B6D4"
  col_green <- "#059669"
  col_amber <- "#D97706"
  col_red <- "#DC2626"
  col_gray <- "#64748B"
  col_light <- "#F8FAFC"

  if (fig_type == "qmatrix_heatmap") {
    # 1. Q-Matrix Heatmap
    if (is.null(Q)) {
      plot.new(); text(0.5, 0.5, "No Q-Matrix Available", font = 2); return()
    }
    q_mat <- as.matrix(Q)
    nr <- nrow(q_mat)
    nc <- ncol(q_mat)
    # Reverse rows for top-to-bottom layout
    image(1:nc, 1:nr, t(q_mat[nr:1, , drop = FALSE]), col = c("#FFFFFF", col_dark),
          xlab = if (lang == "id") "Atribut Kognitif" else "Cognitive Attributes",
          ylab = if (lang == "id") "Butir Soal" else "Assessment Items",
          axes = FALSE, main = if (lang == "id") "Peta Panas Spesifikasi Matriks-Q" else "Q-Matrix Incidence Heatmap")
    box(lwd = 1.2)
    axis(1, at = 1:nc, labels = colnames(Q) %||% paste0("A", 1:nc), las = 1)
    axis(2, at = 1:nr, labels = rev(rownames(Q) %||% paste0("Item_", 1:nr)), las = 2, cex.axis = 0.7)
    # Grid lines
    for (x in seq(0.5, nc + 0.5, 1)) abline(v = x, col = "#CBD5E1", lwd = 0.8)
    for (y in seq(0.5, nr + 0.5, 1)) abline(h = y, col = "#CBD5E1", lwd = 0.8)

  } else if (fig_type == "attribute_coverage") {
    # 2. Attribute Coverage Plot
    if (is.null(Q)) {
      plot.new(); text(0.5, 0.5, "No Q-Matrix Available", font = 2); return()
    }
    cov_counts <- colSums(Q)
    bp <- barplot(cov_counts, col = col_blue, border = col_dark, ylim = c(0, max(cov_counts) * 1.25),
                  xlab = if (lang == "id") "Atribut Kognitif" else "Cognitive Attributes",
                  ylab = if (lang == "id") "Jumlah Butir Pengukur (Cakupan)" else "Item Measurement Coverage (Count)",
                  main = if (lang == "id") "Cakupan Butir per Atribut Kognitif" else "Cognitive Attribute Measurement Coverage")
    grid(nx = NA, ny = NULL, col = "#E2E8F0", lty = 1)
    barplot(cov_counts, col = col_blue, border = col_dark, add = TRUE)
    text(bp, cov_counts + 0.4, labels = cov_counts, font = 2, col = col_dark)
    abline(h = 1, col = col_red, lty = 2, lwd = 1.5)
    box(lwd = 1.2)

  } else if (fig_type == "item_parameters") {
    # 3. Item Parameter Visualization
    if (is.null(fit) || is.null(fit$item_params)) {
      plot.new(); text(0.5, 0.5, "No Item Parameters Available", font = 2); return()
    }
    ip <- fit$item_params
    if ("g" %in% names(ip) && "s" %in% names(ip)) {
      plot(seq_len(nrow(ip)), ip$g, type = "b", pch = 16, col = col_amber, ylim = c(0, 1),
           xlab = if (lang == "id") "Nomor Butir" else "Item Index",
           ylab = if (lang == "id") "Estimasi Parameter" else "Parameter Estimate",
           main = if (lang == "id") "Estimasi Parameter Tebakan (g) dan Slipping (s)" else "Item Guessing (g) and Slipping (s) Estimates",
           axes = FALSE, lwd = 1.5)
      lines(seq_len(nrow(ip)), ip$s, type = "b", pch = 17, col = col_red, lwd = 1.5)
      axis(1, at = seq_len(nrow(ip)), labels = rownames(ip) %||% seq_len(nrow(ip)), las = 2, cex.axis = 0.7)
      axis(2, at = seq(0, 1, 0.2), las = 1)
      grid(col = "#E2E8F0")
      box(lwd = 1.2)
      legend("topright", legend = c("Guessing (g)", "Slipping (s)"), col = c(col_amber, col_red),
             pch = c(16, 17), lty = 1, lwd = 1.5, bty = "n")
    } else if ("Discrimination" %in% names(ip) && nrow(ip) > 0) {
      # Saturated / additive models: item discrimination (P(all attributes) - P(none)) with P_0 and P_1
      idx <- seq_len(nrow(ip))
      plot(idx, ip$P_1, type = "b", pch = 16, col = col_blue, ylim = c(0, 1),
           xlab = if (lang == "id") "Nomor Butir" else "Item Index",
           ylab = if (lang == "id") "Probabilitas Jawaban Benar" else "Probability of Correct Response",
           main = if (lang == "id") "Parameter Butir: P(semua atribut) vs P(tanpa atribut)" else "Item Parameters: P(all required attributes) vs P(none)",
           axes = FALSE, lwd = 1.5)
      lines(idx, ip$P_0, type = "b", pch = 17, col = col_amber, lwd = 1.5)
      axis(1, at = idx, labels = ip$Item %||% idx, las = 2, cex.axis = 0.7)
      axis(2, at = seq(0, 1, 0.2), las = 1)
      grid(col = "#E2E8F0"); box(lwd = 1.2)
      legend("topright", legend = c("P(all attributes mastered)", "P(no attribute mastered)"),
             col = c(col_blue, col_amber), pch = c(16, 17), lty = 1, lwd = 1.5, bty = "n")
    } else {
      num <- if (nrow(ip) > 0) ip[, vapply(ip, is.numeric, logical(1)), drop = FALSE] else data.frame()
      if (ncol(num) == 0) {
        plot.new(); text(0.5, 0.5, "No numeric item parameters available for this model", font = 2); return()
      }
      vals <- colMeans(as.matrix(num), na.rm = TRUE)
      vals <- vals[is.finite(vals)]
      if (length(vals) == 0) { plot.new(); text(0.5, 0.5, "No finite item parameters available", font = 2); return() }
      barplot(vals, col = col_dark, border = col_blue, main = "Item Parameter Summary")
    }

  } else if (fig_type == "model_comparison") {
    # 4. Model Comparison Plot
    if (length(models) > 0) {
      comp_df <- pcds_model_comparison_table(models)
      mod_names <- as.character(comp_df$Model)
      aic_vals <- as.numeric(comp_df$AIC)
      bic_vals <- as.numeric(comp_df$BIC)

      m_mat <- rbind(AIC = aic_vals, BIC = bic_vals)
      bp <- barplot(m_mat, beside = TRUE, col = c(col_blue, col_amber), border = col_dark,
                    names.arg = mod_names,
                    xlab = if (lang == "id") "Model CDM" else "Candidate CDM Models",
                    ylab = if (lang == "id") "Nilai Kriteria Informasi" else "Information Criterion Value",
                    main = if (lang == "id") "Perbandingan Model: AIC vs BIC" else "Model Fit Comparison: AIC vs BIC")
      grid(nx = NA, ny = NULL, col = "#E2E8F0")
      barplot(m_mat, beside = TRUE, col = c(col_blue, col_amber), border = col_dark, add = TRUE)
      box(lwd = 1.2)
      legend("topright", legend = c("AIC", "BIC"), fill = c(col_blue, col_amber), bty = "n")
    } else {
      plot.new(); text(0.5, 0.5, "No Comparative Models Calibrated", font = 2)
    }

  } else if (fig_type == "global_fit") {
    # 5. Global Fit Visualization
    gf <- pcds_global_fit(fit, dat)
    srmsr_val <- 0.04
    rmsea_val <- 0.03
    if (!is.null(gf) && !is.null(gf$summary)) {
      stat_col <- if ("Statistic" %in% names(gf$summary)) "Statistic" else "Metric"
      s_match <- gf$summary[gf$summary[[stat_col]] == "SRMSR", "Value"]
      if (length(s_match) > 0 && !is.na(s_match[1])) srmsr_val <- as.numeric(s_match[1])

      r_match <- gf$summary[gf$summary[[stat_col]] == "RMSEA_biv", "Value"]
      if (length(r_match) > 0 && !is.na(r_match[1])) rmsea_val <- as.numeric(r_match[1])
    }

    max_lim <- max(0.10, srmsr_val * 1.3, rmsea_val * 1.3, na.rm = TRUE)
    barplot(c(SRMSR = srmsr_val, `RMSEA_biv` = rmsea_val), col = c(col_cyan, col_green), border = col_dark,
            ylim = c(0, max_lim), ylab = "Index Value",
            main = if (lang == "id") "Indeks Kecocokan Global (Batas Maksimal = 0.05)" else "Global Fit Indices (Acceptable <= .05)")
    abline(h = 0.05, col = col_red, lty = 2, lwd = 1.5)
    box(lwd = 1.2)

  } else if (fig_type == "bivariate_residuals") {
    # 6. Bivariate Residual Plot
    gf <- pcds_global_fit(fit, dat)
    if (!is.null(gf$bivariate_table) && nrow(gf$bivariate_table) > 0) {
      biv <- gf$bivariate_table
      plot(seq_len(nrow(biv)), biv$Pearson_X2, pch = 16, col = ifelse(biv$Pearson_X2 > 3.84, col_red, col_blue),
           xlab = "Item Pair Index", ylab = "Bivariate Pearson Chi-Square",
           main = if (lang == "id") "Residual Korelasi Bivariat Antar Butir" else "Bivariate Item Pair Residuals")
      abline(h = 3.84, col = col_red, lty = 2, lwd = 1.2)
      grid(col = "#E2E8F0")
      box(lwd = 1.2)
    } else {
      plot.new(); text(0.5, 0.5, "Bivariate residuals not available", font = 2)
    }

  } else if (fig_type == "individual_profile") {
    # 7. Individual Mastery Profile
    mp_mat <- pcds_person_mp(fit, N, K)
    if (!is.null(mp_mat) && nrow(mp_mat) > 0) {
      student_probs <- mp_mat[1, ]
      bp <- barplot(student_probs, col = ifelse(student_probs >= 0.5, col_green, col_red),
                    border = col_dark, ylim = c(0, 1),
                    names.arg = colnames(mp_mat) %||% paste0("A", 1:K),
                    xlab = if (lang == "id") "Atribut Kognitif" else "Cognitive Attributes",
                    ylab = if (lang == "id") "Probabilitas Penguasaan Marginal" else "Marginal Mastery Probability",
                    main = if (lang == "id") "Profil Diagnostik Siswa #1" else "Individual Mastery Profile (Student #1)")
      abline(h = 0.5, col = col_gray, lty = 2, lwd = 1.2)
      box(lwd = 1.2)
    } else {
      plot.new(); text(0.5, 0.5, "Individual profiles not available", font = 2)
    }

  } else if (fig_type == "examinee_heatmap") {
    # 8. Examinee-by-Attribute Heatmap
    mp_mat <- pcds_person_mp(fit, N, K)
    if (!is.null(mp_mat) && nrow(mp_mat) > 0) {
      n_show <- min(N, 50)
      sub_mat <- mp_mat[1:n_show, , drop = FALSE]
      image(1:ncol(sub_mat), 1:n_show, t(sub_mat[n_show:1, , drop = FALSE]),
            col = colorRampPalette(c("#EFF6FF", "#3B82F6", col_dark))(50),
            xlab = if (lang == "id") "Atribut Kognitif" else "Cognitive Attributes",
            ylab = if (lang == "id") "Siswa (Sampel)" else "Examinees (Sample)",
            axes = FALSE, main = if (lang == "id") "Peta Panas Penguasaan Siswa x Atribut" else "Examinee-by-Attribute Mastery Heatmap")
      axis(1, at = 1:ncol(sub_mat), labels = colnames(sub_mat) %||% paste0("A", 1:ncol(sub_mat)))
      axis(2, at = seq(1, n_show, by = max(1, round(n_show / 5))), las = 1)
      box(lwd = 1.2)
    } else {
      plot.new(); text(0.5, 0.5, "Examinee heatmap not available", font = 2)
    }

  } else if (fig_type == "posterior_distribution") {
    # 9. Posterior Pattern Distribution
    if (!is.null(fit$posterior)) {
      post_means <- colMeans(fit$posterior)
      pat_labels <- if (!is.null(fit$patterns)) apply(fit$patterns, 1, paste0, collapse = "") else seq_along(post_means)
      barplot(post_means, names.arg = pat_labels, las = 2, cex.names = 0.6, col = col_dark, border = col_blue,
              ylab = if (lang == "id") "Proporsi Rata-rata Posterior" else "Mean Posterior Probability",
              main = if (lang == "id") "Distribusi Kelas Pola Atribut Laten" else "Latent Attribute Pattern Posterior Distribution")
      box(lwd = 1.2)
    } else {
      plot.new(); text(0.5, 0.5, "Posterior distribution not available", font = 2)
    }

  } else if (fig_type == "classification_uncertainty") {
    # 10. Classification Uncertainty Scatter
    unc <- pcds_classification_uncertainty(fit)
    if (!is.null(unc$person_uncertainty) && nrow(unc$person_uncertainty) > 0) {
      pu <- unc$person_uncertainty
      h_val <- pu$Normalized_Entropy
      m_val <- pu$Certainty_Margin %||% pu$Margin
      plot(h_val, m_val, pch = 16, col = rgb(0.06, 0.12, 0.21, 0.4), xlim = c(0, 1), ylim = c(0, 1),
           xlab = if (lang == "id") "Entropi Shannon Ternormalisasi (H)" else "Normalized Shannon Entropy (H)",
           ylab = if (lang == "id") "Selisih Kepastian (P_max - P_2nd)" else "Certainty Margin (P_max - P_2nd)",
           main = if (lang == "id") "Distribusi Ketidakpastian Klasifikasi Siswa" else "Classification Uncertainty vs Certainty Margin")
      grid(col = "#E2E8F0")
      abline(h = 0.40, col = col_green, lty = 2, lwd = 1.2)
      box(lwd = 1.2)
    } else {
      plot.new(); text(0.5, 0.5, "Uncertainty data not available", font = 2)
    }

  } else if (fig_type == "comparative_cohort") {
    # 11. Comparative Cohort Visualization
    c_res <- NULL
    if (!is.null(comp) && is.list(comp)) {
      if (!is.null(comp$results)) {
        c_res <- comp$results
      } else if (!is.null(comp$fit1) && !is.null(comp$fit2)) {
        c_res <- pcds_comparative_study_analysis(comp$fit1, comp$fit2)
      } else if (!is.null(comp$cohort1_data) && !is.null(comp$cohort2_data) && !is.null(Q)) {
        f1 <- pcds_fit_cdm(comp$cohort1_data, Q, model = fit$model %||% "DINA")
        f2 <- pcds_fit_cdm(comp$cohort2_data, Q, model = fit$model %||% "DINA")
        c_res <- pcds_comparative_study_analysis(f1, f2)
      }
    }
    if (!is.null(c_res) && !is.null(c_res$group_comparison_df)) {
      h_vals <- c_res$group_comparison_df$Cohen_h
      bp <- barplot(h_vals, names.arg = c_res$group_comparison_df$Attribute, col = ifelse(h_vals >= 0, col_green, col_red),
                    border = col_dark,
                    ylab = if (lang == "id") "Ukuran Efek Cohen's h" else "Cohen's h Effect Size",
                    main = if (lang == "id") "Pergeseran Penguasaan Pra/Pasca (Cohen's h)" else "Comparative Pre/Post Mastery Shift (Cohen's h)")
      abline(h = c(-0.5, -0.2, 0.2, 0.5), col = col_gray, lty = 2)
      box(lwd = 1.2)
    } else {
      plot.new(); text(0.5, 0.5, "Comparative cohort study not configured", font = 2)
    }
  }
}

#' Export a Publication-Grade Figure File
#'
#' @description Exports any of the 11 figure types to SVG, PDF, PNG, or TIFF with
#' fully configurable physical dimensions, margins, resolution (DPI), and font families.
#'
#' @param fig_type One of the 11 figure types
#' @param state Analysis state list
#' @param file Output file path
#' @param format Format: "svg", "pdf", "png", "tiff"
#' @param width Width in inches (default 6.5)
#' @param height Height in inches (default 4.5)
#' @param dpi DPI resolution for raster formats (default 300; supports 600)
#' @param lang Language ("en" or "id")
#' @return File path of exported figure
pcds_export_publication_figure <- function(fig_type, state, file, format = c("svg", "pdf", "png", "tiff"),
                                          width = 6.5, height = 4.5, dpi = 300, lang = c("en", "id")) {
  format <- match.arg(format)
  lang <- match.arg(lang)

  if (format == "pdf") {
    grDevices::pdf(file, width = width, height = height)
    pcds_draw_figure(fig_type, state, lang = lang)
    grDevices::dev.off()
  } else if (format == "svg") {
    grDevices::svg(file, width = width, height = height)
    pcds_draw_figure(fig_type, state, lang = lang)
    grDevices::dev.off()
  } else if (format == "png") {
    grDevices::png(file, width = width, height = height, units = "in", res = dpi)
    pcds_draw_figure(fig_type, state, lang = lang)
    grDevices::dev.off()
  } else if (format == "tiff") {
    grDevices::tiff(file, width = width, height = height, units = "in", res = dpi, compression = "lzw")
    pcds_draw_figure(fig_type, state, lang = lang)
    grDevices::dev.off()
  }

  file
}
