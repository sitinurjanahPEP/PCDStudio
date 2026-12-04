# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Automated Academic Results Interpretation Engine
# Module: R/narrative_engine.R -- Research Edition
# ==============================================================================
# This module creates descriptive report text from the analysis state.
# It is deliberately defensive: optional diagnostics must never terminate the
# Shiny session when a package returns a different object structure.
# ==============================================================================

# Internal helpers -------------------------------------------------------------

.pcds_narr_get <- function(x, name, default = NULL) {
  if (is.null(x)) return(default)
  if (is.list(x) || is.environment(x)) {
    value <- tryCatch(x[[name]], error = function(e) NULL)
    if (is.null(value)) default else value
  } else {
    default
  }
}

.pcds_narr_num <- function(x, digits = 2, fallback = "not available") {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || !is.finite(x)) {
    return(fallback)
  }
  formatC(as.numeric(x), format = "f", digits = digits)
}

.pcds_narr_count <- function(x, fallback = 0L) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || !is.finite(x)) {
    return(as.integer(fallback))
  }
  as.integer(x)
}

.pcds_narr_call <- function(fun_name, ..., default = NULL) {
  fun <- get0(fun_name, mode = "function", inherits = TRUE)
  if (is.null(fun)) return(default)
  tryCatch(fun(...), error = function(e) default)
}

.pcds_narr_format <- function(x, digits = 2, kind = "unbounded") {
  formatter <- get0("pcds_apa7_num", mode = "function", inherits = TRUE)
  if (is.function(formatter)) {
    out <- tryCatch(formatter(x, kind, digits), error = function(e) NULL)
    if (!is.null(out) && length(out) == 1L && !is.na(out)) return(as.character(out))
  }
  .pcds_narr_num(x, digits)
}

.pcds_narr_state_value <- function(state, name, default = NULL) {
  .pcds_narr_get(state, name, default)
}

.pcds_narr_extract_misfit <- function(item_fit_result) {
  # Return NA when no interpretable item-fit output is available; do not
  # silently convert an unavailable diagnostic into zero misfit items.
  if (is.null(item_fit_result) || !is.list(item_fit_result)) return(NA_integer_)

  mf <- item_fit_result[["maxitemfit"]]
  if (is.null(mf)) return(NA_integer_)

  flags <- NULL
  if (is.data.frame(mf) || is.matrix(mf)) {
    nm <- colnames(mf)
    if (!is.null(nm) && "Diagnostic_Status" %in% nm) {
      flags <- mf[, "Diagnostic_Status"]
    } else if (!is.null(nm) && "Flag" %in% nm) {
      flags <- mf[, "Flag"]
    }
  } else if (is.list(mf)) {
    if (!is.null(mf[["Diagnostic_Status"]])) {
      flags <- mf[["Diagnostic_Status"]]
    } else if (!is.null(mf[["Flag"]])) {
      flags <- mf[["Flag"]]
    }
  } else if (is.atomic(mf) && !is.null(names(mf))) {
    # Some package extractors return named atomic vectors. Only interpret
    # them when names identify a flag/status field; numeric statistics alone
    # are not evidence of item misfit.
    if ("Diagnostic_Status" %in% names(mf)) {
      flags <- mf[["Diagnostic_Status"]]
    } else if ("Flag" %in% names(mf)) {
      flags <- mf[["Flag"]]
    }
  }

  if (is.null(flags) || !length(flags)) return(NA_integer_)
  flags <- as.character(flags)
  sum(grepl("Misfit", flags, ignore.case = TRUE), na.rm = TRUE)
}

.pcds_narr_get_item_parameter_means <- function(fit) {
  ip <- .pcds_narr_get(fit, "item_params")
  if (is.null(ip) || !(is.data.frame(ip) || is.matrix(ip) || is.list(ip))) {
    return(c(g = NA_real_, s = NA_real_))
  }
  nm <- names(ip)
  if (is.null(nm)) nm <- colnames(ip)
  if (is.null(nm)) return(c(g = NA_real_, s = NA_real_))

  get_mean <- function(candidates) {
    hit <- intersect(candidates, nm)
    if (!length(hit)) return(NA_real_)
    z <- tryCatch(as.numeric(ip[[hit[[1L]]]]), error = function(e) NA_real_)
    if (!length(z) || all(!is.finite(z))) return(NA_real_)
    mean(z[is.finite(z)])
  }
  c(g = get_mean(c("g", "Guessing", "guessing")),
    s = get_mean(c("s", "Slipping", "slipping")))
}

#' Generate academic narratives for the current PCDS analysis state
#'
#' @param state Analysis state containing data, Q, fit, models, attributes,
#'   and optional comparative results.
#' @param lang Language: "en" (English) or "id" (Bahasa Indonesia).
#' @return A named list of narrative strings used by the report and editor tabs.
#' @details Optional analyses are guarded independently. A failure in item-fit,
#'   classification-uncertainty, group-diagnostic, or cohort-comparison routines
#'   returns a neutral availability statement rather than stopping Shiny.
#' @export
pcds_generate_academic_narratives <- function(state, lang = c("en", "id")) {
  lang <- match.arg(lang)

  if (is.null(state)) state <- list()
  if (!is.list(state) && !is.environment(state)) {
    stop("'state' must be a list or environment containing PCDS analysis results.")
  }

  dat <- .pcds_narr_state_value(state, "data")
  Q <- .pcds_narr_state_value(state, "Q")
  fit <- .pcds_narr_state_value(state, "fit")
  models <- .pcds_narr_state_value(state, "models", list())
  attrs <- .pcds_narr_state_value(state, "attributes")
  comp <- .pcds_narr_state_value(state, "comparative")

  dat_mat <- if (!is.null(dat)) tryCatch(as.matrix(dat), error = function(e) NULL) else NULL
  q_mat <- if (!is.null(Q)) tryCatch(as.matrix(Q), error = function(e) NULL) else NULL
  N <- if (!is.null(dat_mat) && length(dim(dat_mat)) == 2L) nrow(dat_mat) else 0L
  J <- if (!is.null(dat_mat) && length(dim(dat_mat)) == 2L) ncol(dat_mat) else if (!is.null(q_mat)) nrow(q_mat) else 0L
  K <- if (!is.null(q_mat) && length(dim(q_mat)) == 2L) ncol(q_mat) else 0L

  fit_model <- .pcds_narr_get(fit, "model", "CDM")
  model_name <- .pcds_narr_state_value(state, "fit_model", fit_model)
  if (is.null(model_name) || !length(model_name)) model_name <- "CDM"
  model_name <- as.character(model_name[[1L]])

  narratives <- list()

  # 1. Dataset description -----------------------------------------------------
  if (!is.null(dat_mat) && N > 0L && J > 0L) {
    suppressWarnings(storage.mode(dat_mat) <- "numeric")
    item_means <- tryCatch(colMeans(dat_mat, na.rm = TRUE), error = function(e) numeric(0))
    item_means <- item_means[is.finite(item_means)]
    range_text <- if (length(item_means)) {
      paste0(.pcds_narr_num(min(item_means), 2), "\u2013", .pcds_narr_num(max(item_means), 2))
    } else "not available"
    missing_n <- sum(is.na(dat_mat))
    if (lang == "id") {
      narratives$dataset <- sprintf(
        paste0("Data analisis memuat %s responden dan %s butir. Matriks respons ",
               "memiliki %s nilai hilang. Proporsi jawaban benar per butir ",
               "berada pada rentang %s."),
        format(N, big.mark = "."), format(J, big.mark = "."),
        format(missing_n, big.mark = "."), range_text
      )
    } else {
      narratives$dataset <- sprintf(
        paste0("The analysis dataset contains %s examinees and %s items. The ",
               "response matrix has %s missing values. Item-level proportions ",
               "of correct responses range from %s."),
        format(N, big.mark = ","), format(J, big.mark = ","),
        format(missing_n, big.mark = ","), range_text
      )
    }
  } else {
    narratives$dataset <- if (lang == "id") "Data respons belum tersedia atau belum dapat dibaca." else "Response data are not available or could not be read."
  }

  # 2. Q-matrix description ----------------------------------------------------
  if (!is.null(q_mat) && length(dim(q_mat)) == 2L && nrow(q_mat) > 0L && ncol(q_mat) > 0L) {
    coverage <- tryCatch(colSums(q_mat, na.rm = TRUE), error = function(e) numeric(0))
    coverage <- coverage[is.finite(coverage)]
    if (length(coverage)) {
      coverage_text <- sprintf("%.1f (rentang %d\u2013%d)", mean(coverage), min(coverage), max(coverage))
      coverage_text_en <- sprintf("%.1f (range %d\u2013%d)", mean(coverage), min(coverage), max(coverage))
      zero_coverage <- sum(coverage == 0)
    } else {
      coverage_text <- coverage_text_en <- "tidak tersedia"
      zero_coverage <- NA_integer_
    }
    if (lang == "id") {
      narratives$qmatrix <- sprintf(
        "Matriks-Q yang tersedia memetakan %d butir ke dalam %d atribut. Cakupan atribut rata-rata adalah %s butir per atribut. Jumlah atribut tanpa butir terpetakan: %s. Kelayakan identifiabilitas dan validitas isi matriks-Q tetap perlu ditentukan melalui pemeriksaan teoretis dan diagnostik yang sesuai; ringkasan ini bukan bukti validasi dengan sendirinya.",
        nrow(q_mat), ncol(q_mat), coverage_text,
        if (is.na(zero_coverage)) "tidak diketahui" else as.character(zero_coverage)
      )
    } else {
      narratives$qmatrix <- sprintf(
        "The available Q-matrix maps %d items to %d attributes. Mean attribute coverage is %s items per attribute. Attributes with no assigned items: %s. Identifiability and content validity should be established through appropriate theoretical review and diagnostics; this descriptive summary is not, by itself, evidence of Q-matrix validation.",
        nrow(q_mat), ncol(q_mat), coverage_text_en,
        if (is.na(zero_coverage)) "unknown" else as.character(zero_coverage)
      )
    }
  } else {
    narratives$qmatrix <- if (lang == "id") "Matriks-Q belum tersedia atau belum dapat dibaca." else "The Q-matrix is not available or could not be read."
  }

  # 3. Estimation summary ------------------------------------------------------
  converged <- isTRUE(.pcds_narr_get(fit, "converged", FALSE))
  n_iter <- .pcds_narr_get(fit, "n_iter", .pcds_narr_get(fit, "iterations", NA_integer_))
  dev_val <- .pcds_narr_get(fit, "deviance", NA_real_)
  loglik_val <- .pcds_narr_get(fit, "logLik", NA_real_)
  aic_val <- .pcds_narr_get(fit, "AIC", NA_real_)
  bic_val <- .pcds_narr_get(fit, "BIC", NA_real_)
  engine_name <- .pcds_narr_get(fit, "engine", "estimator tidak diketahui")
  if (lang == "id") {
    narratives$estimation <- sprintf(
      "Model %s diestimasi menggunakan mesin %s. Status konvergensi: %s; jumlah iterasi: %s; devians: %s; log-likelihood: %s; AIC: %s; BIC: %s. Interpretasi hasil perlu mempertimbangkan status konvergensi dan karakteristik estimator yang digunakan.",
      model_name, as.character(engine_name),
      if (converged) "tercapai" else "belum terkonfirmasi/ tidak tercapai",
      if (is.finite(suppressWarnings(as.numeric(n_iter))[1])) as.character(as.integer(n_iter)) else "tidak tersedia",
      .pcds_narr_format(dev_val, 2), .pcds_narr_format(loglik_val, 2),
      .pcds_narr_format(aic_val, 2), .pcds_narr_format(bic_val, 2)
    )
  } else {
    narratives$estimation <- sprintf(
      "Model %s was estimated using the %s engine. Convergence status: %s; iterations: %s; deviance: %s; log-likelihood: %s; AIC: %s; BIC: %s. Interpretation should take the convergence status and estimator characteristics into account.",
      model_name, as.character(engine_name),
      if (converged) "achieved" else "not confirmed/not achieved",
      if (is.finite(suppressWarnings(as.numeric(n_iter))[1])) as.character(as.integer(n_iter)) else "not available",
      .pcds_narr_format(dev_val, 2), .pcds_narr_format(loglik_val, 2),
      .pcds_narr_format(aic_val, 2), .pcds_narr_format(bic_val, 2)
    )
  }

  # 4. Model comparison --------------------------------------------------------
  comparison_text <- NULL
  if (is.list(models) && length(models) > 1L) {
    comp_df <- .pcds_narr_call("pcds_model_comparison_table", models, default = NULL)
    if (is.data.frame(comp_df) && nrow(comp_df) > 0L) {
      # Sort only when an AIC column exists and contains usable numeric values.
      if ("AIC" %in% names(comp_df)) {
        aic_num <- suppressWarnings(as.numeric(comp_df$AIC))
        valid <- which(is.finite(aic_num))
        if (length(valid)) comp_df <- comp_df[valid[order(aic_num[valid])], , drop = FALSE]
      }
      best <- comp_df[1L, , drop = FALSE]
      best_model <- if ("Model" %in% names(best)) as.character(best$Model[[1L]]) else "model dengan peringkat pertama"
      aic_txt <- if ("AIC" %in% names(best)) .pcds_narr_format(suppressWarnings(as.numeric(best$AIC[[1L]])), 2) else "tidak tersedia"
      bic_txt <- if ("BIC" %in% names(best)) .pcds_narr_format(suppressWarnings(as.numeric(best$BIC[[1L]])), 2) else "tidak tersedia"
      wt_col <- intersect(c("AIC_Weight", "Akaike_Weight", "AIC weight", "Akaike weight"), names(best))
      wt_txt <- if (length(wt_col)) .pcds_narr_format(suppressWarnings(as.numeric(best[[wt_col[[1L]]]][[1L]])), 3, "bounded") else "tidak tersedia"
      if (lang == "id") {
        comparison_text <- sprintf("Sebanyak %d model dibandingkan. Berdasarkan urutan AIC pada tabel perbandingan yang tersedia, %s berada pada peringkat pertama (AIC = %s; BIC = %s; bobot Akaike = %s). Peringkat relatif ini tidak dengan sendirinya membuktikan bahwa model tersebut benar secara substantif.", nrow(comp_df), best_model, aic_txt, bic_txt, wt_txt)
      } else {
        comparison_text <- sprintf("A total of %d models were compared. Based on the AIC ordering in the available comparison table, %s ranked first (AIC = %s; BIC = %s; Akaike weight = %s). This relative ranking does not, by itself, establish that the model is substantively correct.", nrow(comp_df), best_model, aic_txt, bic_txt, wt_txt)
      }
    }
  }
  if (is.null(comparison_text)) {
    comparison_text <- if (lang == "id") "Perbandingan beberapa model belum tersedia pada sesi analisis ini." else "A multi-model comparison is not available in this analysis session."
  }
  narratives$comparison <- comparison_text

  # 5. Item parameter summary --------------------------------------------------
  pars <- .pcds_narr_get_item_parameter_means(fit)
  if (is.finite(pars[["g"]]) && is.finite(pars[["s"]])) {
    disc <- 1 - pars[["g"]] - pars[["s"]]
    if (lang == "id") {
      narratives$parameters <- sprintf("Untuk parameter yang tersedia dalam format guessing\u2013slipping, rata-rata guessing (g) = %s dan rata-rata slipping (s) = %s; nilai 1 \u2212 g \u2212 s = %s. Ringkasan ini hanya sesuai untuk model dan parameterisasi yang memang mendefinisikan g dan s, dan tidak boleh digeneralisasikan ke parameter struktural model CDM lainnya.", .pcds_narr_num(pars[["g"]], 3), .pcds_narr_num(pars[["s"]], 3), .pcds_narr_num(disc, 3))
    } else {
      narratives$parameters <- sprintf("For parameterizations that provide guessing and slipping parameters, mean guessing (g) = %s and mean slipping (s) = %s; 1 \u2212 g \u2212 s = %s. This summary is appropriate only for models that define g and s and should not be generalized to other CDM structural parameters.", .pcds_narr_num(pars[["g"]], 3), .pcds_narr_num(pars[["s"]], 3), .pcds_narr_num(disc, 3))
    }
  } else {
    narratives$parameters <- if (lang == "id") "Ringkasan parameter guessing dan slipping tidak tersedia atau tidak sesuai dengan parameterisasi model yang sedang digunakan." else "A guessing/slipping parameter summary is unavailable or is not applicable to the current model parameterization."
  }

  # 6. Item-fit diagnostics ----------------------------------------------------
  item_fit_res <- .pcds_narr_call("pcds_item_fit", fit, X = dat, default = NULL)
  misfit_count <- .pcds_narr_extract_misfit(item_fit_res)
  if (is.na(misfit_count)) {
    narratives$item_fit <- if (lang == "id") {
      "Diagnostik kecocokan butir belum tersedia atau hasilnya tidak memiliki struktur yang dapat diinterpretasikan. Tidak ada kesimpulan mengenai jumlah butir misfit yang dibuat."
    } else {
      "Item-fit diagnostics are unavailable or were returned in a structure that could not be interpreted. No conclusion about the number of misfitting items is made."
    }
  } else if (lang == "id") {
    narratives$item_fit <- sprintf("Berdasarkan hasil diagnostik kecocokan butir yang tersedia, %d butir ditandai mengandung indikator misfit. Penandaan ini perlu ditinjau bersama statistik diagnostik lengkap, koreksi pengujian berganda, ukuran sampel, dan pertimbangan substantif sebelum keputusan revisi butir dibuat.", misfit_count)
  } else {
    narratives$item_fit <- sprintf("Based on the available item-fit diagnostics, %d items were flagged with a misfit indicator. These flags should be reviewed alongside the full diagnostic statistics, multiple-testing adjustment, sample size, and substantive considerations before item-revision decisions are made.", misfit_count)
  }

  # 7. Classification uncertainty --------------------------------------------
  unc <- .pcds_narr_call("pcds_classification_uncertainty", fit, default = NULL)
  mean_h <- .pcds_narr_get(unc, "mean_normalized_entropy", NA_real_)
  pct_high <- .pcds_narr_get(unc, "pct_high_certainty", NA_real_)
  if (is.finite(suppressWarnings(as.numeric(mean_h))[1])) {
    htxt <- .pcds_narr_num(as.numeric(mean_h)[1], 3)
    pct_txt <- if (is.finite(suppressWarnings(as.numeric(pct_high))[1])) paste0(.pcds_narr_num(as.numeric(pct_high)[1], 1), "%") else "tidak tersedia"
    if (lang == "id") {
      narratives$uncertainty <- sprintf("Ringkasan ketidakpastian klasifikasi yang tersedia menunjukkan rata-rata entropi Shannon ternormalisasi sebesar %s dan persentase profil pada kategori kepastian tinggi sebesar %s. Nilai ini merupakan indikator ketidakpastian klasifikasi, bukan bukti tunggal reliabilitas atau validitas keputusan diagnostik.", htxt, pct_txt)
    } else {
      narratives$uncertainty <- sprintf("The available classification-uncertainty summary reports a mean normalized Shannon entropy of %s and %s of profiles in the high-certainty category. These values describe classification uncertainty and are not, on their own, evidence of diagnostic decision reliability or validity.", htxt, pct_txt)
    }
  } else {
    narratives$uncertainty <- if (lang == "id") "Analisis ketidakpastian klasifikasi belum tersedia untuk hasil estimasi ini." else "Classification-uncertainty analysis is not available for this fitted result."
  }

  # 8. Attribute mastery prevalence ------------------------------------------
  g_diag <- .pcds_narr_call("pcds_group_diagnostic_analysis", fit, attributes_df = attrs, Q = Q, default = NULL)
  prev_tab <- .pcds_narr_get(g_diag, "prevalence_table")
  required_prev <- c("MAP_Prevalence")
  if (is.data.frame(prev_tab) && nrow(prev_tab) > 0L && all(required_prev %in% names(prev_tab))) {
    prev <- suppressWarnings(as.numeric(prev_tab$MAP_Prevalence))
    valid <- which(is.finite(prev))
    if (length(valid)) {
      hi <- prev_tab[valid[which.max(prev[valid])], , drop = FALSE]
      lo <- prev_tab[valid[which.min(prev[valid])], , drop = FALSE]
      get_col <- function(row, col, default = "atribut") if (col %in% names(row) && !is.na(row[[col]][[1L]])) as.character(row[[col]][[1L]]) else default
      hi_name <- paste(get_col(hi, "Attribute_Code", ""), get_col(hi, "Attribute_Name", ""))
      lo_name <- paste(get_col(lo, "Attribute_Code", ""), get_col(lo, "Attribute_Name", ""))
      hi_pct <- 100 * as.numeric(hi$MAP_Prevalence[[1L]])
      lo_pct <- 100 * as.numeric(lo$MAP_Prevalence[[1L]])
      if (lang == "id") {
        narratives$prevalence <- sprintf("Berdasarkan prevalensi klasifikasi MAP yang tersedia, atribut dengan prevalensi penguasaan tertinggi adalah %s (%.1f%%), sedangkan yang terendah adalah %s (%.1f%%). Nilai ini menggambarkan proporsi klasifikasi pada sampel dan perlu dibaca dengan mempertimbangkan ketidakpastian klasifikasi.", hi_name, hi_pct, lo_name, lo_pct)
      } else {
        narratives$prevalence <- sprintf("Based on the available MAP classification prevalence, the attribute with the highest mastery prevalence was %s (%.1f%%), whereas the lowest was %s (%.1f%%). These values describe sample classification proportions and should be interpreted in light of classification uncertainty.", hi_name, hi_pct, lo_name, lo_pct)
      }
    }
  }
  if (is.null(narratives$prevalence)) {
    narratives$prevalence <- if (lang == "id") "Prevalensi penguasaan atribut belum tersedia atau belum dapat dihitung." else "Attribute mastery prevalence is not available or could not be computed."
  }

  # 9. Comparative cohort analysis --------------------------------------------
  c_res <- NULL
  if (is.list(comp)) {
    c_res <- .pcds_narr_get(comp, "results")
    if (is.null(c_res) && !is.null(.pcds_narr_get(comp, "fit1")) && !is.null(.pcds_narr_get(comp, "fit2"))) {
      c_res <- .pcds_narr_call("pcds_comparative_study_analysis", comp$fit1, comp$fit2, default = NULL)
    }
    if (is.null(c_res) && !is.null(.pcds_narr_get(comp, "cohort1_data")) && !is.null(.pcds_narr_get(comp, "cohort2_data")) && !is.null(Q)) {
      f1 <- .pcds_narr_call("pcds_fit_cdm", comp$cohort1_data, Q, model = model_name, default = NULL)
      f2 <- .pcds_narr_call("pcds_fit_cdm", comp$cohort2_data, Q, model = model_name, default = NULL)
      if (!is.null(f1) && !is.null(f2)) c_res <- .pcds_narr_call("pcds_comparative_study_analysis", f1, f2, default = NULL)
    }
  }
  cdf <- .pcds_narr_get(c_res, "group_comparison_df")
  if (is.data.frame(cdf) && nrow(cdf) > 0L && all(c("Cohen_h", "Prevalence_Gain") %in% names(cdf))) {
    h <- suppressWarnings(as.numeric(cdf$Cohen_h))
    valid <- which(is.finite(h))
    if (length(valid)) {
      r <- cdf[valid[which.max(abs(h[valid]))], , drop = FALSE]
      attr_name <- if ("Attribute" %in% names(r)) as.character(r$Attribute[[1L]]) else "atribut"
      effect <- .pcds_narr_num(as.numeric(r$Cohen_h[[1L]]), 2)
      gain <- 100 * as.numeric(r$Prevalence_Gain[[1L]])
      if (lang == "id") {
        narratives$comparative <- sprintf("Dalam analisis komparatif yang tersedia, perbedaan terstandar terbesar terdapat pada %s (Cohen's h = %s; perubahan prevalensi = %+.1f poin persentase). Interpretasi perubahan antarwaktu atau antarkelompok bergantung pada desain studi dan kesetaraan pengukuran.", attr_name, effect, gain)
      } else {
        narratives$comparative <- sprintf("In the available comparative analysis, the largest standardized difference was observed for %s (Cohen's h = %s; prevalence change = %+.1f percentage points). Interpretation of change across occasions or groups depends on the study design and measurement comparability.", attr_name, effect, gain)
      }
    }
  }
  if (is.null(narratives$comparative)) {
    narratives$comparative <- if (lang == "id") "Analisis komparatif kohor belum dijalankan atau hasilnya belum tersedia." else "Comparative cohort analysis has not been run or its results are unavailable."
  }

  # 10. Research limitations ---------------------------------------------------
  if (lang == "id") {
    narratives$limitations <- paste0(
      "Interpretasi hasil perlu mempertimbangkan beberapa batasan. ",
      "Pertama, model CDM mengklasifikasikan penguasaan atribut berdasarkan ",
      "respons dan spesifikasi matriks-Q; status non-penguasaan tidak otomatis ",
      "mengidentifikasi miskonsepsi fisika tertentu. Kedua, kualitas hasil ",
      "bergantung pada kecukupan ukuran sampel, kualitas butir, ketepatan ",
      "matriks-Q, kecocokan model, dan konvergensi estimasi. Ketiga, keputusan ",
      "diagnostik individual sebaiknya mempertimbangkan probabilitas posterior ",
      "serta ketidakpastian klasifikasi, bukan hanya klasifikasi MAP. Keempat, ",
      "interpretasi substantif memerlukan bukti tambahan, misalnya analisis ",
      "distraktor, wawancara kognitif, atau validasi isi oleh ahli fisika." 
    )
  } else {
    narratives$limitations <- paste0(
      "Several limitations should be considered. First, CDMs classify attribute ",
      "mastery from response patterns and the specified Q-matrix; non-mastery ",
      "does not automatically identify a particular physics misconception. ",
      "Second, the quality of results depends on sample adequacy, item quality, ",
      "Q-matrix specification, model fit, and estimation convergence. Third, ",
      "individual diagnostic decisions should consider posterior probabilities ",
      "and classification uncertainty rather than MAP classifications alone. ",
      "Fourth, substantive interpretation requires additional evidence, such ",
      "as distractor analysis, cognitive interviews, or expert content validation."
    )
  }

  narratives
}
