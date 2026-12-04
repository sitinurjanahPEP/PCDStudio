# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Cognitive Diagnostic Interpretation & Evidence-Based Reporting Engine
# Module: R/interpretation_engine.R -- Research Edition v2.0.0
#
# Core Capabilities:
# 1. Individual Cognitive Diagnostic Dossier (MAP, Marginal, Posterior, Uncertainty)
# 2. Group-Level Diagnostic Prevalence, Profiles, and Prerequisite Dependencies
# 3. Evidence-Based Instructional Interpretation (Bilingual: English & Indonesian)
# 4. Strict Psychometric Differentiation (Non-mastery vs Misconception)
# 5. Publication-Grade SVG Visualizations (Heatmaps, Profiles, Latent Classes, Uncertainty)
# ==============================================================================

#' Extract Complete Cognitive Diagnostic Dossier for an Individual Examinee
#'
#' @description Computes full diagnostic classification metrics, posterior distribution,
#' classification uncertainty, and evidence-based instructional interpretations for a given examinee.
#'
#' @param fit A fitted CDM object (pcds_model_fit)
#' @param person_id Numeric index of the examinee (1 to N)
#' @param attributes_df Optional data frame of attribute metadata (code, name, description)
#' @param lang Language for instructional interpretation ("en" or "id")
#' @return A structured list containing individual classifications, uncertainty metrics,
#' posterior distribution over all 2^K patterns, and evidence-based diagnostic interpretations.
pcds_individual_diagnostic_dossier <- function(fit, person_id, attributes_df = NULL, lang = c("en", "id")) {
  if (is.null(fit)) return(NULL)
  lang <- match.arg(lang)

  post_mat <- fit$posterior
  patterns <- fit$patterns
  if (is.null(post_mat) || is.null(patterns)) return(NULL)

  N <- nrow(post_mat)
  L <- nrow(patterns)
  K <- ncol(patterns)

  idx <- as.integer(person_id)
  if (is.na(idx) || idx < 1 || idx > N) {
    stop(sprintf("Invalid person_id %s. Must be an integer between 1 and %d.", as.character(person_id), N))
  }

  # Attribute Metadata
  attr_codes <- if (!is.null(attributes_df) && nrow(attributes_df) == K && "code" %in% names(attributes_df)) {
    as.character(attributes_df$code)
  } else {
    paste0("A", seq_len(K))
  }

  attr_names <- if (!is.null(attributes_df) && nrow(attributes_df) == K && "name" %in% names(attributes_df)) {
    as.character(attributes_df$name)
  } else {
    attr_codes
  }

  attr_desc <- if (!is.null(attributes_df) && nrow(attributes_df) == K && "description" %in% names(attributes_df)) {
    as.character(attributes_df$description)
  } else {
    rep("", K)
  }

  # 1. Posterior Pattern Distribution
  p_vec <- as.numeric(post_mat[idx, ])
  pattern_strings <- apply(patterns, 1, paste0, collapse = "")
  pattern_labels <- vapply(seq_len(L), function(l) {
    k_active <- which(patterns[l, ] == 1L)
    if (length(k_active) == 0) "Zero State [None]"
    else if (length(k_active) == K) "Full Mastery [All]"
    else paste(attr_codes[k_active], collapse = "+")
  }, character(1))

  post_df <- data.frame(
    Pattern_Code = pattern_strings,
    Pattern_Label = pattern_labels,
    Posterior_Prob = round(p_vec, 6),
    Rank = rank(-p_vec, ties.method = "first"),
    stringsAsFactors = FALSE
  )
  post_df <- post_df[order(post_df$Rank), ]
  rownames(post_df) <- NULL

  # 2. MAP Classification
  top_pattern_idx <- which.max(p_vec)
  map_pattern <- patterns[top_pattern_idx, ]
  map_string <- pattern_strings[top_pattern_idx]
  map_label <- pattern_labels[top_pattern_idx]
  p_max <- p_vec[top_pattern_idx]

  # 3. Runner-up Pattern & Margin
  sorted_p <- sort(p_vec, decreasing = TRUE)
  p_second <- if (length(sorted_p) > 1) sorted_p[2] else 0
  runner_up_idx <- if (length(sorted_p) > 1) order(p_vec, decreasing = TRUE)[2] else NA_integer_
  runner_up_string <- if (!is.na(runner_up_idx)) pattern_strings[runner_up_idx] else "None"
  runner_up_label <- if (!is.na(runner_up_idx)) pattern_labels[runner_up_idx] else "None"
  margin <- p_max - p_second

  # 4. Normalized Shannon Entropy (Wang et al., 2015)
  log_p <- log(pmax(p_vec, 1e-12))
  shannon_entropy <- -sum(p_vec * log_p) / log(L)
  shannon_entropy <- max(0, min(1, shannon_entropy))

  # Certainty Tier
  certainty_tier <- if (p_max >= 0.75 && margin >= 0.50 && shannon_entropy <= 0.30) {
    if (lang == "id") "Kepastian Tinggi (High Certainty)" else "High Certainty"
  } else if (p_max >= 0.50 && margin >= 0.20 && shannon_entropy <= 0.60) {
    if (lang == "id") "Kepastian Sedang (Moderate Certainty)" else "Moderate Certainty"
  } else {
    if (lang == "id") "Klasifikasi Ambigu / Ketidakpastian Tinggi (Ambiguous / High Uncertainty)" else "Ambiguous / High Uncertainty"
  }

  # 5. Marginal Mastery Probabilities & Classifications
  mp_vec <- as.numeric(p_vec %*% patterns)
  marginal_class <- as.integer(mp_vec >= 0.50)

  # Check Discrepancy between MAP and Marginal Classifications
  has_discrepancy <- any(map_pattern != marginal_class)
  discrepancy_attrs <- which(map_pattern != marginal_class)

  # 6. Attribute Mastery Categorization
  # Definite Master: >= 0.70; Borderline/Developing: 0.30 to < 0.70; Definite Non-Master: < 0.30
  attr_status <- character(K)
  for (k in seq_len(K)) {
    attr_status[k] <- if (mp_vec[k] >= 0.70) {
      if (lang == "id") "Telah Dikuasai" else "Mastered"
    } else if (mp_vec[k] >= 0.30) {
      if (lang == "id") "Tahap Berkembang" else "Developing"
    } else {
      if (lang == "id") "Belum Dikuasai" else "Non-Mastered"
    }
  }

  attr_profile_df <- data.frame(
    Index = seq_len(K),
    Code = attr_codes,
    Name = attr_names,
    Description = attr_desc,
    MAP_Class = as.integer(map_pattern),
    Marginal_Class = marginal_class,
    Mastery_Probability = round(mp_vec, 4),
    Status = attr_status,
    stringsAsFactors = FALSE
  )

  mastered_idx <- which(mp_vec >= 0.70)
  developing_idx <- which(mp_vec >= 0.30 & mp_vec < 0.70)
  unmastered_idx <- which(mp_vec < 0.30)

  # 7. Evidence-Based Instructional Interpretation Engine
  # CRITICAL PRINCIPLE: Distinguish non-mastery from diagnosed misconception
  interp_text <- if (lang == "id") {
    lines <- c(
      sprintf("### DOSIR DIAGNOSTIK KOGNITIF: PESERTA #%d", idx),
      sprintf("**Model Kalibrasi**: %s (%s)", fit$model %||% "CDM", fit$engine %||% "Native EM"),
      sprintf("**Pola Klasifikasi MAP**: [%s] (%s) dengan probabilitas posterior P_max = %.3f", map_string, map_label, p_max),
      sprintf("**Tingkat Kepastian**: %s | Margin Terhadap Runner-up: %.3f | Entropi Ternormalisasi: %.3f", certainty_tier, margin, shannon_entropy),
      ""
    )

    if (has_discrepancy) {
      lines <- c(lines,
        sprintf("> [!WARNING] **Diskrepansi Klasifikasi MAP vs Marginal**: Terdeteksi perbedaan pada atribut: %s. Hal ini mengindikasikan adanya korelasi antar-atribut atau ketidakpastian posterior pada konfigurasi kelas laten.",
                paste(attr_codes[discrepancy_attrs], collapse = ", ")),
        ""
      )
    }

    lines <- c(lines, "#### 1. Status Penguasaan Atribut Kognitif:")
    if (length(mastered_idx) > 0) {
      m_str <- paste(sprintf("- **%s (%s)**: Probabilitas = %.1f%%", attr_codes[mastered_idx], attr_names[mastered_idx], mp_vec[mastered_idx] * 100), collapse = "\n")
      lines <- c(lines, "**Kompetensi yang Telah Dikuasai (P >= 70%):**", m_str)
    } else {
      lines <- c(lines, "**Kompetensi yang Telah Dikuasai**: Tidak ada atribut yang memenuhi ambang batas penguasaan tinggi.")
    }

    if (length(developing_idx) > 0) {
      d_str <- paste(sprintf("- **%s (%s)**: Probabilitas = %.1f%% (Performa Belum Konsisten)", attr_codes[developing_idx], attr_names[developing_idx], mp_vec[developing_idx] * 100), collapse = "\n")
      lines <- c(lines, "\n**Atribut dalam Tahap Berkembang (30% <= P < 70%):**", d_str)
    }

    if (length(unmastered_idx) > 0) {
      u_str <- paste(sprintf("- **%s (%s)**: Probabilitas = %.1f%% (Kesenjangan Kognitif Teridentifikasi)", attr_codes[unmastered_idx], attr_names[unmastered_idx], mp_vec[unmastered_idx] * 100), collapse = "\n")
      lines <- c(lines, "\n**Atribut Belum Dikuasai (P < 30%):**", u_str)
    }

    lines <- c(lines,
      "\n#### 2. Penjelasan Psikometris & Rekomendasi Instruksional:",
      "> [!IMPORTANT] **Catatan Metodologis**: Status 'Belum Dikuasai' mengindikasikan bahwa peserta didik belum memenuhi bukti operasional penguasaan atribut kognitif yang dipersyaratkan. Status ini *tidak boleh disamakan secara otomatis dengan miskonsepsi spesifik*. Diagnosis miskonsepsi memerlukan analisis pengecoh (distractor) atau protokol wawancara kualitatif langsung.",
      ""
    )

    # Differentiated Pedagogical Recommendations
    if (length(unmastered_idx) == K) {
      lines <- c(lines, "**Rekomendasi Intervensi (Remediasi Menyeluruh)**: Peserta didik memerlukan pembelajaran remedial fondasional bertahap, dimulai dari konsep-konsep prasyarat paling mendasar sebelum diberikan soal integratif multi-atribut.")
    } else if (length(mastered_idx) == K) {
      lines <- c(lines, "**Rekomendasi Pengayaan**: Peserta didik telah menguasai seluruh atribut kognitif dengan konsistensi tinggi. Direkomendasikan untuk diberikan tugas sintesis tingkat tinggi, transfer konsep pada domain baru, atau pemecahan masalah non-rutin.")
    } else {
      rec_parts <- character(0)
      if (length(unmastered_idx) > 0) {
        rec_parts <- c(rec_parts, sprintf("Fokuskan pembelajaran terarah pada remediasi atribut prasyarat: **%s** melalui scaffolding bertahap.", paste(attr_codes[unmastered_idx], collapse = ", ")))
      }
      if (length(developing_idx) > 0) {
        rec_parts <- c(rec_parts, sprintf("Berikan latihan pemantapan dan umpan balik langsung pada atribut borderline: **%s** untuk meningkatkan konsistensi penerapan.", paste(attr_codes[developing_idx], collapse = ", ")))
      }
      if (length(mastered_idx) > 0) {
        rec_parts <- c(rec_parts, sprintf("Manfaatkan kekuatan pada atribut yang telah dikuasai (**%s**) sebagai jembatan analogi untuk membangun pemahaman baru.", paste(attr_codes[mastered_idx], collapse = ", ")))
      }
      lines <- c(lines, paste("**Rekomendasi Intervensi Terdiferensiasi**:", paste(rec_parts, collapse = " ")))
    }

    paste(lines, collapse = "\n")
  } else {
    lines <- c(
      sprintf("### COGNITIVE DIAGNOSTIC DOSSIER: EXAMINEE #%d", idx),
      sprintf("**Fitted Model**: %s (%s)", fit$model %||% "CDM", fit$engine %||% "Native EM"),
      sprintf("**MAP Profile Classification**: [%s] (%s) with posterior certainty P_max = %.3f", map_string, map_label, p_max),
      sprintf("**Certainty Level**: %s | Margin vs Runner-up: %.3f | Normalized Entropy: %.3f", certainty_tier, margin, shannon_entropy),
      ""
    )

    if (has_discrepancy) {
      lines <- c(lines,
        sprintf("> [!WARNING] **MAP vs Marginal Discrepancy Detected**: Inconsistencies observed on attribute(s): %s. This indicates posterior classification uncertainty or multi-attribute correlation dependencies.",
                paste(attr_codes[discrepancy_attrs], collapse = ", ")),
        ""
      )
    }

    lines <- c(lines, "#### 1. Cognitive Attribute Mastery Status:")
    if (length(mastered_idx) > 0) {
      m_str <- paste(sprintf("- **%s (%s)**: Posterior Probability = %.1f%%", attr_codes[mastered_idx], attr_names[mastered_idx], mp_vec[mastered_idx] * 100), collapse = "\n")
      lines <- c(lines, "**Mastered Competencies (P >= 70%):**", m_str)
    } else {
      lines <- c(lines, "**Mastered Competencies**: No attributes met the high-mastery threshold.")
    }

    if (length(developing_idx) > 0) {
      d_str <- paste(sprintf("- **%s (%s)**: Posterior Probability = %.1f%% (Inconsistent Performance)", attr_codes[developing_idx], attr_names[developing_idx], mp_vec[developing_idx] * 100), collapse = "\n")
      lines <- c(lines, "\n**Developing Attributes (30% <= P < 70%):**", d_str)
    }

    if (length(unmastered_idx) > 0) {
      u_str <- paste(sprintf("- **%s (%s)**: Posterior Probability = %.1f%% (Identified Cognitive Gap)", attr_codes[unmastered_idx], attr_names[unmastered_idx], mp_vec[unmastered_idx] * 100), collapse = "\n")
      lines <- c(lines, "\n**Non-Mastered Attributes (P < 30%):**", u_str)
    }

    lines <- c(lines,
      "\n#### 2. Psychometric Rationale & Instructional Follow-up:",
      "> [!IMPORTANT] **Methodological Advisory**: Non-mastery reflects an absence of empirical evidence for attribute execution; *it must not be conflated with a specific diagnosed misconception*. Misconception diagnosis requires distractor-driven cognitive models or direct think-aloud qualitative analysis.",
      ""
    )

    if (length(unmastered_idx) == K) {
      lines <- c(lines, "**Instructional Action Plan (Foundational Remediation)**: Provide structured, foundational remedial instruction focused on core prerequisite concepts before introducing complex multi-attribute tasks.")
    } else if (length(mastered_idx) == K) {
      lines <- c(lines, "**Instructional Action Plan (Enrichment)**: The student has attained robust mastery across all measured attributes. Recommend advanced synthesis problems, novel transfer domains, and open-ended inquiry.")
    } else {
      rec_parts <- character(0)
      if (length(unmastered_idx) > 0) {
        rec_parts <- c(rec_parts, sprintf("Prioritize scaffolded remediation on prerequisite attribute(s): **%s**.", paste(attr_codes[unmastered_idx], collapse = ", ")))
      }
      if (length(developing_idx) > 0) {
        rec_parts <- c(rec_parts, sprintf("Provide targeted deliberate practice and formative feedback on borderline attribute(s): **%s** to stabilize consistency.", paste(attr_codes[developing_idx], collapse = ", ")))
      }
      if (length(mastered_idx) > 0) {
        rec_parts <- c(rec_parts, sprintf("Leverage mastered attribute strengths (**%s**) as anchoring bridges for developing competencies.", paste(attr_codes[mastered_idx], collapse = ", ")))
      }
      lines <- c(lines, paste("**Differentiated Instructional Strategy**:", paste(rec_parts, collapse = " ")))
    }

    paste(lines, collapse = "\n")
  }

  list(
    person_id = idx,
    map_pattern = as.integer(map_pattern),
    map_string = map_string,
    map_label = map_label,
    p_max = round(p_max, 4),
    runner_up_pattern = runner_up_string,
    runner_up_label = runner_up_label,
    p_second = round(p_second, 4),
    certainty_margin = round(margin, 4),
    shannon_entropy = round(shannon_entropy, 4),
    certainty_tier = certainty_tier,
    marginal_probabilities = round(mp_vec, 4),
    marginal_classes = marginal_class,
    has_discrepancy = has_discrepancy,
    discrepancy_attributes = attr_codes[discrepancy_attrs],
    attribute_profile_table = attr_profile_df,
    posterior_distribution_table = post_df,
    mastered_attributes = attr_codes[mastered_idx],
    developing_attributes = attr_codes[developing_idx],
    unmastered_attributes = attr_codes[unmastered_idx],
    interpretation_text = interp_text,
    lang = lang
  )
}

#' Group-Level Cognitive Diagnostic Analysis
#'
#' @description Computes sample mastery prevalence, probability distributions,
#' latent class frequencies, pairwise co-mastery correlations, and conditional dependencies.
#'
#' @param fit A fitted CDM object (pcds_model_fit)
#' @param attributes_df Optional attribute metadata
#' @param Q Optional Q-matrix
#' @return A structured list containing group-level psychometric tables and distributions.
pcds_group_diagnostic_analysis <- function(fit, attributes_df = NULL, Q = NULL) {
  if (is.null(fit)) return(NULL)

  post_mat <- fit$posterior
  patterns <- fit$patterns
  map_mat <- fit$map
  mp_mat <- fit$mp
  if (is.null(post_mat) || is.null(patterns)) return(NULL)

  N <- nrow(post_mat)
  L <- nrow(patterns)
  K <- ncol(patterns)

  attr_codes <- if (!is.null(attributes_df) && nrow(attributes_df) == K && "code" %in% names(attributes_df)) {
    as.character(attributes_df$code)
  } else {
    paste0("A", seq_len(K))
  }

  attr_names <- if (!is.null(attributes_df) && nrow(attributes_df) == K && "name" %in% names(attributes_df)) {
    as.character(attributes_df$name)
  } else {
    attr_codes
  }

  if (is.null(map_mat)) {
    map_idx <- max.col(post_mat)
    map_mat <- patterns[map_idx, , drop = FALSE]
  }
  if (is.null(mp_mat)) {
    mp_mat <- post_mat %*% patterns
  }

  # 1. Attribute Mastery Prevalence & Distribution Metrics
  prevalence_df <- data.frame(
    Attribute_Code = attr_codes,
    Attribute_Name = attr_names,
    MAP_Mastery_Count = as.integer(colSums(map_mat == 1L)),
    MAP_Prevalence = round(colMeans(map_mat == 1L), 4),
    Mean_Marginal_Prob = round(colMeans(mp_mat), 4),
    Marginal_Prevalence = round(colMeans(mp_mat >= 0.50), 4),
    Prevalence_Discrepancy = round(colMeans(map_mat == 1L) - colMeans(mp_mat), 4),
    SD_Marginal_Prob = round(apply(mp_mat, 2, stats::sd), 4),
    Median_Prob = round(apply(mp_mat, 2, stats::median), 4),
    Q25_Prob = round(apply(mp_mat, 2, function(x) stats::quantile(x, 0.25)), 4),
    Q75_Prob = round(apply(mp_mat, 2, function(x) stats::quantile(x, 0.75)), 4),
    Pct_Definite_Master = round(colMeans(mp_mat >= 0.70) * 100, 1),
    Pct_Developing = round(colMeans(mp_mat >= 0.30 & mp_mat < 0.70) * 100, 1),
    Pct_Definite_NonMaster = round(colMeans(mp_mat < 0.30) * 100, 1),
    stringsAsFactors = FALSE
  )

  # 2. Latent Profile Distribution (Observed vs Posterior Expectation)
  pattern_strings <- apply(patterns, 1, paste0, collapse = "")
  pattern_labels <- vapply(seq_len(L), function(l) {
    k_active <- which(patterns[l, ] == 1L)
    if (length(k_active) == 0) "Zero State [None]"
    else if (length(k_active) == K) "Full Mastery [All]"
    else paste(attr_codes[k_active], collapse = "+")
  }, character(1))

  map_strings <- apply(map_mat, 1, paste0, collapse = "")
  map_counts <- table(factor(map_strings, levels = pattern_strings))

  exp_counts <- colSums(post_mat)
  exp_props <- exp_counts / N

  profile_df <- data.frame(
    Pattern_Code = pattern_strings,
    Pattern_Label = pattern_labels,
    Mastered_Attributes_Count = as.integer(rowSums(patterns)),
    MAP_Frequency = as.integer(map_counts),
    MAP_Proportion = round(as.numeric(map_counts) / N, 4),
    Expected_Frequency = round(exp_counts, 2),
    Expected_Proportion = round(exp_props, 4),
    Prior_Class_Probability = round(as.numeric(fit$class_probabilities %||% rep(1/L, L)), 4),
    stringsAsFactors = FALSE
  )
  profile_df <- profile_df[order(-profile_df$MAP_Frequency, -profile_df$Expected_Frequency), ]
  rownames(profile_df) <- NULL

  # 3. Attribute Co-Mastery & Correlation Matrix
  phi_mat <- tryCatch(cor(map_mat), error = function(e) matrix(NA, K, K))
  colnames(phi_mat) <- attr_codes
  rownames(phi_mat) <- attr_codes

  joint_mat <- matrix(0, nrow = K, ncol = K, dimnames = list(attr_codes, attr_codes))
  cond_mat <- matrix(0, nrow = K, ncol = K, dimnames = list(attr_codes, attr_codes))

  for (i in seq_len(K)) {
    for (j in seq_len(K)) {
      joint_mat[i, j] <- mean(map_mat[, i] == 1L & map_mat[, j] == 1L)
      cond_mat[i, j] <- if (sum(map_mat[, j] == 1L) > 0) {
        sum(map_mat[, i] == 1L & map_mat[, j] == 1L) / sum(map_mat[, j] == 1L)
      } else {
        NA_real_
      }
    }
  }

  # 4. Cohort Mastery Tiers (Stratification)
  total_mastered <- rowSums(map_mat)
  tier_counts <- table(factor(total_mastered, levels = 0:K))
  tier_names <- vapply(0:K, function(s) {
    if (s == 0) "Novice / Non-Master (0 Attributes)"
    else if (s == K) "Comprehensive Master (All Attributes)"
    else if (s <= ceiling(K / 2)) sprintf("Developing Core (1-%d Attributes)", ceiling(K / 2))
    else sprintf("Proficient Advanced (%d-%d Attributes)", ceiling(K / 2) + 1, K - 1)
  }, character(1))

  tier_df <- data.frame(
    Mastered_Count = 0:K,
    Tier_Category = tier_names,
    Frequency = as.integer(tier_counts),
    Proportion = round(as.numeric(tier_counts) / N, 4),
    stringsAsFactors = FALSE
  )

  list(
    prevalence_table = prevalence_df,
    latent_profiles = profile_df,
    phi_correlation_matrix = round(phi_mat, 3),
    joint_mastery_matrix = round(joint_mat, 3),
    conditional_mastery_matrix = round(cond_mat, 3),
    performance_tiers = tier_df,
    N = N,
    K = K,
    L = L
  )
}

#' Batch Evaluation of Diagnostic Interpretations
#'
#' @description Computes individual dossiers for all examinees in the sample and summarizes
#' cohort-level instructional intervention requirements.
#'
#' @param fit A fitted CDM object
#' @param attributes_df Optional attribute metadata
#' @param lang Language ("en" or "id")
#' @return A list containing all individual dossiers and a cohort needs summary table.
pcds_batch_diagnostic_interpretations <- function(fit, attributes_df = NULL, lang = c("en", "id")) {
  if (is.null(fit)) return(NULL)
  lang <- match.arg(lang)
  N <- nrow(fit$posterior)

  dossiers <- vector("list", N)
  for (i in seq_len(N)) {
    dossiers[[i]] <- pcds_individual_diagnostic_dossier(fit, person_id = i, attributes_df = attributes_df, lang = lang)
  }

  # Summarize Instructional Needs
  n_all_unmastered <- sum(vapply(dossiers, function(d) length(d$mastered_attributes) == 0, logical(1)))
  n_all_mastered <- sum(vapply(dossiers, function(d) length(d$unmastered_attributes) == 0 && length(d$developing_attributes) == 0, logical(1)))
  n_differentiated <- N - n_all_unmastered - n_all_mastered
  n_ambiguous <- sum(vapply(dossiers, function(d) grepl("Ambiguous|Ketidakpastian", d$certainty_tier), logical(1)))

  cohort_summary <- data.frame(
    Instructional_Pathway = c(
      "Comprehensive Remediation (Zero Mastered)",
      "Differentiated Targeted Bridging (Mixed Mastery)",
      "High-Mastery Enrichment (Full Mastery)",
      "Ambiguous Posterior Classification (Requires Re-testing)"
    ),
    Examinee_Count = c(n_all_unmastered, n_differentiated, n_all_mastered, n_ambiguous),
    Proportion = round(c(n_all_unmastered, n_differentiated, n_all_mastered, n_ambiguous) / N, 4),
    stringsAsFactors = FALSE
  )

  list(
    dossiers = dossiers,
    cohort_summary = cohort_summary,
    N = N
  )
}

# ==============================================================================
# SVG DIAGNOSTIC VISUALIZATION ENGINE
# ==============================================================================

#' Generate SVG Examinee-by-Attribute Mastery Heatmap
#'
#' @description Renders a high-resolution, lightweight SVG matrix showing individual
#' marginal mastery probabilities across attributes for a sample of examinees.
#'
#' @param fit Fitted CDM object
#' @param max_n Maximum examinees to display (default = 40)
#' @param sort_by Sort order ("mastery", "id", or "entropy")
#' @return A clean SVG string
pcds_svg_examinee_heatmap <- function(fit, max_n = 40, sort_by = c("mastery", "id", "entropy")) {
  if (is.null(fit) || is.null(fit$mp)) return("")
  sort_by <- match.arg(sort_by)

  mp_mat <- fit$mp
  N_total <- nrow(mp_mat)
  K <- ncol(mp_mat)
  N_show <- min(N_total, max_n)

  # Sorting
  order_idx <- if (sort_by == "mastery") {
    order(-rowSums(mp_mat), seq_len(N_total))
  } else if (sort_by == "entropy") {
    u <- pcds_classification_uncertainty(fit)
    if (!is.null(u)) order(-u$person_uncertainty$Normalized_Entropy) else seq_len(N_total)
  } else {
    seq_len(N_total)
  }
  sub_idx <- order_idx[seq_len(N_show)]
  sub_mp <- mp_mat[sub_idx, , drop = FALSE]

  attr_codes <- colnames(mp_mat) %||% paste0("A", seq_len(K))

  # SVG Dimensions
  left_margin <- 90
  top_margin <- 45
  cell_w <- max(45, min(75, 400 / K))
  cell_h <- 18
  plot_w <- left_margin + K * cell_w + 30
  plot_w <- max(plot_w, 440)  # prevents title/legend clipping in the SVG viewBox
  plot_h <- top_margin + N_show * cell_h + 40

  # Color Interpolation: 0.0 (Crimson #DC2626) -> 0.50 (Amber #F59E0B) -> 1.0 (Emerald #059669)
  prob_to_color <- function(p) {
    if (is.na(p)) return("#94A3B8")
    if (p < 0.5) {
      t <- p / 0.5
      r <- round(220 + t * (245 - 220))
      g <- round(38 + t * (158 - 38))
      b <- round(38 + t * (11 - 38))
    } else {
      t <- (p - 0.5) / 0.5
      r <- round(245 + t * (5 - 245))
      g <- round(158 + t * (150 - 158))
      b <- round(11 + t * (105 - 11))
    }
    sprintf("rgb(%d, %d, %d)", r, g, b)
  }

  svg <- c(
    sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" style="width:100%%; max-width:%dpx; font-family:Inter,sans-serif; background:#FFFFFF; border-radius:8px; border:1px solid #E2E8F0;">',
            plot_w, plot_h, plot_w),
    '<style>.grid-cell { transition: opacity 0.15s; } .grid-cell:hover { opacity: 0.8; stroke: #0F1E36; stroke-width: 1.5; }</style>'
  )

  # Title and Column Headers
  svg <- c(svg,
    sprintf('<text x="20" y="24" font-size="13" font-weight="700" fill="#0F1E36">Examinee-by-Attribute Mastery Heatmap (N=%d displayed)</text>', N_show)
  )

  for (k in seq_len(K)) {
    x_pos <- left_margin + (k - 1) * cell_w + cell_w / 2
    svg <- c(svg, sprintf('<text x="%.1f" y="%d" font-size="11" font-weight="600" fill="#475569" text-anchor="middle">%s</text>', x_pos, top_margin - 8, attr_codes[k]))
  }

  # Rows & Cells
  for (i in seq_len(N_show)) {
    y_pos <- top_margin + (i - 1) * cell_h
    p_id <- sub_idx[i]
    svg <- c(svg, sprintf('<text x="%d" y="%.1f" font-size="10" font-weight="500" fill="#64748B" text-anchor="end">Examinee #%d</text>',
                           left_margin - 10, y_pos + cell_h * 0.75, p_id))

    for (k in seq_len(K)) {
      x_pos <- left_margin + (k - 1) * cell_w
      p_val <- sub_mp[i, k]
      fill_col <- prob_to_color(p_val)
      text_col <- if (p_val < 0.25 || p_val > 0.75) "#FFFFFF" else "#1E293B"

      svg <- c(svg,
        sprintf('<rect class="grid-cell" x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s" stroke="#FFFFFF" stroke-width="1"><title>Examinee #%d | %s: %.1f%%</title></rect>',
                x_pos, y_pos, cell_w, cell_h, fill_col, p_id, attr_codes[k], p_val * 100),
        sprintf('<text x="%.1f" y="%.1f" font-size="9" font-weight="600" fill="%s" text-anchor="middle" pointer-events="none">%.2f</text>',
                x_pos + cell_w / 2, y_pos + cell_h * 0.75, text_col, p_val)
      )
    }
  }

  # Legend
  legend_y <- top_margin + N_show * cell_h + 20
  svg <- c(svg,
    sprintf('<text x="%d" y="%d" font-size="10" fill="#64748B">Mastery Probability:</text>', left_margin, legend_y),
    sprintf('<rect x="%d" y="%d" width="12" height="10" fill="#DC2626" rx="2"/>', left_margin + 120, legend_y - 8),
    sprintf('<text x="%d" y="%d" font-size="9" fill="#475569">&lt; 0.30 (Gap)</text>', left_margin + 136, legend_y),
    sprintf('<rect x="%d" y="%d" width="12" height="10" fill="#F59E0B" rx="2"/>', left_margin + 225, legend_y - 8),
    sprintf('<text x="%d" y="%d" font-size="9" fill="#475569">0.30 - 0.70 (Developing)</text>', left_margin + 241, legend_y),
    sprintf('<rect x="%d" y="%d" width="12" height="10" fill="#059669" rx="2"/>', left_margin + 380, legend_y - 8),
    sprintf('<text x="%d" y="%d" font-size="9" fill="#475569">&gt;= 0.70 (Mastered)</text>', left_margin + 396, legend_y),
    '</svg>'
  )

  paste(svg, collapse = "\n")
}

#' Generate SVG Individual Mastery Profile Chart
#'
#' @description Renders a clean horizontal bar chart displaying marginal mastery probabilities
#' against decision thresholds with confidence tier highlighting.
#'
#' @param dossier Individual diagnostic dossier from pcds_individual_diagnostic_dossier
#' @return A clean SVG string
pcds_svg_individual_profile <- function(dossier) {
  if (is.null(dossier)) return("")

  df <- dossier$attribute_profile_table
  K <- nrow(df)
  if (K == 0) return("")

  bar_h <- 26
  left_margin <- 130
  right_margin <- 65
  top_margin <- 45
  chart_w <- 280
  plot_w <- left_margin + chart_w + right_margin
  plot_w <- max(plot_w, 440)  # prevents title/legend clipping in the SVG viewBox
  plot_h <- top_margin + K * (bar_h + 12) + 35

  svg <- c(
    sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" style="width:100%%; max-width:%dpx; font-family:Inter,sans-serif; background:#FFFFFF; border-radius:8px; border:1px solid #E2E8F0;">',
            plot_w, plot_h, plot_w),
    sprintf('<text x="20" y="24" font-size="13" font-weight="700" fill="#0F1E36">Examinee #%d: Mastery Profile by Attribute</text>', dossier$person_id)
  )

  # Grid & Reference Lines
  for (pct in c(0, 0.30, 0.50, 0.70, 1.0)) {
    x_pos <- left_margin + pct * chart_w
    stroke_style <- if (pct == 0.50) 'stroke="#0F1E36" stroke-width="1.5" stroke-dasharray="3,3"' else 'stroke="#E2E8F0" stroke-width="1"'
    svg <- c(svg,
      sprintf('<line x1="%.1f" y1="%d" x2="%.1f" y2="%d" %s/>', x_pos, top_margin - 5, x_pos, top_margin + K * (bar_h + 12) - 5, stroke_style),
      sprintf('<text x="%.1f" y="%d" font-size="9" fill="#94A3B8" text-anchor="middle">%.0f%%</text>', x_pos, top_margin - 8, pct * 100)
    )
  }

  # Attribute Bars
  for (k in seq_len(K)) {
    y_pos <- top_margin + (k - 1) * (bar_h + 12)
    p_val <- df$Mastery_Probability[k]
    bar_w <- p_val * chart_w

    bar_col <- if (p_val >= 0.70) "#059669" else if (p_val >= 0.30) "#F59E0B" else "#DC2626"
    status_label <- df$Status[k]

    svg <- c(svg,
      sprintf('<text x="%d" y="%.1f" font-size="11" font-weight="600" fill="#334155" text-anchor="end">%s</text>',
              left_margin - 12, y_pos + bar_h * 0.65, df$Code[k]),
      sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="#F1F5F9" rx="4"/>', left_margin, y_pos, chart_w, bar_h),
      sprintf('<rect x="%d" y="%d" width="%.1f" height="%d" fill="%s" rx="4"><title>%s: %.1f%% (%s)</title></rect>',
              left_margin, y_pos, bar_w, bar_h, bar_col, df$Name[k], p_val * 100, status_label),
      sprintf('<text x="%.1f" y="%.1f" font-size="10" font-weight="700" fill="#0F1E36">%.1f%%</text>',
              left_margin + chart_w + 10, y_pos + bar_h * 0.65, p_val * 100)
    )
  }

  # Bottom legend
  foot_y <- top_margin + K * (bar_h + 12) + 18
  svg <- c(svg,
    sprintf('<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#0F1E36" stroke-width="1.5" stroke-dasharray="3,3"/>', left_margin, foot_y, left_margin + 20, foot_y),
    sprintf('<text x="%d" y="%d" font-size="9" fill="#475569">0.50 Decision Cutoff</text>', left_margin + 26, foot_y + 3),
    sprintf('<text x="%d" y="%d" font-size="9" fill="#64748B">Certainty: %s (H = %.3f)</text>', left_margin + 170, foot_y + 3, dossier$certainty_tier, dossier$shannon_entropy),
    '</svg>'
  )

  paste(svg, collapse = "\n")
}

#' Generate SVG Latent Class Posterior Distribution
#'
#' @description Displays the posterior probability distribution P(alpha_l | Y_i) across
#' the top candidate latent profiles for an examinee.
#'
#' @param dossier Individual diagnostic dossier
#' @param top_l Number of top candidate profiles to display (default = 6)
#' @return SVG string
pcds_svg_posterior_distribution <- function(dossier, top_l = 6) {
  if (is.null(dossier)) return("")
  df <- dossier$posterior_distribution_table
  if (is.null(df) || nrow(df) == 0) return("")

  sub_df <- head(df, top_l)
  L_show <- nrow(sub_df)

  bar_h <- 22
  left_margin <- 140
  chart_w <- 220
  right_margin <- 65
  top_margin <- 40
  plot_w <- left_margin + chart_w + right_margin
  plot_w <- max(plot_w, 440)  # prevents title/legend clipping in the SVG viewBox
  plot_h <- top_margin + L_show * (bar_h + 10) + 30

  svg <- c(
    sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" style="width:100%%; max-width:%dpx; font-family:Inter,sans-serif; background:#FFFFFF; border-radius:8px; border:1px solid #E2E8F0;">',
            plot_w, plot_h, plot_w),
    sprintf('<text x="20" y="24" font-size="12" font-weight="700" fill="#0F1E36">Top Latent Pattern Probabilities P(&alpha; | Y)</text>')
  )

  max_p <- max(sub_df$Posterior_Prob, 0.01)

  for (l in seq_len(L_show)) {
    y_pos <- top_margin + (l - 1) * (bar_h + 10)
    p_val <- sub_df$Posterior_Prob[l]
    bar_w <- (p_val / 1.0) * chart_w
    is_map <- l == 1

    bar_col <- if (is_map) "#0F1E36" else "#94A3B8"
    pat_label <- sprintf("[%s] %s", sub_df$Pattern_Code[l], if (is_map) "(MAP)" else "")

    svg <- c(svg,
      sprintf('<text x="%d" y="%.1f" font-size="10" font-weight="%s" fill="%s" text-anchor="end">%s</text>',
              left_margin - 10, y_pos + bar_h * 0.65, if (is_map) "700" else "500", if (is_map) "#0F1E36" else "#64748B", pat_label),
      sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="#F8FAFC" rx="3"/>', left_margin, y_pos, chart_w, bar_h),
      sprintf('<rect x="%d" y="%d" width="%.1f" height="%d" fill="%s" rx="3"/>', left_margin, y_pos, bar_w, bar_h, bar_col),
      sprintf('<text x="%.1f" y="%.1f" font-size="10" font-weight="600" fill="#0F1E36">%.3f</text>',
              left_margin + bar_w + 6, y_pos + bar_h * 0.65, p_val)
    )
  }

  svg <- c(svg, '</svg>')
  paste(svg, collapse = "\n")
}

#' Generate SVG Attribute Prevalence Comparison Plot
#'
#' @description Compares sample-wide MAP prevalence vs Mean Marginal Probability.
#'
#' @param group_diag Group diagnostic analysis object from pcds_group_diagnostic_analysis
#' @return SVG string
pcds_svg_attribute_prevalence <- function(group_diag) {
  if (is.null(group_diag) || is.null(group_diag$prevalence_table)) return("")
  df <- group_diag$prevalence_table
  K <- nrow(df)
  if (K == 0) return("")

  bar_h <- 18
  group_gap <- 16
  left_margin <- 90
  chart_w <- 260
  right_margin <- 70
  top_margin <- 45
  plot_w <- left_margin + chart_w + right_margin
  plot_w <- max(plot_w, 440)  # prevents title/legend clipping in the SVG viewBox
  plot_h <- top_margin + K * (2 * bar_h + group_gap) + 35

  svg <- c(
    sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" style="width:100%%; max-width:%dpx; font-family:Inter,sans-serif; background:#FFFFFF; border-radius:8px; border:1px solid #E2E8F0;">',
            plot_w, plot_h, plot_w),
    '<text x="20" y="24" font-size="13" font-weight="700" fill="#0F1E36">Sample Attribute Mastery Prevalence (N = ', group_diag$N, ')</text>'
  )

  # Grid Lines
  for (pct in c(0, 0.25, 0.50, 0.75, 1.0)) {
    x_pos <- left_margin + pct * chart_w
    svg <- c(svg,
      sprintf('<line x1="%.1f" y1="%d" x2="%.1f" y2="%d" stroke="#F1F5F9" stroke-width="1"/>', x_pos, top_margin - 5, x_pos, top_margin + K * (2 * bar_h + group_gap) - 5),
      sprintf('<text x="%.1f" y="%d" font-size="9" fill="#94A3B8" text-anchor="middle">%.0f%%</text>', x_pos, top_margin - 8, pct * 100)
    )
  }

  for (k in seq_len(K)) {
    y_pos <- top_margin + (k - 1) * (2 * bar_h + group_gap)
    map_prev <- df$MAP_Prevalence[k]
    mean_mp <- df$Mean_Marginal_Prob[k]

    w_map <- map_prev * chart_w
    w_mp <- mean_mp * chart_w

    svg <- c(svg,
      sprintf('<text x="%d" y="%.1f" font-size="11" font-weight="700" fill="#1E293B" text-anchor="end">%s</text>',
              left_margin - 12, y_pos + bar_h, df$Attribute_Code[k]),
      # MAP Bar
      sprintf('<rect x="%d" y="%d" width="%.1f" height="%d" fill="#0F1E36" rx="2"><title>%s MAP: %.1f%%</title></rect>',
              left_margin, y_pos, w_map, bar_h, df$Attribute_Code[k], map_prev * 100),
      sprintf('<text x="%.1f" y="%.1f" font-size="9" font-weight="600" fill="#0F1E36">%.1f%%</text>',
              left_margin + w_map + 6, y_pos + bar_h * 0.75, map_prev * 100),
      # Mean MP Bar
      sprintf('<rect x="%d" y="%d" width="%.1f" height="%d" fill="#3B82F6" rx="2"><title>%s Mean MP: %.1f%%</title></rect>',
              left_margin, y_pos + bar_h + 2, w_mp, bar_h, df$Attribute_Code[k], mean_mp * 100),
      sprintf('<text x="%.1f" y="%.1f" font-size="9" font-weight="600" fill="#3B82F6">%.1f%%</text>',
              left_margin + w_mp + 6, y_pos + bar_h * 1.75 + 2, mean_mp * 100)
    )
  }

  # Legend
  foot_y <- top_margin + K * (2 * bar_h + group_gap) + 16
  svg <- c(svg,
    sprintf('<rect x="%d" y="%d" width="12" height="10" fill="#0F1E36" rx="2"/>', left_margin, foot_y - 8),
    sprintf('<text x="%d" y="%d" font-size="10" fill="#334155">MAP Prevalence (Binary)</text>', left_margin + 16, foot_y),
    sprintf('<rect x="%d" y="%d" width="12" height="10" fill="#3B82F6" rx="2"/>', left_margin + 175, foot_y - 8),
    sprintf('<text x="%d" y="%d" font-size="10" fill="#334155">Mean Marginal Prob (Continuous)</text>', left_margin + 191, foot_y),
    '</svg>'
  )

  paste(svg, collapse = "\n")
}

#' Generate SVG Classification Uncertainty Scatter Plot
#'
#' @description Plots examinees on Normalized Entropy vs Certainty Margin to visualize
#' the distribution of classification ambiguity across the sample.
#'
#' @param fit Fitted CDM object
#' @return SVG string
pcds_svg_uncertainty_scatter <- function(fit) {
  if (is.null(fit)) return("")
  u <- pcds_classification_uncertainty(fit)
  if (is.null(u) || is.null(u$person_uncertainty)) return("")

  df <- u$person_uncertainty
  N <- nrow(df)
  if (N == 0) return("")

  plot_w <- 420
  plot_h <- 280
  left_margin <- 50
  bottom_margin <- 45
  top_margin <- 35
  right_margin <- 25

  inner_w <- plot_w - left_margin - right_margin
  inner_h <- plot_h - top_margin - bottom_margin

  svg <- c(
    sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" style="width:100%%; max-width:%dpx; font-family:Inter,sans-serif; background:#FFFFFF; border-radius:8px; border:1px solid #E2E8F0;">',
            plot_w, plot_h, plot_w),
    '<text x="20" y="22" font-size="12" font-weight="700" fill="#0F1E36">Classification Certainty Margin vs Normalized Entropy</text>'
  )

  # Axes & Bounding Box
  svg <- c(svg,
    sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="#F8FAFC" stroke="#E2E8F0"/>', left_margin, top_margin, inner_w, inner_h)
  )

  # Grid & Axis Labels
  for (val in c(0, 0.25, 0.50, 0.75, 1.0)) {
    # X-axis: Entropy [0, 1]
    x_pos <- left_margin + val * inner_w
    svg <- c(svg,
      sprintf('<line x1="%.1f" y1="%d" x2="%.1f" y2="%d" stroke="#E2E8F0" stroke-width="1"/>', x_pos, top_margin, x_pos, top_margin + inner_h),
      sprintf('<text x="%.1f" y="%d" font-size="9" fill="#94A3B8" text-anchor="middle">%.2f</text>', x_pos, top_margin + inner_h + 14, val)
    )
    # Y-axis: Margin [0, 1]
    y_pos <- top_margin + (1 - val) * inner_h
    svg <- c(svg,
      sprintf('<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="#E2E8F0" stroke-width="1"/>', left_margin, y_pos, left_margin + inner_w, y_pos),
      sprintf('<text x="%d" y="%.1f" font-size="9" fill="#94A3B8" text-anchor="end">%.2f</text>', left_margin - 8, y_pos + 3, val)
    )
  }

  svg <- c(svg,
    sprintf('<text x="%.1f" y="%.1f" font-size="10" font-weight="600" fill="#64748B" text-anchor="middle">Normalized Shannon Entropy (H)</text>', left_margin + inner_w / 2, top_margin + inner_h + 30),
    sprintf('<text x="%.1f" y="%.1f" font-size="10" font-weight="600" fill="#64748B" text-anchor="middle" transform="rotate(-90 %.1f %.1f)">Certainty Margin (P_max - P_2nd)</text>',
            left_margin - 32, top_margin + inner_h / 2, left_margin - 32, top_margin + inner_h / 2)
  )

  # Plot Points
  for (i in seq_len(N)) {
    ent <- df$Normalized_Entropy[i]
    mar <- if ("Certainty_Margin" %in% names(df)) df$Certainty_Margin[i] else df$Margin[i]
    if (is.null(ent) || is.null(mar) || is.na(ent) || is.na(mar)) next

    cx <- left_margin + ent * inner_w
    cy <- top_margin + (1 - mar) * inner_h

    resp_id <- if ("Respondent" %in% names(df)) df$Respondent[i] else i
    cert_lvl <- df$Certainty_Level[i] %||% "Unknown"

    pt_col <- if (cert_lvl == "High Certainty") "#059669"
              else if (cert_lvl == "Moderate Certainty") "#F59E0B"
              else "#DC2626"

    svg <- c(svg,
      sprintf('<circle cx="%.1f" cy="%.1f" r="3.5" fill="%s" opacity="0.7"><title>Examinee #%s | H=%.3f, Margin=%.3f (%s)</title></circle>',
              cx, cy, pt_col, as.character(resp_id), ent, mar, cert_lvl)
    )
  }

  svg <- c(svg, '</svg>')
  paste(svg, collapse = "\n")
}
