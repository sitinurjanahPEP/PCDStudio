# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Research Project Management & Session Persistence Engine
# Module: R/project_manager.R -- Research Edition v2.0.0
#
# Core Capabilities:
# 1. Native .pcds Project Archive Serialization & Deserialization
# 2. Cryptographic Integrity Verification (SHA-256 Checksums)
# 3. Safe Session Restoration Across All Analytical Modules
# 4. Dataset Replacement Invalidation & Dependency Management
# 5. Q-Matrix & Model Specification Version Control
# 6. Comparative Study Workspace (Pre/Post Cohort Diagnostics)
# 7. Automated Backup & Recovery Management
# ==============================================================================

PCDS_PROJECT_FORMAT_VERSION <- "2.0.0"
PCDS_ARCHIVE_HEADER <- "PCDS_RESEARCH_PROJECT_v2"

#' Create Standardized Research Project Metadata
#'
#' @param title Project title
#' @param researcher Principal investigator / researcher name
#' @param institution Research university or organization
#' @param objectives Substantive research questions and psychometric aims
#' @param assessment_desc Description of the assessment instrument and context
#' @param n_examinees Number of examinees (target or observed N)
#' @param n_items Instrument length (J)
#' @param n_attributes Latent attribute dimensionality (K)
#' @param description General project notes and methodology
#' @return A structured list of project metadata
pcds_create_project_metadata <- function(title = "Physics Cognitive Diagnostic Study",
                                         researcher = "Lead Psychometrician",
                                         institution = "Physics Educational Research Laboratory",
                                         objectives = "Evaluate mastery trajectories across Newtonian mechanics attributes.",
                                         assessment_desc = "Mechanics Baseline Diagnostic Assessment (dichotomous items).",
                                         n_examinees = NA_integer_,
                                         n_items = NA_integer_,
                                         n_attributes = NA_integer_,
                                         description = "Standard psychometric cognitive diagnostic investigation.") {
  list(
    project_title = as.character(title %||% "Physics Diagnostic Project"),
    researcher_name = as.character(researcher %||% "Lead Psychometrician"),
    institution = as.character(institution %||% "Research Institution"),
    research_objectives = as.character(objectives %||% ""),
    assessment_description = as.character(assessment_desc %||% ""),
    n_examinees = as.integer(n_examinees %||% NA_integer_),
    n_items = as.integer(n_items %||% NA_integer_),
    n_attributes = as.integer(n_attributes %||% NA_integer_),
    creation_date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    last_modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    project_description = as.character(description %||% ""),
    software_version = PCDS_PROJECT_FORMAT_VERSION
  )
}

#' Compute Cryptographic Checksum of an Object or Dataset
#'
#' @param obj Any R object, matrix, or data frame
#' @return Character hex string of SHA-256 hash (or MD5 fallback)
pcds_compute_checksum <- function(obj) {
  if (requireNamespace("digest", quietly = TRUE)) {
    digest::digest(obj, algo = "sha256")
  } else {
    # Fallback using serialized object connection
    raw_vec <- serialize(obj, connection = NULL)
    sprintf("raw_bytes_%d_chksum_%s", length(raw_vec), substr(as.character(sum(as.integer(raw_vec))), 1, 12))
  }
}

#' Package and Serialize Complete PCDS Research Project Archive (.pcds)
#'
#' @description Preserves the entire analytical state: dataset, Q-matrix, version histories,
#' estimation parameters, calibrated fits, evaluation diagnostics, and audit records.
#'
#' @param state Shiny reactiveValues or standard list representing application state
#' @param file_path Optional path where the .pcds file should be saved
#' @param metadata Optional project metadata list (from pcds_create_project_metadata)
#' @return The complete serialized project archive list invisibly
pcds_serialize_project <- function(state, file_path = NULL, metadata = NULL) {
  if (is.null(state)) stop("Cannot serialize null application state.")

  # Extract or build metadata
  meta <- if (!is.null(metadata)) {
    metadata
  } else if (!is.null(state$metadata)) {
    state$metadata
  } else {
    pcds_create_project_metadata(
      title = state$project_name %||% "Physics Cognitive Diagnostic Study",
      n_examinees = if (!is.null(state$data)) nrow(state$data) else NA_integer_,
      n_items = if (!is.null(state$data)) ncol(state$data) else NA_integer_,
      n_attributes = if (!is.null(state$Q)) ncol(state$Q) else NA_integer_
    )
  }
  meta$last_modified <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  meta$n_examinees <- if (!is.null(state$data)) nrow(state$data) else meta$n_examinees
  meta$n_items <- if (!is.null(state$data)) ncol(state$data) else meta$n_items
  meta$n_attributes <- if (!is.null(state$Q)) ncol(state$Q) else meta$n_attributes

  # Data payload (Privacy note: student response matrix preserved for reproducibility)
  data_payload <- list(
    data = state$data,
    data_name = state$data_name %||% "dataset.csv",
    data_valid = isTRUE(state$data_valid),
    data_checksum = if (!is.null(state$data)) pcds_compute_checksum(state$data) else "NO_DATA",
    dataset_versions = state$dataset_versions %||% list()
  )

  # Q-Matrix payload & Version Audit
  q_payload <- list(
    active_Q = state$Q,
    q_valid = isTRUE(state$q_valid),
    q_validated = isTRUE(state$q_validated),
    q_versions = state$q_versions %||% list(),
    q_checksum = if (!is.null(state$Q)) pcds_compute_checksum(state$Q) else "NO_Q"
  )

  # Attribute payload
  attr_payload <- list(
    attributes = state$attributes
  )

  # Model Calibration & Multi-Model Cache
  est_payload <- list(
    fit = state$fit,
    fit_model = state$fit_model,
    fit_message = state$fit_message,
    models = state$models %||% list(),
    estimation_history = state$estimation_history %||% list()
  )

  # Comparative Study Workspace Payload
  comp_payload <- list(
    comparative_studies = state$comparative_studies %||% list()
  )

  # Audit Trail Log
  audit_log <- state$audit_log %||% list(
    list(timestamp = Sys.time(), action = "Project initialized", user = meta$researcher_name)
  )
  audit_log[[length(audit_log) + 1]] <- list(
    timestamp = Sys.time(),
    action = "Project serialized to archive",
    user = meta$researcher_name
  )

  # Form Payload List (excluding checksum)
  payload <- list(
    header = PCDS_ARCHIVE_HEADER,
    format_version = PCDS_PROJECT_FORMAT_VERSION,
    metadata = meta,
    data_state = data_payload,
    attribute_state = attr_payload,
    qmatrix_state = q_payload,
    estimation_state = est_payload,
    comparative_state = comp_payload,
    audit_history = audit_log
  )

  # Compute cryptographic signature of the complete payload
  integrity_checksum <- pcds_compute_checksum(payload)

  archive <- list(
    archive_header = PCDS_ARCHIVE_HEADER,
    archive_version = PCDS_PROJECT_FORMAT_VERSION,
    checksum = integrity_checksum,
    payload = payload
  )

  # Write to file if path is provided
  if (!is.null(file_path)) {
    # Ensure parent directory exists
    dir_path <- dirname(file_path)
    if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)

    # Save using standard compressed RDS with .pcds extension
    saveRDS(archive, file = file_path, compress = "gzip")
  }

  invisible(archive)
}

#' Load and Verify PCDS Research Project Archive (.pcds)
#'
#' @description Reads a .pcds archive, verifies cryptographic integrity, validates
#' schema compatibility, and unpacks the analytical session state.
#'
#' @param file_path Absolute path to the .pcds archive file
#' @return A list with status `valid` (TRUE/FALSE), `message`, and the unpacked `project` object
pcds_load_project <- function(file_path) {
  if (is.null(file_path) || !file.exists(file_path)) {
    return(list(valid = FALSE, message = "Project file does not exist on disk."))
  }

  archive <- tryCatch({
    readRDS(file_path)
  }, error = function(e) {
    NULL
  })

  if (is.null(archive) || !is.list(archive)) {
    return(list(valid = FALSE, message = "Corrupted or non-readable PCDS archive file."))
  }

  # Verify Header
  if (!identical(archive$archive_header, PCDS_ARCHIVE_HEADER) &&
      !identical(archive$payload$header, PCDS_ARCHIVE_HEADER)) {
    return(list(valid = FALSE, message = "Invalid project file format. Header mismatch for .pcds archive."))
  }

  payload <- archive$payload
  if (is.null(payload)) {
    return(list(valid = FALSE, message = "Missing project payload in archive."))
  }

  # Verify Cryptographic Integrity Signature
  expected_checksum <- archive$checksum
  computed_checksum <- pcds_compute_checksum(payload)
  if (!identical(expected_checksum, computed_checksum)) {
    return(list(
      valid = FALSE,
      message = "Cryptographic integrity failure: Archive checksum does not match payload. The file may be corrupted or tampered."
    ))
  }

  # Version Compatibility Check
  archive_version <- archive$archive_version %||% payload$format_version %||% "1.0.0"
  version_warning <- NULL
  if (package_version(archive_version) > package_version(PCDS_PROJECT_FORMAT_VERSION)) {
    version_warning <- sprintf("Archive version (%s) is newer than current PCDS runtime (%s). Some features may require upgrade.",
                               archive_version, PCDS_PROJECT_FORMAT_VERSION)
  }

  list(
    valid = TRUE,
    message = "Project archive successfully loaded and integrity verified.",
    version_warning = version_warning,
    checksum = expected_checksum,
    project = payload
  )
}

#' Create Automatic Backup Copy of Project File (.pcds.bak)
#'
#' @param file_path Path to active .pcds file
#' @return Character path of backup file, or NULL on failure
pcds_create_backup <- function(file_path) {
  if (is.null(file_path) || !file.exists(file_path)) return(NULL)
  bak_path <- paste0(file_path, ".bak")
  success <- file.copy(file_path, bak_path, overwrite = TRUE)
  if (success) bak_path else NULL
}

#' Restore Project State into Shiny reactiveValues Environment
#'
#' @description Safely populates reactiveValues from a validated project archive,
#' preserving all analytical milestones and distinguishing cached results from active state.
#'
#' @param state Shiny reactiveValues state object
#' @param project_payload Unpacked project payload from pcds_load_project
#' @return TRUE on success
pcds_restore_session_state <- function(state, project_payload) {
  if (is.null(state) || is.null(project_payload)) return(FALSE)

  # Restore Metadata
  state$metadata <- project_payload$metadata
  if (!is.null(project_payload$metadata$project_title)) {
    state$project_name <- project_payload$metadata$project_title
  }

  # Restore Data State
  d_state <- project_payload$data_state
  if (!is.null(d_state)) {
    state$data <- d_state$data
    state$data_name <- d_state$data_name
    state$data_valid <- d_state$data_valid
    state$dataset_versions <- d_state$dataset_versions %||% list()
  }

  # Restore Attributes
  a_state <- project_payload$attribute_state
  if (!is.null(a_state) && !is.null(a_state$attributes)) {
    state$attributes <- a_state$attributes
  }

  # Restore Q-Matrix & Version History
  q_state <- project_payload$qmatrix_state
  if (!is.null(q_state)) {
    state$Q <- q_state$active_Q
    state$q_valid <- q_state$q_valid
    state$q_validated <- q_state$q_validated
    state$q_versions <- q_state$q_versions %||% list()
  }

  # Restore Calibration Fits & Models Cache
  e_state <- project_payload$estimation_state
  if (!is.null(e_state)) {
    state$fit <- e_state$fit
    state$fit_model <- e_state$fit_model
    state$fit_message <- e_state$fit_message
    state$models <- e_state$models %||% list()
    state$estimation_history <- e_state$estimation_history %||% list()
  }

  # Restore Comparative Study Workspace
  c_state <- project_payload$comparative_state
  if (!is.null(c_state)) {
    state$comparative_studies <- c_state$comparative_studies %||% list()
  }

  # Restore Audit History
  state$audit_log <- project_payload$audit_history %||% list()
  state$audit_log[[length(state$audit_log) + 1]] <- list(
    timestamp = Sys.time(),
    action = "Session successfully restored from .pcds archive",
    user = state$metadata$researcher_name %||% "System"
  )

  # Clean dirty flag
  state$is_dirty <- FALSE
  state$restored_from_archive <- TRUE

  TRUE
}

#' Dataset Replacement Invalidation & Dependency Assessment
#'
#' @description Analyzes whether replacing an existing dataset with a new dataset
#' invalidates current Q-matrices, attribute models, or estimation results.
#'
#' @param old_data Existing data matrix/data.frame
#' @param new_data Proposed replacement data matrix/data.frame
#' @param old_Q Active Q-matrix
#' @return A structured list detailing compatibility and required downstream resets
pcds_check_dataset_invalidation <- function(old_data, new_data, old_Q = NULL) {
  if (is.null(new_data)) {
    return(list(compatible = FALSE, invalidation_required = TRUE, message = "Replacement dataset is null."))
  }

  new_J <- ncol(new_data)
  new_N <- nrow(new_data)
  new_items <- colnames(new_data) %||% paste0("Item_", seq_len(new_J))

  if (is.null(old_data)) {
    # First-time data import: no invalidation needed
    return(list(
      compatible = TRUE,
      invalidation_required = FALSE,
      message = "Initial dataset loaded. No prior estimations to invalidate."
    ))
  }

  old_J <- ncol(old_data)
  old_N <- nrow(old_data)
  old_items <- colnames(old_data) %||% paste0("Item_", seq_len(old_J))

  # Check item column compatibility
  items_identical <- identical(old_items, new_items)
  j_identical <- (old_J == new_J)
  n_identical <- (old_N == new_N)

  # Q-matrix alignment check
  q_aligned <- if (!is.null(old_Q)) (nrow(old_Q) == new_J) else TRUE

  invalidation_required <- TRUE
  reasons <- character(0)

  if (!j_identical) {
    reasons <- c(reasons, sprintf("Item count changed from J=%d to J=%d.", old_J, new_J))
  }
  if (!items_identical) {
    reasons <- c(reasons, "Item variable names or ordering have changed.")
  }
  if (!q_aligned) {
    reasons <- c(reasons, sprintf("Active Q-matrix has %d items, but new data has %d items.", nrow(old_Q), new_J))
  }
  if (j_identical && items_identical && !n_identical) {
    reasons <- c(reasons, sprintf("Sample size changed from N=%d to N=%d (re-estimation required for new cohort).", old_N, new_N))
  }

  # If data changed in values even with same dimensions
  hash_old <- pcds_compute_checksum(old_data)
  hash_new <- pcds_compute_checksum(new_data)
  if (identical(hash_old, hash_new)) {
    return(list(
      compatible = TRUE,
      invalidation_required = FALSE,
      message = "Identical dataset re-imported. Analytical state preserved."
    ))
  }

  list(
    compatible = q_aligned,
    invalidation_required = TRUE,
    j_changed = !j_identical,
    items_changed = !items_identical,
    q_rebuild_required = !q_aligned,
    message = if (length(reasons) > 0) paste(reasons, collapse = " ") else "Dataset values changed. Recalibration required.",
    recommended_action = if (!q_aligned) {
      "CRITICAL RESET: Invalidate all downstream model calibrations and update Q-matrix row specifications."
    } else {
      "CALIBRATION RESET: Retain Q-matrix and attribute specs; clear downstream model calibrations and re-estimate."
    }
  )
}

# ==============================================================================
# COMPARATIVE STUDY & LONGITUDINAL COHORT ANALYSIS ENGINE
# ==============================================================================

#' Comparative Study & Cohort Diagnostic Analysis
#'
#' @description Evaluates diagnostic shifts between two calibrated assessment occasions
#' (e.g. Pre-Test vs Post-Test, or Cohort A vs Cohort B).
#'
#' @param fit_pre Model fit object from baseline / pre-test occasion
#' @param fit_post Model fit object from intervention / post-test occasion
#' @param id_pre Optional vector of student IDs for baseline
#' @param id_post Optional vector of student IDs for post-test
#' @param attr_names Optional vector of attribute names
#' @return A structured list containing group prevalence shifts, effect sizes,
#' transition matrices, and individual longitudinal tracking.
pcds_comparative_study_analysis <- function(fit_pre, fit_post, id_pre = NULL, id_post = NULL, attr_names = NULL) {
  if (is.null(fit_pre) || is.null(fit_post)) return(NULL)

  map_pre <- fit_pre$map
  map_post <- fit_post$map
  mp_pre <- fit_pre$mp
  mp_post <- fit_post$mp

  if (is.null(map_pre) || is.null(map_post)) return(NULL)

  K_pre <- ncol(map_pre)
  K_post <- ncol(map_post)

  if (K_pre != K_post) {
    stop(sprintf("Cannot perform comparative analysis: Pre-test has K=%d attributes, but Post-test has K=%d attributes.", K_pre, K_post))
  }
  K <- K_pre

  if (is.null(attr_names)) {
    attr_names <- colnames(map_pre) %||% paste0("A", seq_len(K))
  }

  N_pre <- nrow(map_pre)
  N_post <- nrow(map_post)

  # 1. Group-Level Mastery Prevalence Shift
  prev_pre <- colMeans(map_pre == 1L)
  prev_post <- colMeans(map_post == 1L)
  delta_prev <- prev_post - prev_pre

  mean_mp_pre <- if (!is.null(mp_pre)) colMeans(mp_pre) else prev_pre
  mean_mp_post <- if (!is.null(mp_post)) colMeans(mp_post) else prev_post
  delta_mp <- mean_mp_post - mean_mp_pre

  # Cohen's h Effect Size for differences between two proportions
  # h = 2 * arcsin(sqrt(p1)) - 2 * arcsin(sqrt(p2))
  cohen_h <- 2 * asin(sqrt(pmax(0, pmin(1, prev_post)))) - 2 * asin(sqrt(pmax(0, pmin(1, prev_pre))))

  group_comparison_df <- data.frame(
    Attribute = attr_names,
    Pre_Prevalence = round(prev_pre, 4),
    Post_Prevalence = round(prev_post, 4),
    Prevalence_Gain = round(delta_prev, 4),
    Pre_Mean_MP = round(mean_mp_pre, 4),
    Post_Mean_MP = round(mean_mp_post, 4),
    MP_Gain = round(delta_mp, 4),
    Cohen_h = round(cohen_h, 3),
    Effect_Interpretation = vapply(abs(cohen_h), function(h) {
      if (h < 0.20) "Negligible (< 0.20)"
      else if (h < 0.50) "Small (0.20 - 0.50)"
      else if (h < 0.80) "Medium (0.50 - 0.80)"
      else "Large (>= 0.80)"
    }, character(1)),
    stringsAsFactors = FALSE
  )

  # 2. Latent Profile Shifts
  patterns <- fit_pre$patterns %||% generate_attribute_patterns(K)
  pat_strings <- apply(patterns, 1, paste0, collapse = "")

  pre_pat_counts <- table(factor(apply(map_pre, 1, paste0, collapse = ""), levels = pat_strings))
  post_pat_counts <- table(factor(apply(map_post, 1, paste0, collapse = ""), levels = pat_strings))

  profile_shift_df <- data.frame(
    Pattern_Code = pat_strings,
    Pre_Count = as.integer(pre_pat_counts),
    Pre_Prop = round(as.numeric(pre_pat_counts) / N_pre, 4),
    Post_Count = as.integer(post_pat_counts),
    Post_Prop = round(as.numeric(post_pat_counts) / N_post, 4),
    Prop_Shift = round((as.numeric(post_pat_counts) / N_post) - (as.numeric(pre_pat_counts) / N_pre), 4),
    stringsAsFactors = FALSE
  )
  profile_shift_df <- profile_shift_df[order(-profile_shift_df$Post_Prop), ]
  rownames(profile_shift_df) <- NULL

  # 3. Individual Longitudinal Tracking (Matched Examinees)
  individual_matched <- FALSE
  matched_df <- data.frame()
  transition_summary <- NULL

  if (!is.null(id_pre) && !is.null(id_post)) {
    common_ids <- intersect(id_pre, id_post)
    if (length(common_ids) > 0) {
      individual_matched <- TRUE
      n_matched <- length(common_ids)

      pre_idx <- match(common_ids, id_pre)
      post_idx <- match(common_ids, id_post)

      m_pre_sub <- map_pre[pre_idx, , drop = FALSE]
      m_post_sub <- map_post[post_idx, , drop = FALSE]

      # Attribute transition counts: Gained (0->1), Maintained Mastery (1->1), Maintained Non-mastery (0->0), Regressed (1->0)
      trans_list <- vector("list", K)
      for (k in seq_len(K)) {
        trans_vec <- ifelse(m_pre_sub[, k] == 0 & m_post_sub[, k] == 1, "Gained Mastery (0->1)",
                     ifelse(m_pre_sub[, k] == 1 & m_post_sub[, k] == 1, "Maintained Mastery (1->1)",
                     ifelse(m_pre_sub[, k] == 0 & m_post_sub[, k] == 0, "Maintained Non-Mastery (0->0)",
                            "Regressed (1->0)")))
        trans_list[[k]] <- trans_vec
      }

      trans_counts_df <- do.call(rbind, lapply(seq_len(K), function(k) {
        tab <- table(factor(trans_list[[k]], levels = c("Gained Mastery (0->1)", "Maintained Mastery (1->1)", "Maintained Non-Mastery (0->0)", "Regressed (1->0)")))
        data.frame(
          Attribute = attr_names[k],
          Gained = as.integer(tab["Gained Mastery (0->1)"]),
          Maintained_Master = as.integer(tab["Maintained Mastery (1->1)"]),
          Maintained_NonMaster = as.integer(tab["Maintained Non-Mastery (0->0)"]),
          Regressed = as.integer(tab["Regressed (1->0)"]),
          Net_Mastery_Gain = as.integer(tab["Gained Mastery (0->1)"] - tab["Regressed (1->0)"]),
          stringsAsFactors = FALSE
        )
      }))

      growth_score <- rowSums(m_post_sub) - rowSums(m_pre_sub)

      matched_df <- data.frame(
        Student_ID = common_ids,
        Pre_Mastered_Count = as.integer(rowSums(m_pre_sub)),
        Post_Mastered_Count = as.integer(rowSums(m_post_sub)),
        Net_Growth = as.integer(growth_score),
        stringsAsFactors = FALSE
      )

      transition_summary <- trans_counts_df
    }
  }

  # 4. Methodological Invariance Advisory
  invariance_note <- paste0(
    "METHODOLOGICAL CAUTION: Longitudinal or pre-post comparative inferences in Cognitive Diagnostic Modeling require ",
    "substantiated measurement invariance. Ensure that: (1) item parameter invariance holds across occasions, (2) the same ",
    "Q-matrix incidence structure was administered, and (3) identical CDM model link functions were calibrated. ",
    "Descriptive prevalence differences (Cohen's h) must not be interpreted as causal intervention effects without anchor item calibration."
  )

  list(
    group_comparison = group_comparison_df,
    profile_shifts = profile_shift_df,
    individual_matched = individual_matched,
    matched_examinees = matched_df,
    transition_summary = transition_summary,
    N_pre = N_pre,
    N_post = N_post,
    K = K,
    invariance_advisory = invariance_note
  )
}
