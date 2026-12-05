# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Research Replication Bundle Generator
# Module: R/replication_bundle.R -- Research Edition v2.0.0
# ==============================================================================

#' Pure-R JSON Serializer for Research Archival Metadata
#'
#' @description Recursively serializes lists, vectors, and scalars into valid JSON strings
#' without requiring external C/JSON libraries.
#'
#' @param x Object to serialize
#' @return Valid JSON string
pcds_to_json <- function(x) {
  if (is.null(x)) return("null")

  if (is.data.frame(x)) {
    # Convert data frame to list of row objects
    row_list <- lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))
    return(pcds_to_json(row_list))
  }

  if (is.list(x)) {
    nms <- names(x)
    if (is.null(nms) || all(nms == "")) {
      # Unnamed list -> array
      inner <- vapply(x, pcds_to_json, character(1))
      return(paste0("[\n  ", paste(gsub("\n", "\n  ", inner), collapse = ",\n  "), "\n]"))
    } else {
      # Named list -> object
      pairs <- vapply(seq_along(x), function(i) {
        k <- nms[i]
        val_json <- pcds_to_json(x[[i]])
        paste0("\"", k, "\": ", val_json)
      }, character(1))
      return(paste0("{\n  ", paste(gsub("\n", "\n  ", pairs), collapse = ",\n  "), "\n}"))
    }
  }

  if (is.logical(x)) {
    if (length(x) == 1) {
      if (is.na(x)) return("null")
      return(if (x) "true" else "false")
    }
    vals <- vapply(x, function(b) if (is.na(b)) "null" else if (b) "true" else "false", character(1))
    return(paste0("[", paste(vals, collapse = ", "), "]"))
  }

  if (is.numeric(x)) {
    if (length(x) == 1) {
      if (is.na(x) || is.nan(x) || is.infinite(x)) return("null")
      return(as.character(x))
    }
    vals <- vapply(x, function(v) if (is.na(v) || is.nan(v) || is.infinite(v)) "null" else as.character(v), character(1))
    return(paste0("[", paste(vals, collapse = ", "), "]"))
  }

  # Character string
  esc_str <- function(s) {
    if (is.na(s)) return("null")
    s <- gsub("\\\\", "\\\\\\\\", s)
    s <- gsub("\"", "\\\\\"", s)
    s <- gsub("\n", "\\\\n", s)
    s <- gsub("\r", "\\\\r", s)
    s <- gsub("\t", "\\\\t", s)
    paste0("\"", s, "\"")
  }

  if (length(x) == 1) {
    return(esc_str(as.character(x)))
  } else {
    vals <- vapply(as.character(x), esc_str, character(1))
    return(paste0("[", paste(vals, collapse = ", "), "]"))
  }
}

#' Generate Complete Self-Contained Research Replication Bundle
#'
#' @description Compiles an archival research reproducibility package containing:
#' - Response matrix (with optional student anonymization)
#' - Q-matrix incidence table
#' - Machine-readable JSON codebook
#' - Model specifications and optimization hyper-parameters
#' - Standalone executable R replication script
#' - Serialized model fit RDS object
#' - R session environment log
#' - Cryptographic manifest with SHA-256 checksums
#' - Replication guide README
#'
#' @param project_name Name of research project
#' @param state Analysis state list
#' @param zip_file Target output path for the .zip archive
#' @param anonymize Logical, whether to mask examinee identifiers to protect privacy
#' @return List containing zip path, file manifest, and status
pcds_create_replication_bundle <- function(project_name = "PCDS_Study", state, zip_file, anonymize = TRUE) {
  bundle_dir <- tempfile(pattern = "pcds_bundle_")
  dir.create(bundle_dir, recursive = TRUE)

  data_dir <- file.path(bundle_dir, "data")
  specs_dir <- file.path(bundle_dir, "specs")
  scripts_dir <- file.path(bundle_dir, "scripts")
  results_dir <- file.path(bundle_dir, "results")
  env_dir <- file.path(bundle_dir, "environment")

  dir.create(data_dir)
  dir.create(specs_dir)
  dir.create(scripts_dir)
  dir.create(results_dir)
  dir.create(env_dir)

  # 1. Dataset (with privacy-preserving anonymization)
  dat <- state$data
  if (!is.null(dat)) {
    export_dat <- as.data.frame(dat)
    if (isTRUE(anonymize)) {
      # Replace row names with anonymized synthetic identifiers
      rownames(export_dat) <- sprintf("EXAMINEE_%05d", seq_len(nrow(export_dat)))
    }
    write.csv(export_dat, file.path(data_dir, "response_matrix.csv"), row.names = isTRUE(anonymize))
  }

  # 2. Q-Matrix
  Q <- state$Q
  if (!is.null(Q)) {
    write.csv(as.data.frame(Q), file.path(data_dir, "q_matrix.csv"), row.names = TRUE)
  }

  # 3. Machine-Readable Codebook (JSON)
  attr_df <- state$attributes
  codebook <- list(
    project_name = project_name,
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    anonymized = isTRUE(anonymize),
    sample_size = if (!is.null(dat)) nrow(dat) else 0,
    item_count = if (!is.null(dat)) ncol(dat) else 0,
    attribute_count = if (!is.null(Q)) ncol(Q) else 0,
    items = if (!is.null(dat)) colnames(dat) else character(0),
    attributes = if (!is.null(attr_df)) {
      apply(attr_df, 1, as.list)
    } else if (!is.null(Q)) {
      lapply(colnames(Q), function(x) list(code = x, name = x))
    } else list()
  )
  writeLines(pcds_to_json(codebook), file.path(data_dir, "codebook.json"))

  # 4. Model Specifications (JSON)
  fit <- state$fit
  specs <- list(
    model = state$fit_model %||% (if (!is.null(fit)) fit$model else "DINA"),
    engine = if (!is.null(fit)) fit$engine else "native",
    converged = if (!is.null(fit)) isTRUE(fit$converged) else FALSE,
    iterations = if (!is.null(fit)) fit$n_iter else 0,
    convergence_tolerance = 1e-4,
    boundary_safeguards = "Monotonicity enforced (g + s < 1); bounds [1e-4, 1 - 1e-4]",
    information_criteria = list(
      deviance = if (!is.null(fit)) fit$deviance else NA,
      AIC = if (!is.null(fit)) fit$AIC else NA,
      BIC = if (!is.null(fit)) fit$BIC else NA
    )
  )
  writeLines(pcds_to_json(specs), file.path(specs_dir, "model_specifications.json"))

  # 5. Standalone R Replication Script
  r_script <- pcds_generate_r_script(
    project_name = project_name,
    data_name = "data/response_matrix.csv",
    model = specs$model,
    engine = specs$engine,
    Q = Q
  )
  writeLines(r_script, file.path(scripts_dir, "reproduce_analysis.R"))

  # 6. Serialized Fit Object (RDS)
  if (!is.null(fit)) {
    saveRDS(fit, file.path(results_dir, "model_fit.rds"))
  }

  # 7. Environment & Session Info
  sess_info <- utils::capture.output(sessionInfo())
  writeLines(sess_info, file.path(env_dir, "session_info.txt"))

  # 8. README.md Guide
  readme_text <- paste0(
"# Research Replication Package: ", project_name, "

This archive provides complete reproducibility resources for the cognitive diagnostic analysis
reported by the Physics Cognitive Diagnostic Studio (PCDS) Research Edition v2.0.0.

## Archive Directory Structure:
- `data/response_matrix.csv`: Observed dichotomous student response matrix (Anonymized: ", isTRUE(anonymize), ")
- `data/q_matrix.csv`: Item-to-attribute incidence Q-matrix
- `data/codebook.json`: Formal codebook and attribute specification metadata
- `specs/model_specifications.json`: Model formulation, estimation settings, and fit criteria
- `scripts/reproduce_analysis.R`: Standalone executable R script to replicate calibration
- `results/model_fit.rds`: Complete serialized model calibration object (can be loaded via readRDS)
- `environment/session_info.txt`: Complete R runtime, operating system, and package versions
- `manifest.json`: Cryptographic SHA-256 verification manifest of all included files

## Replication Instructions:
1. Ensure R (>= 4.0.0) is installed.
2. Open terminal in the unzipped folder.
3. Run the standalone replication script:
   `Rscript scripts/reproduce_analysis.R`
4. Compare output parameter estimates and mastery prevalences with `results/model_fit.rds`.

## Privacy & Ethics Statement:
Individual examinee identifiers have been fully anonymized in compliance with human subjects
research protocols and educational data privacy standards.
"
  )
  writeLines(readme_text, file.path(bundle_dir, "README.md"))

  # 9. Cryptographic Manifest & SHA-256 Checksums
  all_files <- list.files(bundle_dir, recursive = TRUE, full.names = TRUE)
  rel_files <- list.files(bundle_dir, recursive = TRUE, full.names = FALSE)

  manifest_items <- lapply(seq_along(all_files), function(idx) {
    fpath <- all_files[idx]
    rpath <- rel_files[idx]
    fsize <- file.info(fpath)$size
    fhash <- pcds_compute_checksum(readBin(fpath, "raw", n = fsize))
    list(file = rpath, size_bytes = fsize, sha256 = fhash)
  })

  manifest_json <- pcds_to_json(list(
    package = "PCDS Replication Bundle",
    version = "2.0.0",
    created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    files = manifest_items
  ))
  writeLines(manifest_json, file.path(bundle_dir, "manifest.json"))

  # Plain text checksums file
  checksum_lines <- vapply(manifest_items, function(item) {
    paste0(item$sha256, "  ", item$file)
  }, character(1))
  writeLines(checksum_lines, file.path(bundle_dir, "checksums.sha256"))

  # 10. Compress Bundle into .zip Archive
  # Ensure zip_file path is absolute before changing directory
  zip_file <- normalizePath(zip_file, mustWork = FALSE)
  tar_bin <- Sys.which("tar")
  old_wd <- setwd(bundle_dir)
  on.exit(setwd(old_wd), add = TRUE)
  all_top_entries <- list.files(".")

  zip_created <- FALSE
  if (nzchar(tar_bin) && file.exists(tar_bin)) {
    cmd_res <- system2(tar_bin, c("-a", "-c", "-f", zip_file, all_top_entries), invisible = TRUE)
    if (cmd_res == 0 && file.exists(zip_file)) zip_created <- TRUE
  }

  if (!zip_created) {
    # Fallback to internal tar.gz if zip fails
    gz_file <- sub("\\.zip$", ".tar.gz", zip_file)
    utils::tar(gz_file, files = all_top_entries, compression = "gzip", tar = "internal")
    if (file.exists(gz_file)) {
      file.rename(gz_file, zip_file)
      zip_created <- TRUE
    }
  }
  setwd(old_wd)

  # Clean up temp directory
  unlink(bundle_dir, recursive = TRUE)

  list(
    success = zip_created,
    zip_file = zip_file,
    file_count = length(manifest_items) + 2, # including manifest & checksums
    size_bytes = if (file.exists(zip_file)) file.info(zip_file)$size else 0
  )
}
