# =====================================================================
# PCDS Stage 1 benchmark: PCDS native EM engine vs. CDM package
# (Robitzsch, Kiefer, George, & Uenlue; CDM v8.x)
#
# Usage:  Rscript benchmark_pcds_vs_cdm.R <PCDS-folder> <out-dir> [original|patched] [CDM|GDINA]
#   e.g.  Rscript benchmark_pcds_vs_cdm.R ../PCDS out_gdina patched GDINA
# Column names say "CDM" for the reference fit whichever reference package is used.
#
# For each dataset x model it fits:
#   (a) CDM, strict convergence (reference)
#   (b) PCDS native EM, estimator = "mle", app default convergence
#   (c) PCDS native EM, estimator = "mle", strict convergence
#   (d) PCDS native EM, estimator = "regularized" (the app default)
# and compares log-likelihood, item response probabilities P(X=1|alpha),
# class probabilities, and MAP classifications.
# =====================================================================

suppressMessages(library(CDM))

# ---------------------------------------------------------------------
# PENGATURAN -- ubah bagian ini bila skrip dijalankan dari RStudio (tombol Source).
# Bila dijalankan dari terminal dengan argumen, argumen yang dipakai.
# Gunakan garis miring "/" pada path Windows, contoh "C:/Users/Siti/Documents/PCDS".
PCDS_DIR    <- "C:/GANTI/DENGAN/FOLDER/PCDS"   # folder yang berisi subfolder R/
OUT_DIR     <- "hasil_benchmark_gdina"         # folder hasil (dibuat otomatis)
VARIANT_SET <- "patched"                       # "patched" atau "original"
REFERENCE   <- "GDINA"                         # "GDINA" atau "CDM"
# ---------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
pcds_dir    <- if (length(args) >= 1) args[1] else PCDS_DIR
out_dir     <- if (length(args) >= 2) args[2] else OUT_DIR
variant_set <- if (length(args) >= 3) args[3] else VARIANT_SET
reference   <- if (length(args) >= 4) args[4] else REFERENCE
only_data   <- if (length(args) >= 5) strsplit(args[5], ",")[[1]] else NULL   # optional dataset filter

engine_file <- file.path(pcds_dir, "R", "engine_cdm.R")
if (!file.exists(engine_file)) {
  stop("File tidak ditemukan: ", normalizePath(engine_file, mustWork = FALSE),
       "\nIsi PCDS_DIR dengan folder PCDS yang berisi subfolder 'R' (lihat bagian PENGATURAN).")
}
n_patch <- sum(grepl("[PATCH]", readLines(engine_file, warn = FALSE), fixed = TRUE))
if (variant_set == "patched" && n_patch == 0) {
  stop("engine_cdm.R di ", normalizePath(engine_file), " masih VERSI LAMA (tidak ada penanda [PATCH]).\n",
       "Salin engine_cdm.R dari folder patch/ ke folder R/ tersebut, lalu jalankan lagi.")
}
message("engine_cdm.R: ", normalizePath(engine_file), " (", n_patch, " penanda [PATCH])")
if (reference == "GDINA" && !requireNamespace("GDINA", quietly = TRUE)) {
  stop("Paket GDINA belum terpasang. Jalankan: install.packages('GDINA')")
}
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x
source(engine_file)
# The GDINA adapter in engine_cdm.R also needs helper functions from R/helpers.R
# (pcds_scalar, pcds_normalize_person_matrix). Load only the function definitions,
# so no Shiny/DT code from that file runs here.
helpers_file <- file.path(pcds_dir, "R", "helpers.R")
if (file.exists(helpers_file)) {
  for (e in parse(helpers_file)) {
    if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.call(e[[3]]) &&
        identical(e[[3]][[1]], as.name("function"))) eval(e, envir = globalenv())
  }
}

MODELS <- c("DINA", "DINO", "G-DINA", "A-CDM", "LLM", "LCDM")

# ---------------------------------------------------------------------
# Datasets
# ---------------------------------------------------------------------
pat_key <- function(m) apply(m, 1, paste, collapse = "")

simulate_cdm <- function(N, Q, model, seed) {
  set.seed(seed)
  K <- ncol(Q); J <- nrow(Q)
  # correlated attributes via thresholded multivariate normal
  Sigma <- matrix(0.5, K, K); diag(Sigma) <- 1
  Z <- MASS::mvrnorm(N, rep(0, K), Sigma)
  A <- (Z > matrix(qnorm(seq(0.35, 0.65, length.out = K)), N, K, byrow = TRUE)) * 1
  P <- matrix(0, N, J)
  for (j in seq_len(J)) {
    k <- which(Q[j, ] == 1); a <- A[, k, drop = FALSE]; Kj <- length(k)
    p <- switch(model,
      "DINA" = 0.15 + 0.70 * (rowSums(a) == Kj),
      "DINO" = 0.15 + 0.70 * (rowSums(a) > 0),
      "A-CDM" = 0.15 + rowSums(a) * (0.70 / Kj),
      "LLM" = plogis(-2 + rowSums(a) * (4 / Kj)),
      "G-DINA" = { # saturated: additive part + positive interaction
        0.15 + rowSums(a) * (0.45 / Kj) + 0.25 * (rowSums(a) == Kj) },
      "LCDM" = plogis(-2 + rowSums(a) * (2.5 / Kj) + 1.5 * (rowSums(a) == Kj) * (Kj > 1))
    )
    P[, j] <- p
  }
  X <- (matrix(runif(N * J), N, J) < P) * 1
  colnames(X) <- paste0("I", seq_len(J))
  X
}

Q_sim <- rbind(diag(4), diag(4),
               c(1,1,0,0), c(0,1,1,0), c(0,0,1,1), c(1,0,0,1), c(1,0,1,0), c(0,1,0,1),
               c(1,1,1,0), c(0,1,1,1), c(1,0,1,1), c(1,1,0,1))
colnames(Q_sim) <- paste0("A", 1:4)

data(data.ecpe, package = "CDM")
data(fraction.subtraction.data, package = "CDM")
data(fraction.subtraction.qmatrix, package = "CDM")

datasets <- list(
  ECPE = list(X = as.matrix(data.ecpe$data[, -1]), Q = as.matrix(data.ecpe$q.matrix),
              desc = "ECPE (Templin & Hoffman, 2013), N=2922, J=28, K=3"),
  FracSub = list(X = as.matrix(fraction.subtraction.data), Q = as.matrix(fraction.subtraction.qmatrix),
                 desc = "Fraction subtraction (Tatsuoka), N=536, J=20, K=8")
)
for (m in MODELS) {
  datasets[[paste0("Sim_", gsub("-", "", m))]] <- list(
    X = simulate_cdm(1000, Q_sim, m, seed = 1000 + match(m, MODELS)), Q = Q_sim,
    desc = sprintf("Simulated under %s, N=1000, J=20, K=4", m))
}

# ---------------------------------------------------------------------
# Fitting wrappers
# ---------------------------------------------------------------------
fit_cdm <- function(X, Q, model) {
  ctrl <- list(conv.crit = 1e-7, dev.crit = 1e-7, maxit = 5000, progress = FALSE)
  # gdina() switches to a log-linear *reduced* skill space by default when K >= 4;
  # PCDS always estimates the full saturated skill distribution, so force the same here.
  g <- function(...) gdina(..., reduced.skillspace = FALSE)
  f <- switch(model,
    "DINA"   = do.call(din, c(list(data = X, q.matrix = Q, rule = "DINA"), ctrl)),
    "DINO"   = do.call(din, c(list(data = X, q.matrix = Q, rule = "DINO"), ctrl)),
    "G-DINA" = do.call(g, c(list(data = X, q.matrix = Q, rule = "GDINA", linkfct = "identity"), ctrl)),
    "A-CDM"  = do.call(g, c(list(data = X, q.matrix = Q, rule = "ACDM", linkfct = "identity"), ctrl)),
    "LLM"    = do.call(g, c(list(data = X, q.matrix = Q, rule = "ACDM", linkfct = "logit"), ctrl)),
    "LCDM"   = do.call(g, c(list(data = X, q.matrix = Q, rule = "GDINA", linkfct = "logit"), ctrl))
  )
  ir <- IRT.irfprob(f)
  theta <- attr(ir, "theta")
  P <- t(ir[, 2, ])                         # L x J
  post <- IRT.posterior(f)
  list(loglik = as.numeric(logLik(f)), npar = attr(logLik(f), "df"),
       P = P, keys = pat_key(theta), prior = attr(ir, "prob.theta"),
       map_keys = pat_key(theta)[max.col(post, ties.method = "first")],
       iter = f$iter %||% NA)
}

# Reference fit through the GDINA package (Ma & de la Torre, 2020), via PCDS's own GDINA adapter,
# which returns the same standardized object as the native engine.
fit_gdina_ref <- function(X, Q, model) {
  f <- withCallingHandlers(
    pcds_fit_cdm(X, Q, model = model, engine = "GDINA", max_iter = 5000, tol = 1e-7),
    warning = function(w) { message("  [GDINA warning] ", conditionMessage(w)); invokeRestart("muffleWarning") })
  # PCDS falls back to its native engine if GDINA fails; that would make the comparison meaningless
  if (!identical(f$engine, "GDINA::GDINA")) stop("GDINA fit failed; PCDS fell back to engine '", f$engine, "'")
  if (!is.finite(f$logLik)) stop("GDINA log-likelihood could not be extracted")
  list(loglik = f$logLik, npar = f$npar, P = f$P_matrix, keys = pat_key(f$patterns),
       prior = f$class_probabilities, map_keys = pat_key(f$map), iter = f$n_iter)
}

fit_pcds <- function(X, Q, model, estimator, strict) {
  if (is.na(strict)) {  # use the engine's own defaults (patched engine)
    f <- pcds_fit_cdm(X, Q, model = model, engine = "native")
    return(list(loglik = f$logLik, npar = f$npar, P = f$P_matrix, keys = pat_key(f$patterns),
                prior = f$class_probabilities, map_keys = pat_key(f$map),
                iter = f$n_iter, converged = f$converged, ll_hist = f$logLik_history))
  }
  tol <- if (strict) 1e-8 else 1e-4
  crit <- if (strict) "param_change" else "both"
  maxit <- if (strict) 5000 else 300
  f <- pcds_fit_cdm(X, Q, model = model, engine = "native", estimator = estimator,
                    conv_crit = crit, tol = tol, max_iter = maxit)
  list(loglik = f$logLik, npar = f$npar, P = f$P_matrix, keys = pat_key(f$patterns),
       prior = f$class_probabilities, map_keys = pat_key(f$map),
       iter = f$n_iter, converged = f$converged,
       ll_hist = f$logLik_history)
}

compare <- function(ref, fit) {
  idx <- match(ref$keys, fit$keys)
  dP <- abs(ref$P - fit$P[idx, , drop = FALSE])
  # weight item-probability differences by reference class probability
  # (differences in empty classes are not identified and are less meaningful)
  w <- ref$prior
  wdP <- sqrt(colSums(w * (ref$P - fit$P[idx, , drop = FALSE])^2))
  ll_dec <- if (!is.null(fit$ll_hist) && length(fit$ll_hist) > 1) sum(diff(fit$ll_hist) < -1e-6) else NA
  list(dLL = fit$loglik - ref$loglik,
       max_dP = max(dP), max_wdP = max(wdP),
       max_dprior = max(abs(ref$prior - fit$prior[idx])),
       map_agree = mean(ref$map_keys == fit$map_keys),
       npar_match = isTRUE(all.equal(ref$npar, fit$npar)),
       ll_decreases = ll_dec)
}

# ---------------------------------------------------------------------
# Run
# ---------------------------------------------------------------------
rows <- list()
for (dn in if (is.null(only_data)) names(datasets) else intersect(names(datasets), only_data)) {
  d <- datasets[[dn]]
  for (m in MODELS) {
    if (dn == "FracSub" && m %in% c("G-DINA", "LCDM", "A-CDM", "LLM")) {
      # K=8 -> 256 classes; still feasible, run all
    }
    t0 <- proc.time()[3]
    ref <- tryCatch(if (reference == "GDINA") fit_gdina_ref(d$X, d$Q, m) else fit_cdm(d$X, d$Q, m),
                    error = function(e) e)
    t_ref <- proc.time()[3] - t0
    if (inherits(ref, "error")) { message(dn, " ", m, " CDM error: ", conditionMessage(ref)); next }

    variants <- if (variant_set == "patched") {
      list(PCDS_patched_default = list(est = "mle", strict = NA))
    } else list(
      PCDS_mle_default = list(est = "mle", strict = FALSE),
      PCDS_mle_strict  = list(est = "mle", strict = TRUE),
      PCDS_regularized_default = list(est = "regularized", strict = FALSE)
    )
    for (vn in names(variants)) {
      v <- variants[[vn]]
      t0 <- proc.time()[3]
      ft <- tryCatch(fit_pcds(d$X, d$Q, m, v$est, v$strict), error = function(e) e)
      t_fit <- proc.time()[3] - t0
      if (inherits(ft, "error")) {
        rows[[length(rows) + 1]] <- data.frame(dataset = dn, model = m, variant = vn,
          error = conditionMessage(ft), stringsAsFactors = FALSE)
        next
      }
      cmp <- compare(ref, ft)
      rows[[length(rows) + 1]] <- data.frame(
        dataset = dn, model = m, variant = vn,
        LL_CDM = round(ref$loglik, 3), LL_PCDS = round(ft$loglik, 3),
        dLL = round(cmp$dLL, 4),
        npar_CDM = ref$npar, npar_PCDS = ft$npar, npar_match = cmp$npar_match,
        max_abs_dP = round(cmp$max_dP, 4), max_wRMS_dP = round(cmp$max_wdP, 4),
        max_abs_dClassProb = round(cmp$max_dprior, 4),
        MAP_agreement = round(cmp$map_agree, 4),
        PCDS_iter = ft$iter, PCDS_converged = ft$converged,
        LL_decreases = cmp$ll_decreases,
        sec_CDM = round(t_ref, 1), sec_PCDS = round(t_fit, 1),
        error = NA_character_, stringsAsFactors = FALSE)
      message(sprintf("%-10s %-7s %-25s dLL=%9.3f  maxdP=%.3f  MAP=%.3f  iter=%s conv=%s",
                      dn, m, vn, cmp$dLL, cmp$max_dP, cmp$map_agree, ft$iter, ft$converged))
    }
  }
}

all_cols <- unique(unlist(lapply(rows, names)))
res <- do.call(rbind, lapply(rows, function(r) { r[setdiff(all_cols, names(r))] <- NA; r[all_cols] }))
write.csv(res, file.path(out_dir, "benchmark_pcds_vs_cdm.csv"), row.names = FALSE)
writeLines(vapply(names(datasets), function(n) paste(n, ":", datasets[[n]]$desc), ""),
           file.path(out_dir, "datasets.txt"))
writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
message("Done. Results: ", file.path(out_dir, "benchmark_pcds_vs_cdm.csv"))
