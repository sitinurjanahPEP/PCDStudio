# ======================================================================
# Study 1: parameter recovery, classification accuracy, nested LRT and
# information-criterion model selection for the PCDS native engine.
#
# Design: generating model (DINA, A-CDM, G-DINA) x N (500, 1000, 2000)
#         x item quality (high: P0 = .10, P1 = .90; low: P0 = .25, P1 = .75)
#         K = 4 correlated attributes (rho = .5), J = 20 items, R replications.
# Each data set is fitted with DINA, A-CDM and G-DINA (native engine, defaults).
#
# Resumable: results are written per block of replications to results/study1/.
# Usage: Rscript study1_run.R [R = 100] [time budget in seconds = 520] [cores = 2]
# ======================================================================
args <- commandArgs(trailingOnly = TRUE)
R_REPS <- if (length(args) >= 1) as.integer(args[1]) else 100
BUDGET <- if (length(args) >= 2) as.numeric(args[2]) else 520
CORES  <- if (length(args) >= 3) as.integer(args[3]) else 2
BLOCK  <- 10

here <- tryCatch(dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))), error = function(e) getwd())
source(file.path(here, "sim_core.R"))
out_dir <- file.path(here, "results", "study1"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

design <- expand.grid(gen = c("DINA", "A-CDM", "G-DINA"), N = c(500, 1000, 2000),
                      quality = c("high", "low"), stringsAsFactors = FALSE)
design$cond <- seq_len(nrow(design))
Q <- make_Q4(); K <- ncol(Q)
pats <- PCDStudio:::generate_attribute_patterns(K)
pi_true_file <- file.path(out_dir, "true_class_probs.rds")
if (!file.exists(pi_true_file)) { set.seed(99); saveRDS(true_class_probs(K, pats), pi_true_file) }
pi_true <- readRDS(pi_true_file)

one_rep <- function(cond, rep) {
  dz <- design[cond, ]
  p0 <- if (dz$quality == "high") 0.10 else 0.25
  p1 <- if (dz$quality == "high") 0.90 else 0.75
  set.seed(100000 * cond + rep)
  d <- sim_data(dz$N, Q, dz$gen, p0, p1)
  P_true <- true_P(Q, pats, dz$gen, p0, p1)
  fits <- list()
  t0 <- proc.time()[3]
  for (m in c("DINA", "A-CDM", "G-DINA")) {
    tm <- proc.time()[3]
    fits[[m]] <- tryCatch(pcds_fit_cdm(d$X, Q, model = m, engine = "native"), error = function(e) NULL)
    attr(fits[[m]], "sec") <- proc.time()[3] - tm
  }
  row <- data.frame(cond = cond, rep = rep, gen = dz$gen, N = dz$N, quality = dz$quality, stringsAsFactors = FALSE)
  for (m in names(fits)) {
    f <- fits[[m]]; tag <- gsub("-", "", m)
    if (is.null(f)) { row[[paste0("ok_", tag)]] <- FALSE; next }
    row[[paste0("ok_", tag)]] <- TRUE
    row[[paste0("conv_", tag)]] <- isTRUE(f$converged)
    row[[paste0("iter_", tag)]] <- f$n_iter
    row[[paste0("sec_", tag)]] <- attr(f, "sec")
    row[[paste0("LL_", tag)]] <- f$logLik
    row[[paste0("AIC_", tag)]] <- f$AIC
    row[[paste0("BIC_", tag)]] <- f$BIC
    row[[paste0("npar_", tag)]] <- f$npar
    acc <- class_acc(f$map, d$alpha)
    row[[paste0("PAR_", tag)]] <- acc[["PAR"]]
    row[[paste0("AAR_", tag)]] <- acc[["AAR"]]
    row[[paste0("LLdec_", tag)]] <- sum(diff(f$logLik_history) < -1e-6)
  }
  # recovery for the generating model
  f <- fits[[dz$gen]]
  if (!is.null(f)) {
    idx <- match(apply(pats, 1, paste, collapse = ""), apply(f$patterns, 1, paste, collapse = ""))
    E <- f$P_matrix[idx, , drop = FALSE] - P_true
    row$P_bias <- mean(E); row$P_rmse <- sqrt(mean(E^2)); row$P_maxabs <- max(abs(E))
    # item-level end points: P(0...0) and P(1...1)
    row$P00_rmse <- sqrt(mean(E[1, ]^2)); row$P11_rmse <- sqrt(mean(E[nrow(E), ]^2))
    ep <- f$class_probabilities[idx] - pi_true
    row$pi_rmse <- sqrt(mean(ep^2))
  }
  # nested likelihood-ratio tests with the application's own function
  for (red in c("DINA", "A-CDM")) {
    lr <- tryCatch(PCDStudio:::pcds_nested_lrt(fits[[red]], fits[["G-DINA"]]), error = function(e) NULL)
    tag <- gsub("-", "", red)
    row[[paste0("LRp_", tag)]] <- if (!is.null(lr) && isTRUE(lr$valid)) lr$p_value %||% NA_real_ else NA_real_
    row[[paste0("LRstat_", tag)]] <- if (!is.null(lr) && isTRUE(lr$valid)) lr$delta_G2 %||% NA_real_ else NA_real_
    row[[paste0("LRdf_", tag)]] <- if (!is.null(lr) && isTRUE(lr$valid)) lr$delta_df %||% NA_real_ else NA_real_
  }
  ic <- function(v) c("DINA", "A-CDM", "G-DINA")[which.min(v)]
  row$sel_AIC <- ic(c(row$AIC_DINA, row$AIC_ACDM, row$AIC_GDINA))
  row$sel_BIC <- ic(c(row$BIC_DINA, row$BIC_ACDM, row$BIC_GDINA))
  row$sec_total <- proc.time()[3] - t0
  row
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

blocks <- expand.grid(start = seq(1, R_REPS, by = BLOCK), cond = design$cond)
t_start <- proc.time()[3]
done <- 0
for (b in seq_len(nrow(blocks))) {
  f_out <- file.path(out_dir, sprintf("c%02d_r%03d.rds", blocks$cond[b], blocks$start[b]))
  if (file.exists(f_out)) next
  if (proc.time()[3] - t_start > BUDGET) break
  reps <- blocks$start[b]:min(blocks$start[b] + BLOCK - 1, R_REPS)
  res <- parallel::mclapply(reps, function(r) one_rep(blocks$cond[b], r), mc.cores = CORES)
  bad <- vapply(res, function(x) !is.data.frame(x), logical(1))
  if (any(bad)) { message("errors in block ", f_out, ": ", paste(sapply(res[bad], as.character), collapse = " | ")); next }
  all_cols <- unique(unlist(lapply(res, names)))
  res <- do.call(rbind, lapply(res, function(r) { r[setdiff(all_cols, names(r))] <- NA; r[all_cols] }))
  saveRDS(res, f_out); done <- done + 1
}
n_files <- length(list.files(out_dir, pattern = "^c[0-9]+_r[0-9]+\\.rds$"))
message(sprintf("blocks written this run: %d | total %d of %d | %.0f s", done, n_files, nrow(blocks), proc.time()[3] - t_start))
