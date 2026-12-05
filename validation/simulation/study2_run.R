# ======================================================================
# Study 2: value of multiple EM starts when latent classes are sparse.
#
# Design: model (G-DINA, A-CDM; generating = fitted) x N (300, 1000),
#         K = 6 correlated attributes (64 latent classes), J = 30 items,
#         low item quality (P0 = .25, P1 = .75), R replications.
# Each data set is fitted with the native engine using n_starts = 10;
# start 1 is the default single-start solution.
#
# Usage: Rscript study2_run.R [R = 30] [time budget in seconds = 520] [cores = 2]
# ======================================================================
args <- commandArgs(trailingOnly = TRUE)
R_REPS <- if (length(args) >= 1) as.integer(args[1]) else 30
BUDGET <- if (length(args) >= 2) as.numeric(args[2]) else 520
CORES  <- if (length(args) >= 3) as.integer(args[3]) else 2
BLOCK  <- 2
N_STARTS <- 10

here <- tryCatch(dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))), error = function(e) getwd())
source(file.path(here, "sim_core.R"))
out_dir <- file.path(here, "results", "study2"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

design <- expand.grid(model = c("G-DINA", "A-CDM"), N = c(300, 1000), stringsAsFactors = FALSE)
design$cond <- seq_len(nrow(design))
# A-CDM fits with 10 starts are slow for K = 6 (constrained M-step), so fewer replications
design$R <- ifelse(design$model == "A-CDM", min(R_REPS, 12), R_REPS)
Q <- make_Q6(); K <- ncol(Q)
pats <- PCDStudio:::generate_attribute_patterns(K)

one_rep <- function(cond, rep) {
  dz <- design[cond, ]
  set.seed(200000 * cond + rep)
  d <- sim_data(dz$N, Q, dz$model, 0.25, 0.75)
  P_true <- true_P(Q, pats, dz$model, 0.25, 0.75)
  t0 <- proc.time()[3]
  f_best <- pcds_fit_cdm(d$X, Q, model = dz$model, engine = "native", n_starts = N_STARTS, seed = rep)
  sec <- proc.time()[3] - t0
  ms <- f_best$multistart
  # refit the default start to obtain its classifications (start 1 is deterministic)
  f_one <- pcds_fit_cdm(d$X, Q, model = dz$model, engine = "native", n_starts = 1)
  rmse <- function(f) {
    idx <- match(apply(pats, 1, paste, collapse = ""), apply(f$patterns, 1, paste, collapse = ""))
    sqrt(mean((f$P_matrix[idx, , drop = FALSE] - P_true)^2))
  }
  a1 <- class_acc(f_one$map, d$alpha); ab <- class_acc(f_best$map, d$alpha)
  data.frame(cond = cond, rep = rep, model = dz$model, N = dz$N,
             LL_start1 = ms$logLik[1], LL_best = f_best$logLik,
             gain = f_best$logLik - ms$logLik[1],
             best_type = ms$type[which.max(ms$logLik)],
             n_at_best = sum(ms$logLik > max(ms$logLik) - 0.01),
             LL_range = diff(range(ms$logLik)),
             PAR_start1 = a1[["PAR"]], PAR_best = ab[["PAR"]],
             AAR_start1 = a1[["AAR"]], AAR_best = ab[["AAR"]],
             Prmse_start1 = rmse(f_one), Prmse_best = rmse(f_best),
             warned = length(f_best$diagnostic_notes) > 0,
             sec_multistart = sec, stringsAsFactors = FALSE)
}

blocks <- do.call(rbind, lapply(design$cond, function(cc) data.frame(start = seq(1, design$R[cc], by = BLOCK), cond = cc)))
t_start <- proc.time()[3]; done <- 0
for (b in seq_len(nrow(blocks))) {
  f_out <- file.path(out_dir, sprintf("c%02d_r%03d.rds", blocks$cond[b], blocks$start[b]))
  if (file.exists(f_out)) next
  if (proc.time()[3] - t_start > BUDGET) break
  reps <- blocks$start[b]:min(blocks$start[b] + BLOCK - 1, design$R[blocks$cond[b]])
  res <- parallel::mclapply(reps, function(r) one_rep(blocks$cond[b], r), mc.cores = CORES)
  bad <- vapply(res, function(x) !is.data.frame(x), logical(1))
  if (any(bad)) { message("errors in block ", f_out, ": ", paste(sapply(res[bad], as.character), collapse = " | ")); next }
  saveRDS(do.call(rbind, res), f_out); done <- done + 1
}
n_files <- length(list.files(out_dir, pattern = "^c[0-9]+_r[0-9]+\\.rds$"))
message(sprintf("blocks written this run: %d | total %d of %d | %.0f s", done, n_files, nrow(blocks), proc.time()[3] - t_start))
