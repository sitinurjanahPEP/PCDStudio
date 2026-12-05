# ======================================================================
# Empirical example: Force Concept Inventory, SPHERE data (Santoso et al., 2024)
# analysed with PCDStudio. Q-matrix: Le et al. (2025, Phys. Rev. Phys. Educ. Res.),
# final FCI Q-matrix (Table IX); the "Algebra" attribute has no FCI items and is dropped.
# Usage: Rscript fci_analysis.R [engine = native]
# ======================================================================
# ---- PENGATURAN untuk RStudio (tombol Source) -------------------------------
FOLDER_ANALISIS <- "C:/GANTI/DENGAN/FOLDER/PCDS_Contoh_FCI"   # folder berisi FCI_SPHERE_01.csv
ENGINE_DEFAULT  <- "GDINA"    # "GDINA" (mesin default PCDS) atau "native"
# ------------------------------------------------------------------------------
suppressMessages(library(PCDStudio))
`%||%` <- function(a, b) if (is.null(a)) b else a
args <- commandArgs(trailingOnly = TRUE)
ENGINE <- if (length(args) >= 1) args[1] else ENGINE_DEFAULT
here <- tryCatch(dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))), error = function(e) character(0))
if (length(here) == 0 || !file.exists(file.path(here, "FCI_SPHERE_01.csv"))) here <- FOLDER_ANALISIS
setwd(here); out <- file.path(here, paste0("output_", ENGINE)); dir.create(out, showWarnings = FALSE)
X_all <- as.matrix(read.csv("FCI_SPHERE_01.csv"))

# Q-matrix (items 1-30; V = apply vectors, C = conceptual relationships, G = visualizations/graphs)
V <- c(0,0,0,0,1,0,1,1,1,0,1,1,1,1,0,0,1,1,0,0,1,1,1,0,1,1,1,0,1,1)
C <- c(1,1,1,1,0,1,1,0,0,1,0,1,0,1,1,1,0,0,1,1,0,0,1,1,1,0,0,1,0,0)
G <- c(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,0,0,0,0,0,0,0,0,0,0)
Q3 <- cbind(Vectors = V, Conceptual = C, Graphs = G); rownames(Q3) <- colnames(X_all)
Q2 <- Q3[, 1:2]   # sensitivity: drop the attribute measured by a single item
write.csv(Q3, file.path(out, "Qmatrix_Le2025_FCI.csv"))

# Analysis samples: all students, and without all-zero response vectors (probable non-response)
samples <- list(all = X_all, no_allzero = X_all[rowSums(X_all) > 0, ])
models <- c("DINA", "DINO", "A-CDM", "G-DINA", "LLM", "LCDM")

fits <- list(); rows <- list()
for (sn in names(samples)) for (qn in c("Q3", "Q2")) {
  Q <- get(qn); X <- samples[[sn]]
  for (m in models) {
    f <- pcds_fit_cdm(X, Q, model = m, engine = ENGINE, n_starts = if (ENGINE == "native") 5 else 1)
    fits[[paste(sn, qn, m, sep = "|")]] <- f
    rows[[length(rows) + 1]] <- data.frame(sample = sn, Q = qn, N = nrow(X), model = m, logLik = f$logLik,
      npar = f$npar, AIC = f$AIC, BIC = f$BIC, converged = f$converged,
      starts_at_best = if (!is.null(f$multistart_summary)) f$multistart_summary$n_at_best else NA,
      LL_range_starts = if (!is.null(f$multistart_summary)) round(f$multistart_summary$logLik_range, 3) else NA)
  }
}
fit_tab <- do.call(rbind, rows)
fit_tab <- do.call(rbind, lapply(split(fit_tab, paste(fit_tab$sample, fit_tab$Q)), function(d) {
  d$dAIC <- d$AIC - min(d$AIC); d$dBIC <- d$BIC - min(d$BIC); d }))
write.csv(fit_tab, file.path(out, "fci_model_fit.csv"), row.names = FALSE)

# Nested LRTs with the application's function
lrt <- do.call(rbind, lapply(c("all", "no_allzero"), function(sn) do.call(rbind, lapply(c("Q3", "Q2"), function(qn) {
  do.call(rbind, lapply(list(c("DINA", "G-DINA"), c("DINO", "G-DINA"), c("A-CDM", "G-DINA"), c("LLM", "LCDM")), function(pr) {
    r <- PCDStudio:::pcds_nested_lrt(fits[[paste(sn, qn, pr[1], sep = "|")]], fits[[paste(sn, qn, pr[2], sep = "|")]])
    data.frame(sample = sn, Q = qn, reduced = pr[1], full = pr[2], G2 = r$delta_G2, df = r$delta_df, p = r$p_value)
  })) }))))
write.csv(lrt, file.path(out, "fci_lrt.csv"), row.names = FALSE)

# Empirical Q-matrix validation (PVAF) on the G-DINA solution
qv <- tryCatch(PCDStudio:::pcds_empirical_qval(fits[["no_allzero|Q2|G-DINA"]], eps = 0.95, Q = Q2, X = samples$no_allzero), error = function(e) e)
saveRDS(qv, file.path(out, "fci_qvalidation.rds"))

# Item parameters (DINA) and classification summaries for the main analysis
# Q3 is not identifiable (Graphs has one item), so the main tables use Q2
main <- fits[["no_allzero|Q2|DINA"]]
ip <- main$item_params; write.csv(ip[, intersect(c("Item", "Guessing", "SE_MML_g", "Slipping", "SE_MML_s"), names(ip))],
          file.path(out, "fci_dina_items.csv"), row.names = FALSE)
cls <- data.frame(pattern = apply(main$patterns, 1, paste, collapse = ""), prob = main$class_probabilities)
write.csv(cls, file.path(out, "fci_dina_class_probs.csv"), row.names = FALSE)
unc <- tryCatch(PCDStudio:::pcds_classification_uncertainty(main), error = function(e) e)
saveRDS(list(fits = fits, unc = unc), file.path(out, "fci_fits.rds"))
print(fit_tab[, c("sample", "Q", "model", "logLik", "npar", "AIC", "BIC", "dAIC", "dBIC", "starts_at_best")], row.names = FALSE, digits = 6)
print(lrt, row.names = FALSE)
print(cls, row.names = FALSE, digits = 3)
if (!inherits(qv, "error")) print(qv$table %||% qv, digits = 3)
