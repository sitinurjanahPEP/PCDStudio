`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x
suppressMessages(library(PCDStudio))
# Jalankan SETELAH fci_analysis.R. Isi folder dan engine yang sama seperti di fci_analysis.R.
FOLDER_ANALISIS <- "C:/GANTI/DENGAN/FOLDER/PCDS_Contoh_FCI"
ENGINE_DEFAULT  <- "GDINA"
if (file.exists(FOLDER_ANALISIS)) setwd(FOLDER_ANALISIS)
args <- commandArgs(trailingOnly = TRUE); ENGINE <- if (length(args) >= 1) args[1] else ENGINE_DEFAULT
out <- paste0("output_", ENGINE)
x <- readRDS(file.path(out, "fci_fits.rds")); fits <- x$fits
Q3 <- as.matrix(read.csv(file.path(out, "Qmatrix_Le2025_FCI.csv"), row.names = 1)); Q2 <- Q3[, 1:2]
d3 <- PCDStudio:::pcds_qmatrix_advanced_diagnostics(Q3); d2 <- PCDStudio:::pcds_qmatrix_advanced_diagnostics(Q2)
cat("== Q3 structural diagnostics\n"); str(d3, max.level = 1); print(d3$warnings %||% d3$issues %||% NULL)
cat("== Q2 structural diagnostics\n"); str(d2, max.level = 1)
for (k in c("no_allzero|Q2|DINA", "no_allzero|Q2|G-DINA", "all|Q2|DINA")) {
  f <- fits[[k]]; cat("\n==", k, " LL", round(f$logLik, 2), "\n")
  print(data.frame(pattern = apply(f$patterns, 1, paste, collapse = ""), prob = round(f$class_probabilities, 3)))
  cat("attribute prevalence (mean MP):", round(colMeans(f$mp), 3), "\n")
  u <- PCDStudio:::pcds_classification_uncertainty(f); print(u$summary); print(u$attribute_accuracy)
}
