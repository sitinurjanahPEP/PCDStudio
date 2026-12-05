# =====================================================================
# PCDS – Tahap 1: perbandingan STANDARD ERROR PCDS vs paket GDINA
#
# Untuk tiap model (ECPE + satu data simulasi), skrip ini membandingkan:
#   - DINA/DINO   : SE guessing (P kelompok 0...0) dan SE slip (1 - P kelompok 1...1)
#   - model lain  : SE P(kelompok 0...0) dan SE P(kelompok 1...1) per item
# PCDS (mesin native, SE "MML" berbasis OPG) dibandingkan dengan GDINA
# SE.type = 2 dan SE.type = 3 (lihat dokumentasi GDINA::GDINA, argumen SE.type).
#
# Cara pakai di RStudio: isi PCDS_DIR di bawah, simpan, lalu klik Source.
# Hasil: <OUT_DIR>/se_compare_items.csv dan se_compare_summary.csv
# =====================================================================

PCDS_DIR <- "C:/GANTI/DENGAN/FOLDER/PCDS"   # folder yang berisi subfolder R/
OUT_DIR  <- "hasil_se_gdina"

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) PCDS_DIR <- args[1]
if (length(args) >= 2) OUT_DIR <- args[2]

for (p in c("GDINA", "CDM", "MASS")) if (!requireNamespace(p, quietly = TRUE))
  stop("Paket ", p, " belum terpasang. Jalankan: install.packages('", p, "')")
engine_file <- file.path(PCDS_DIR, "R", "engine_cdm.R")
if (!file.exists(engine_file)) stop("File tidak ditemukan: ", engine_file, " -- periksa PCDS_DIR.")
if (!any(grepl("[PATCH]", readLines(engine_file, warn = FALSE), fixed = TRUE)))
  stop("engine_cdm.R masih versi lama; salin versi dari folder patch/.")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x
source(engine_file)
suppressMessages(library(GDINA))

data(data.ecpe, package = "CDM")
X_ecpe <- as.matrix(data.ecpe$data[, -1]); Q_ecpe <- as.matrix(data.ecpe$q.matrix)

# one simulated G-DINA data set (same generator as the benchmark)
set.seed(4242)
Q_sim <- rbind(diag(4), diag(4), c(1,1,0,0), c(0,1,1,0), c(0,0,1,1), c(1,0,0,1), c(1,0,1,0), c(0,1,0,1),
               c(1,1,1,0), c(0,1,1,1), c(1,0,1,1), c(1,1,0,1)); colnames(Q_sim) <- paste0("A", 1:4)
Z <- MASS::mvrnorm(2000, rep(0, 4), matrix(0.5, 4, 4) + diag(0.5, 4)); A <- (Z > 0) * 1
P <- sapply(seq_len(nrow(Q_sim)), function(j) { a <- A[, Q_sim[j, ] == 1, drop = FALSE]; Kj <- ncol(a)
  0.15 + rowSums(a) * (0.45 / Kj) + 0.25 * (rowSums(a) == Kj) })
X_sim <- (matrix(runif(length(P)), nrow(P)) < P) * 1; colnames(X_sim) <- paste0("I", seq_len(ncol(X_sim)))

datasets <- list(ECPE = list(X = X_ecpe, Q = Q_ecpe), Sim_GDINA_N2000 = list(X = X_sim, Q = Q_sim))
gmap <- c(DINA = "DINA", DINO = "DINO", `G-DINA` = "GDINA", `A-CDM` = "ACDM", LLM = "LLM", LCDM = "logitGDINA")

gdina_se_ends <- function(fit, se_type) {
  se <- tryCatch(GDINA::extract(fit, "catprob.se", SE.type = se_type), error = function(e) NULL)
  if (is.null(se)) {
    se <- tryCatch(GDINA::coef(fit, what = "catprob", withSE = TRUE, SE.type = se_type), error = function(e) NULL)
    if (!is.null(se)) se <- lapply(se, function(m) if (is.matrix(m)) m[2, ] else m)
  }
  if (is.null(se)) return(NULL)
  t(vapply(se, function(v) { v <- unlist(v); c(v[1], v[length(v)]) }, numeric(2)))
}

rows <- list()
for (dn in names(datasets)) for (m in names(gmap)) {
  d <- datasets[[dn]]
  message(dn, " ", m)
  fp <- pcds_fit_cdm(d$X, d$Q, model = m, engine = "native")
  gf <- GDINA::GDINA(d$X, d$Q, model = gmap[[m]], verbose = 0,
                     control = list(maxitr = 5000, conv.crit = 1e-7))
  ip <- fp$item_params
  if (m %in% c("DINA", "DINO")) {
    se_lo <- ip$SE_MML_g; se_hi <- ip$SE_MML_s
    est_lo <- ip$Guessing; est_hi <- 1 - ip$Slipping
  } else {
    se_lo <- ip$SE_P_Min %||% ip$SE_Baseline; se_hi <- ip$SE_P_Max
    est_lo <- ip$P_Min %||% ip$Baseline_P0; est_hi <- ip$P_Max
  }
  # P(0...0) and P(1...1) straight from the PCDS P_matrix, to check that P_Min/P_Max are those groups
  pat <- fp$patterns
  p00 <- vapply(seq_len(ncol(d$X)), function(j) { r <- which(d$Q[j, ] == 1); fp$P_matrix[which(rowSums(pat[, r, drop = FALSE]) == 0)[1], j] }, 1)
  p11 <- vapply(seq_len(ncol(d$X)), function(j) { r <- which(d$Q[j, ] == 1); fp$P_matrix[which(rowSums(pat[, r, drop = FALSE]) == length(r))[1], j] }, 1)
  g2 <- gdina_se_ends(gf, 2); g3 <- gdina_se_ends(gf, 3)
  cp <- GDINA::extract(gf, "catprob.parm")
  gp <- t(vapply(cp, function(v) { v <- unlist(v); c(v[1], v[length(v)]) }, numeric(2)))
  rows[[length(rows) + 1]] <- data.frame(
    dataset = dn, model = m, item = colnames(d$X),
    P00_PCDS = round(p00, 4), P00_GDINA = round(gp[, 1], 4), P11_PCDS = round(p11, 4), P11_GDINA = round(gp[, 2], 4),
    lo_is_P00 = abs(est_lo - p00) < 1e-3, hi_is_P11 = abs(est_hi - p11) < 1e-3,
    SE00_PCDS = round(se_lo, 5), SE00_GDINA_t2 = round(g2[, 1] %||% NA, 5), SE00_GDINA_t3 = round(g3[, 1] %||% NA, 5),
    SE11_PCDS = round(se_hi, 5), SE11_GDINA_t2 = round(g2[, 2] %||% NA, 5), SE11_GDINA_t3 = round(g3[, 2] %||% NA, 5),
    stringsAsFactors = FALSE)
}
res <- do.call(rbind, rows)
write.csv(res, file.path(OUT_DIR, "se_compare_items.csv"), row.names = FALSE)

ok <- function(x) x[is.finite(x)]
summ <- do.call(rbind, lapply(split(res, list(res$dataset, res$model), drop = TRUE), function(r) {
  sel <- r$lo_is_P00 & r$hi_is_P11
  data.frame(dataset = r$dataset[1], model = r$model[1], n_items = nrow(r), n_items_compared = sum(sel),
    median_ratio_SE00_vs_t2 = round(median(ok(r$SE00_PCDS[sel] / r$SE00_GDINA_t2[sel])), 3),
    median_ratio_SE11_vs_t2 = round(median(ok(r$SE11_PCDS[sel] / r$SE11_GDINA_t2[sel])), 3),
    median_ratio_SE00_vs_t3 = round(median(ok(r$SE00_PCDS[sel] / r$SE00_GDINA_t3[sel])), 3),
    median_ratio_SE11_vs_t3 = round(median(ok(r$SE11_PCDS[sel] / r$SE11_GDINA_t3[sel])), 3),
    max_abs_dP = round(max(abs(c(r$P00_PCDS - r$P00_GDINA, r$P11_PCDS - r$P11_GDINA))), 4))
}))
write.csv(summ, file.path(OUT_DIR, "se_compare_summary.csv"), row.names = FALSE)
print(summ, row.names = FALSE)
message("Selesai. Kirim file ", file.path(OUT_DIR, "se_compare_summary.csv"), " dan se_compare_items.csv")
