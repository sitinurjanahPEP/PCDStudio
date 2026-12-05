# ======================================================================
# Stage 3: tables (with Monte Carlo standard errors) and figures
# Usage: Rscript summarize_all.R   (run from the folder that holds results/)
# ======================================================================
here <- tryCatch(dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))), error = function(e) getwd())
setwd(here)
out <- file.path(here, "output"); dir.create(out, showWarnings = FALSE)

read_dir <- function(d) do.call(rbind, lapply(list.files(d, "^c[0-9]+_r[0-9]+\\.rds$", full.names = TRUE), readRDS))
r1 <- read_dir("results/study1"); r2 <- read_dir("results/study2")
mcse_p <- function(p, n) sqrt(p * (1 - p) / n)
mcse_m <- function(x) stats::sd(x) / sqrt(length(x))
tg <- gsub("-", "", r1$gen)
pick <- function(prefix) ifelse(tg == "DINA", r1[[paste0(prefix, "_DINA")]],
                         ifelse(tg == "ACDM", r1[[paste0(prefix, "_ACDM")]], r1[[paste0(prefix, "_GDINA")]]))
r1$PAR_true <- pick("PAR"); r1$AAR_true <- pick("AAR")
r1$rej_DINA <- r1$LRp_DINA < 0.05; r1$rej_ACDM <- r1$LRp_ACDM < 0.05

# ---- overall diagnostics
diag <- data.frame(
  datasets = nrow(r1), fits = 3 * nrow(r1),
  failed = sum(!(r1$ok_DINA & r1$ok_ACDM & r1$ok_GDINA)),
  not_converged = sum(!r1$conv_DINA) + sum(!r1$conv_ACDM) + sum(!r1$conv_GDINA),
  loglik_decreases = sum(r1$LLdec_DINA + r1$LLdec_ACDM + r1$LLdec_GDINA),
  median_sec_DINA = stats::median(r1$sec_DINA), median_sec_ACDM = stats::median(r1$sec_ACDM),
  median_sec_GDINA = stats::median(r1$sec_GDINA))
write.csv(diag, file.path(out, "study1_diagnostics.csv"), row.names = FALSE)

by_cond <- split(r1, r1$cond)
fmt <- function(m, se, d = 3) sprintf(paste0("%.", d, "f (%.", d, "f)"), m, se)

# ---- Table 1: recovery and classification for the generating model
t1 <- do.call(rbind, lapply(by_cond, function(x) data.frame(
  Generating = x$gen[1], N = x$N[1], Quality = x$quality[1], R = nrow(x),
  Bias_P = mean(x$P_bias), MCSE_Bias_P = mcse_m(x$P_bias),
  RMSE_P = mean(x$P_rmse), MCSE_RMSE_P = mcse_m(x$P_rmse),
  RMSE_pi = mean(x$pi_rmse), MCSE_RMSE_pi = mcse_m(x$pi_rmse),
  PAR = mean(x$PAR_true), MCSE_PAR = mcse_m(x$PAR_true),
  AAR = mean(x$AAR_true), MCSE_AAR = mcse_m(x$AAR_true))))
write.csv(t1, file.path(out, "table1_recovery_classification.csv"), row.names = FALSE)

# ---- Table 2: LRT rejection rates (alpha = .05)
t2 <- do.call(rbind, lapply(by_cond, function(x) {
  p1 <- mean(x$rej_DINA); p2 <- mean(x$rej_ACDM); n <- nrow(x)
  data.frame(Generating = x$gen[1], N = x$N[1], Quality = x$quality[1], R = n,
             DINA_vs_GDINA = p1, MCSE_DINA = mcse_p(p1, n),
             DINA_role = if (x$gen[1] == "DINA") "Type I error" else "Power",
             ACDM_vs_GDINA = p2, MCSE_ACDM = mcse_p(p2, n),
             ACDM_role = if (x$gen[1] == "A-CDM") "Type I error" else "Power",
             mean_LR_DINA = mean(x$LRstat_DINA), df_DINA = x$LRdf_DINA[1],
             mean_LR_ACDM = mean(x$LRstat_ACDM), df_ACDM = x$LRdf_ACDM[1])
}))
write.csv(t2, file.path(out, "table2_lrt_rejection.csv"), row.names = FALSE)

# ---- Table 3: information-criterion selection of the generating model
t3 <- do.call(rbind, lapply(by_cond, function(x) {
  a <- mean(x$sel_AIC == x$gen); b <- mean(x$sel_BIC == x$gen); n <- nrow(x)
  data.frame(Generating = x$gen[1], N = x$N[1], Quality = x$quality[1], R = n,
             AIC_correct = a, MCSE_AIC = mcse_p(a, n), BIC_correct = b, MCSE_BIC = mcse_p(b, n),
             AIC_chose_GDINA = mean(x$sel_AIC == "G-DINA"), BIC_chose_DINA = mean(x$sel_BIC == "DINA"))
}))
write.csv(t3, file.path(out, "table3_ic_selection.csv"), row.names = FALSE)

# ---- Table 4: multiple starts with sparse latent classes (Study 2)
t4 <- do.call(rbind, lapply(split(r2, r2$cond), function(x) {
  imp <- mean(x$gain > 0.01); n <- nrow(x)
  data.frame(Model = x$model[1], N = x$N[1], Examinees_per_class = round(x$N[1] / 64, 1), R = n,
             Pct_single_start_not_best = imp, MCSE_pct = mcse_p(imp, n),
             Mean_LL_gain = mean(x$gain), Max_LL_gain = max(x$gain),
             Starts_at_best_of_10 = mean(x$n_at_best),
             PAR_single = mean(x$PAR_start1), PAR_best = mean(x$PAR_best),
             MCSE_PAR_diff = mcse_m(x$PAR_best - x$PAR_start1),
             RMSE_P_single = mean(x$Prmse_start1), RMSE_P_best = mean(x$Prmse_best),
             MCSE_RMSE_diff = mcse_m(x$Prmse_best - x$Prmse_start1),
             Warning_shown = mean(x$warned), Sec_10_starts = mean(x$sec_multistart))
}))
write.csv(t4, file.path(out, "table4_multistart_sparse.csv"), row.names = FALSE)

# ---- Figures (base graphics, 300 dpi PNG); blue = high quality, orange = low quality
col_q <- c(high = "#257de0", low = "#f47230"); pch_q <- c(high = 16, low = 17); lty_q <- c(high = 1, low = 2)
ink <- "#191919"; ink2 <- "#666666"; gridc <- "#e6e6e6"
Ns <- c(500, 1000, 2000)
panel <- function(ylim, ylab, main, hline = NULL) {
  plot(NA, xlim = c(0.8, 3.2), ylim = ylim, xaxt = "n", yaxt = "n", xlab = "", ylab = "", bty = "n")
  abline(h = pretty(ylim), col = gridc, lwd = 0.8)
  if (!is.null(hline)) abline(h = hline, col = ink2, lty = 3, lwd = 1.2)
  axis(1, at = 1:3, labels = Ns, col = ink2, col.axis = ink2, cex.axis = 0.85, lwd = 0.8)
  axis(2, at = pretty(ylim), col = ink2, col.axis = ink2, las = 1, cex.axis = 0.85, lwd = 0.8)
  mtext(ylab, side = 2, line = 2.8, cex = 0.7, col = ink2); mtext(main, side = 3, line = 0.3, cex = 0.72, col = ink, font = 2)
  mtext("Sample size (N)", side = 1, line = 2.2, cex = 0.7, col = ink2)
}
draw_series <- function(m, se) for (q in c("high", "low")) {
  y <- m[[q]]; s <- se[[q]]
  arrows(1:3, y - 1.96 * s, 1:3, y + 1.96 * s, angle = 90, code = 3, length = 0.03, col = col_q[q], lwd = 1)
  lines(1:3, y, col = col_q[q], lwd = 2, lty = lty_q[q]); points(1:3, y, col = col_q[q], pch = pch_q[q], cex = 1.2)
}
legend_q <- function() legend("bottom", horiz = TRUE, bty = "n", inset = 0.01, xpd = NA, x.intersp = 0.6, text.width = c(0.33, 0.33),
  legend = c("High item quality (P0 = .10, P1 = .90)", "Low item quality (P0 = .25, P1 = .75)"),
  col = col_q, pch = pch_q, lty = lty_q, lwd = 2, text.col = ink, cex = 0.8, seg.len = 2.5)

get <- function(tab, gen, col) sapply(c("high", "low"), function(q) tab[tab$Generating == gen & tab$Quality == q, col][order(tab$N[tab$Generating == gen & tab$Quality == q])], simplify = FALSE)

png(file.path(out, "figure1_lrt.png"), width = 2400, height = 1500, res = 300)
par(mfrow = c(2, 3), mar = c(3.6, 4.2, 2.8, 0.8), oma = c(2.6, 0, 0, 0), family = "sans")
for (test in c("DINA", "ACDM")) for (g in c("DINA", "A-CDM", "G-DINA")) {
  colm <- paste0(test, "_vs_GDINA"); cols <- paste0("MCSE_", test)
  is_t1 <- (test == "DINA" && g == "DINA") || (test == "ACDM" && g == "A-CDM")
  ttl <- sprintf("%s vs G-DINA\n%s data: %s", if (test == "DINA") "DINA" else "A-CDM", g, if (is_t1) "Type I error" else "power")
  panel(if (is_t1) c(0, 0.5) else c(0, 1), "Rejection rate (alpha = .05)", ttl, hline = if (is_t1) 0.05 else NULL)
  draw_series(get(t2, g, colm), get(t2, g, cols))
}
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE); plot.new(); legend_q()
dev.off()

png(file.path(out, "figure2_recovery.png"), width = 2400, height = 1500, res = 300)
par(mfrow = c(2, 3), mar = c(3.6, 4.2, 2, 0.8), oma = c(2.6, 0, 0, 0), family = "sans")
ymax <- max(t1$RMSE_P + 2 * t1$MCSE_RMSE_P)
for (g in c("DINA", "A-CDM", "G-DINA")) { panel(c(0, 0.12), "RMSE of item probabilities", paste(g, "(generating = fitted)")); draw_series(get(t1, g, "RMSE_P"), get(t1, g, "MCSE_RMSE_P")) }
for (g in c("DINA", "A-CDM", "G-DINA")) { panel(c(0.4, 1), "Pattern-level accuracy (PAR)", paste(g, "(generating = fitted)")); draw_series(get(t1, g, "PAR"), get(t1, g, "MCSE_PAR")) }
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE); plot.new(); legend_q()
dev.off()

print(diag); cat("\nTable 2 (LRT)\n"); print(format(t2[, 1:10], digits = 3), row.names = FALSE)
cat("\nTable 4 (multistart)\n"); print(format(t4, digits = 3), row.names = FALSE)
