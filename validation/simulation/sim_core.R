# ======================================================================
# PCDStudio - Stage 3 simulation: shared data-generation and scoring code
# ======================================================================
suppressMessages(library(PCDStudio))

# Q-matrix: K = 4, J = 20 (8 one-attribute, 8 two-attribute, 4 three-attribute items)
make_Q4 <- function() {
  Q <- rbind(diag(4), diag(4),
             c(1,1,0,0), c(0,1,1,0), c(0,0,1,1), c(1,0,0,1), c(1,0,1,0), c(0,1,0,1), c(1,1,0,0), c(0,0,1,1),
             c(1,1,1,0), c(0,1,1,1), c(1,0,1,1), c(1,1,0,1))
  colnames(Q) <- paste0("A", 1:4); Q
}
# Q-matrix: K = 6, J = 30 (12 one-, 12 two-, 6 three-attribute items) for the sparse-class study
make_Q6 <- function() {
  one <- rbind(diag(6), diag(6))
  two <- t(utils::combn(6, 2))[c(1, 6, 10, 13, 15, 3, 8, 12, 2, 7, 11, 14), ]
  two <- t(apply(two, 1, function(r) { v <- integer(6); v[r] <- 1L; v }))
  three <- rbind(c(1,1,1,0,0,0), c(0,0,0,1,1,1), c(1,0,1,0,1,0), c(0,1,0,1,0,1), c(1,1,0,0,1,0), c(0,0,1,1,0,1))
  Q <- rbind(one, two, three); colnames(Q) <- paste0("A", 1:6); Q
}

# True item success probabilities for every latent class (L x J), in PCDS pattern order
true_P <- function(Q, patterns, model, p0, p1) {
  J <- nrow(Q); P <- matrix(NA_real_, nrow(patterns), J)
  for (j in seq_len(J)) {
    k <- which(Q[j, ] == 1); Kj <- length(k); s <- rowSums(patterns[, k, drop = FALSE]); all <- s == Kj
    P[, j] <- switch(model,
      "DINA"   = p0 + (p1 - p0) * all,
      "A-CDM"  = p0 + (p1 - p0) * s / Kj,
      # G-DINA: half of the increment additive, half as the highest-order interaction
      "G-DINA" = if (Kj == 1) p0 + (p1 - p0) * s else p0 + 0.5 * (p1 - p0) * s / Kj + 0.5 * (p1 - p0) * all)
  }
  P
}

# Attribute profiles from a thresholded multivariate normal (correlation rho, base rates 0.5)
sim_alpha <- function(N, K, rho = 0.5) {
  S <- matrix(rho, K, K); diag(S) <- 1
  Z <- matrix(stats::rnorm(N * K), N, K) %*% chol(S)
  (Z > 0) * 1L
}

true_class_probs <- function(K, patterns, rho = 0.5, n = 2e6) {
  a <- sim_alpha(n, K, rho)
  key_p <- apply(patterns, 1, paste, collapse = ""); key_a <- apply(a, 1, paste, collapse = "")
  as.numeric(table(factor(key_a, levels = key_p))) / n
}

sim_data <- function(N, Q, model, p0, p1, rho = 0.5) {
  K <- ncol(Q); pats <- PCDStudio:::generate_attribute_patterns(K)
  alpha <- sim_alpha(N, K, rho)
  idx <- match(apply(alpha, 1, paste, collapse = ""), apply(pats, 1, paste, collapse = ""))
  P <- true_P(Q, pats, model, p0, p1)[idx, , drop = FALSE]
  X <- (matrix(stats::runif(length(P)), nrow(P)) < P) * 1L
  colnames(X) <- paste0("I", seq_len(ncol(X)))
  list(X = X, alpha = alpha)
}

# Classification accuracy: pattern-level (PAR) and mean attribute-level (AAR)
class_acc <- function(map, alpha) {
  c(PAR = mean(rowSums(map == alpha) == ncol(alpha)), AAR = mean(map == alpha))
}
