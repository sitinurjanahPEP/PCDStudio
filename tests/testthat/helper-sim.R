# Small simulated data set shared by the tests
sim_dina <- function(N = 400, seed = 11) {
  set.seed(seed)
  Q <- rbind(diag(3), c(1, 1, 0), c(0, 1, 1), c(1, 0, 1), c(1, 1, 1), diag(3))
  colnames(Q) <- paste0("A", 1:3)
  alpha <- matrix(rbinom(N * 3, 1, 0.55), N, 3)
  eta <- (alpha %*% t(Q)) == matrix(rowSums(Q), N, nrow(Q), byrow = TRUE)
  X <- matrix(rbinom(length(eta), 1, ifelse(eta, 0.85, 0.2)), N, nrow(Q))
  colnames(X) <- paste0("I", seq_len(ncol(X)))
  list(X = X, Q = Q)
}
