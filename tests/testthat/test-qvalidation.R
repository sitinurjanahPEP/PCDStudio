test_that("empirical PVAF validation detects misspecified Q-matrix entries", {
  set.seed(7)
  Q <- rbind(diag(3), diag(3), c(1,1,0), c(0,1,1), c(1,0,1), c(1,1,0), c(0,1,1), c(1,0,1))
  colnames(Q) <- paste0("A", 1:3)
  N <- 1500
  alpha <- matrix(rbinom(N * 3, 1, 0.5), N, 3)
  eta <- (alpha %*% t(Q)) == matrix(rowSums(Q), N, nrow(Q), byrow = TRUE)
  X <- matrix(rbinom(length(eta), 1, ifelse(eta, 0.9, 0.1)), N, nrow(Q))
  colnames(X) <- paste0("I", seq_len(ncol(X)))
  # correct Q-matrix: nothing flagged
  f <- pcds_fit_cdm(X, Q, model = "G-DINA", engine = "native")
  v <- PCDStudio:::pcds_empirical_qval(f, eps = 0.95)
  expect_equal(v$n_flagged, 0)
  # misspecified entries in items 7 and 10 are flagged and the true vectors suggested
  Qm <- Q; Qm[7, 3] <- 1; Qm[10, 2] <- 0
  f <- pcds_fit_cdm(X, Qm, model = "G-DINA", engine = "native")
  v <- PCDStudio:::pcds_empirical_qval(f, eps = 0.95)
  expect_true(all(c(7, 10) %in% v$flagged_items))
  expect_equal(unname(v$suggested_Q[7, ]), c(1L, 1L, 0L))
  expect_equal(unname(v$suggested_Q[10, ]), c(1L, 1L, 0L))
})

test_that("the nested LRT carries a small-sample caution", {
  d <- sim_dina()
  r <- PCDStudio:::pcds_nested_lrt(pcds_fit_cdm(d$X, d$Q, model = "DINA", engine = "native"),
                                   pcds_fit_cdm(d$X, d$Q, model = "G-DINA", engine = "native"))
  expect_true(r$valid)
  expect_match(r$caution, "1,000")
})
