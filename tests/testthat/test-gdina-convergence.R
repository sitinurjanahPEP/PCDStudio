test_that("GDINA engine reports convergence as TRUE for a converged fit", {
  skip_if_not_installed("GDINA")
  skip_on_cran()
  sim <- sim_dina(N = 600)
  fit <- pcds_fit_cdm(sim$X, sim$Q, model = "DINA", engine = "GDINA")
  expect_true(isTRUE(fit$converged))
})
