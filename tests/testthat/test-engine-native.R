test_that("all six models run on the native engine and EM never decreases the log-likelihood", {
  d <- sim_dina()
  for (m in c("DINA", "DINO", "G-DINA", "A-CDM", "LLM", "LCDM")) {
    fit <- pcds_fit_cdm(d$X, d$Q, model = m, engine = "native")
    expect_s3_class(fit, "pcds_model_fit")
    expect_true(fit$converged, info = m)
    expect_true(is.finite(fit$logLik), info = m)
    expect_equal(sum(diff(fit$logLik_history) < -1e-6), 0, info = m)
    expect_equal(dim(fit$P_matrix), c(2^ncol(d$Q), ncol(d$X)))
    expect_equal(sum(fit$class_probabilities), 1, tolerance = 1e-8)
  }
})

test_that("saturated models G-DINA and LCDM reach the same log-likelihood", {
  d <- sim_dina()
  g <- pcds_fit_cdm(d$X, d$Q, model = "G-DINA", engine = "native")
  l <- pcds_fit_cdm(d$X, d$Q, model = "LCDM", engine = "native")
  expect_equal(g$logLik, l$logLik, tolerance = 0.05)
})

test_that("nested models are ordered by log-likelihood", {
  d <- sim_dina()
  ll <- vapply(c("DINA", "A-CDM", "G-DINA"), function(m)
    pcds_fit_cdm(d$X, d$Q, model = m, engine = "native")$logLik, numeric(1))
  expect_lte(ll[["DINA"]], ll[["G-DINA"]] + 1e-6)
  expect_lte(ll[["A-CDM"]], ll[["G-DINA"]] + 1e-6)
})

test_that("P_Min and P_Max refer to the groups mastering none / all required attributes", {
  d <- sim_dina()
  fit <- pcds_fit_cdm(d$X, d$Q, model = "G-DINA", engine = "native")
  expect_equal(fit$item_params$P_Min, round(fit$P_matrix[1, ], 4), ignore_attr = TRUE)
  expect_equal(fit$item_params$P_Max, round(fit$P_matrix[nrow(fit$P_matrix), ], 4), ignore_attr = TRUE)
})

test_that("multi-start returns the best solution and a table of starts", {
  d <- sim_dina()
  fit <- pcds_fit_cdm(d$X, d$Q, model = "A-CDM", engine = "native", n_starts = 3)
  expect_equal(nrow(fit$multistart), 3)
  expect_equal(fit$logLik, max(fit$multistart$logLik))
  expect_true(any(fit$multistart$type == "wls_path"))
})

test_that("missing responses are handled", {
  d <- sim_dina()
  X <- d$X; X[sample(length(X), 100)] <- NA
  fit <- pcds_fit_cdm(X, d$Q, model = "DINA", engine = "native")
  expect_true(is.finite(fit$logLik))
  expect_false(anyNA(fit$map))
})

test_that("DINA estimates recover the generating guessing and slipping parameters", {
  d <- sim_dina(N = 2000, seed = 3)
  fit <- pcds_fit_cdm(d$X, d$Q, model = "DINA", engine = "native")
  expect_lt(max(abs(fit$item_params$Guessing - 0.20)), 0.07)
  expect_lt(max(abs(fit$item_params$Slipping - 0.15)), 0.07)
})
