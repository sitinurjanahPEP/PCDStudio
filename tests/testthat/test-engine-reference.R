# Agreement with established packages on the ECPE data (Templin & Hoffman, 2013).
# These tests take a few minutes and are skipped on CRAN.

ecpe <- function() {
  e <- new.env()
  utils::data("data.ecpe", package = "CDM", envir = e)
  list(X = as.matrix(e$data.ecpe$data[, -1]), Q = as.matrix(e$data.ecpe$q.matrix))
}

test_that("native engine matches CDM for DINA and G-DINA on ECPE", {
  skip_on_cran()
  skip_if_not_installed("CDM")
  d <- ecpe()
  ref <- CDM::din(d$X, d$Q, rule = "DINA", conv.crit = 1e-7, dev.crit = 1e-7, maxit = 5000, progress = FALSE)
  fit <- pcds_fit_cdm(d$X, d$Q, model = "DINA", engine = "native")
  expect_equal(fit$logLik, as.numeric(stats::logLik(ref)), tolerance = 0.01 / abs(fit$logLik))
  ref <- CDM::gdina(d$X, d$Q, rule = "GDINA", reduced.skillspace = FALSE,
                    conv.crit = 1e-7, dev.crit = 1e-7, maxit = 5000, progress = FALSE)
  fit <- pcds_fit_cdm(d$X, d$Q, model = "G-DINA", engine = "native")
  expect_equal(fit$logLik, as.numeric(stats::logLik(ref)), tolerance = 0.01 / abs(fit$logLik))
})

test_that("native engine matches the GDINA package for all six models on ECPE", {
  skip_on_cran()
  skip_if_not_installed("CDM")
  skip_if_not_installed("GDINA")
  d <- ecpe()
  key <- function(m) apply(m, 1, paste, collapse = "")
  for (m in c("DINA", "DINO", "G-DINA", "A-CDM", "LLM", "LCDM")) {
    g <- pcds_fit_cdm(d$X, d$Q, model = m, engine = "GDINA", max_iter = 5000, tol = 1e-7)
    expect_identical(g$engine, "GDINA::GDINA")
    n <- pcds_fit_cdm(d$X, d$Q, model = m, engine = "native")
    expect_equal(n$logLik, g$logLik, tolerance = 0.02 / abs(g$logLik), info = m)
    expect_gt(mean(key(n$map) == key(g$map)), 0.99)
    idx <- match(key(g$patterns), key(n$patterns))
    expect_lt(max(abs(n$P_matrix[idx, ] - g$P_matrix)), 0.01)
  }
})
