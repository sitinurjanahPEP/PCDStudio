test_that("functions that set a seed leave the user's random stream unchanged", {
  set.seed(123); a <- runif(1)
  set.seed(123); invisible(PCDStudio:::simulate_dina_data(n = 50, J = 6, K = 2, seed = 1)); b <- runif(1)
  expect_identical(a, b)
})
