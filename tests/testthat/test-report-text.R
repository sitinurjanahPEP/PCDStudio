test_that("screening sentence reflects the data", {
  X <- rbind(matrix(0, 3, 5), matrix(c(1,0,1,0,1), 2, 5, byrow = TRUE), diag(5))
  s <- PCDStudio:::pcds_screening_sentence(X, "en")
  expect_match(s, "3 had a total score of 0")
  expect_match(s, "2 rows shared")
})

test_that("report contains no fixed claims of absent anomalies or high accuracy", {
  src <- deparse(PCDStudio:::pcds_generate_academic_html_report)
  expect_false(any(grepl("No zero-variance items or uninformative", src, fixed = TRUE)))
  expect_false(any(grepl("corroborated high classification accuracy", src, fixed = TRUE)))
})
