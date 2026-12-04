test_that("the Shiny application object and its assets can be built", {
  app <- pcds_app()
  expect_s3_class(app, "shiny.appobj")
  www <- system.file("app", "www", package = "PCDStudio")
  expect_true(all(file.exists(file.path(www, c("pcds.css", "pcds-layout.css", "pcds-3d.js",
                                              "pcds-mathjax.js", "mathjax/tex-svg-full.js")))))
  expect_true(file.exists(system.file("app", "app.R", package = "PCDStudio")))
})

test_that("the user interface renders to HTML", {
  rt <- htmltools::renderTags(PCDStudio:::pcds_app_ui())
  html <- paste(as.character(rt$head), as.character(rt$html))
  expect_match(html, "CDM Estimation", fixed = TRUE)
  expect_match(html, "pcds-assets/pcds.css", fixed = TRUE)
})

test_that("example templates are installed", {
  ext <- system.file("extdata", package = "PCDStudio")
  expect_true(file.exists(file.path(ext, "q_matrix_template.csv")))
  expect_true(file.exists(file.path(ext, "response_matrix_template.csv")))
})
