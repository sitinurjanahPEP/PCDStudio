test_that("the estimation module fits a model end to end inside the Shiny server", {
  d <- sim_dina()
  state <- shiny::reactiveValues(data = as.data.frame(d$X), data_valid = TRUE, Q = d$Q,
    q_valid = TRUE, q_validated = TRUE, fit = NULL, fit_model = NULL, fit_message = NULL,
    models = list(), estimation_history = list(), audit_log = list(), is_dirty = FALSE,
    attributes = data.frame(code = colnames(d$Q), name = colnames(d$Q), definition = "", stringsAsFactors = FALSE))
  mod <- function(id, state) PCDStudio:::estimation_server(id, state, NULL, NULL)
  shiny::testServer(mod, args = list(state = state), {
    session$setInputs(model = "DINA", engine = "native", max_iter = "5000", conv_crit = "0.000001",
                      n_starts = "1", confirm = TRUE)
    session$setInputs(run = 1)
    expect_false(is.null(state$fit))
    expect_true(is.finite(state$fit$logLik))
  })
})
