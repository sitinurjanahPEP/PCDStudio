#' Launch the Physics Cognitive Diagnostic Studio
#'
#' Opens the PCDS Shiny application in the default web browser. The
#' application guides the user through data screening, attribute
#' specification, Q-matrix development and validation, estimation of
#' cognitive diagnosis models (DINA, DINO, G-DINA, A-CDM, LLM, LCDM),
#' model evaluation, and diagnostic reporting.
#'
#' @param port Port number for the local server. \code{NULL} (default) lets
#'   Shiny choose a free port.
#' @param launch.browser Logical; open the application in a web browser.
#' @param host Host address; the default serves the application only on
#'   this computer.
#' @param max_upload_mb Maximum size of an uploaded data file, in megabytes.
#' @param ... Further arguments passed to \code{\link[shiny]{runApp}}.
#'
#' @return Called for its side effect of running the application; returns
#'   invisibly when the application is closed.
#' @examples
#' if (interactive()) {
#'   run_pcds()
#' }
#' @export
run_pcds <- function(port = NULL, launch.browser = TRUE, host = "127.0.0.1",
                     max_upload_mb = 100, ...) {
  app_dir <- system.file("app", package = "PCDStudio")
  if (!nzchar(app_dir)) {
    stop("Could not find the PCDS application files. Try reinstalling the package.", call. = FALSE)
  }
  old <- options(shiny.maxRequestSize = max_upload_mb * 1024^2)
  on.exit(options(old), add = TRUE)
  shiny::runApp(app_dir, port = port, launch.browser = launch.browser, host = host, ...)
}

#' Build the PCDS Shiny application object
#'
#' Returns the application as a \code{shiny.appobj}, for deployment on a
#' Shiny server or for testing. Most users should call \code{\link{run_pcds}}.
#'
#' @return A \code{shiny.appobj}.
#' @export
pcds_app <- function() {
  shiny::addResourcePath("pcds-assets", system.file("app", "www", package = "PCDStudio"))
  shiny::shinyApp(ui = pcds_app_ui(), server = pcds_app_server)
}
