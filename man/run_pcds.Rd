\name{run_pcds}
\alias{run_pcds}
\title{Launch the Physics Cognitive Diagnostic Studio}
\description{
Opens the PCDS Shiny application in the default web browser. The application
guides the user through data screening, attribute specification, Q-matrix
development and validation, estimation of cognitive diagnosis models (DINA,
DINO, G-DINA, A-CDM, LLM, LCDM), model evaluation, and diagnostic reporting.
}
\usage{
run_pcds(port = NULL, launch.browser = TRUE, host = "127.0.0.1",
         max_upload_mb = 100, ...)
}
\arguments{
  \item{port}{Port number for the local server. \code{NULL} (default) lets Shiny choose a free port.}
  \item{launch.browser}{Logical; open the application in a web browser.}
  \item{host}{Host address; the default serves the application only on this computer.}
  \item{max_upload_mb}{Maximum size of an uploaded data file, in megabytes.}
  \item{...}{Further arguments passed to \code{\link[shiny]{runApp}}.}
}
\value{Called for its side effect of running the application; returns invisibly when the application is closed.}
\seealso{\code{\link{pcds_app}}, \code{\link{pcds_fit_cdm}}}
\examples{
if (interactive()) {
  run_pcds()
}
}
