\name{pcds_app}
\alias{pcds_app}
\title{Build the PCDS Shiny application object}
\description{
Returns the PCDS application as a \code{shiny.appobj}, for deployment on a
Shiny server or for automated testing. Most users should call \code{\link{run_pcds}}.
}
\usage{
pcds_app()
}
\value{A \code{shiny.appobj}.}
\examples{
app <- pcds_app()
class(app)
}
