\name{pcds_nested_lrt}
\alias{pcds_nested_lrt}
\title{Likelihood ratio test for nested cognitive diagnosis models}
\description{
Compares a reduced model with a more general model fitted to the same data and
Q-matrix (for example DINA, DINO or A-CDM against G-DINA, or LLM against LCDM).
}
\usage{
pcds_nested_lrt(fit_reduced, fit_full)
}
\arguments{
  \item{fit_reduced, fit_full}{Fits from \code{\link{pcds_fit_cdm}}.}
}
\value{
A list with \code{valid}, \code{reduced_model}, \code{full_model},
\code{delta_G2}, \code{delta_df}, \code{p_value}, \code{decision} and
\code{caution}. If the models are not nested, \code{valid} is \code{FALSE}.
}
\details{
In the PCDStudio simulation study (see the "Validation and simulation"
vignette) the test rejected a true reduced model too often with low item
quality and small samples: at N = 500, 19 percent for DINA and 47 percent for
A-CDM against G-DINA, at a nominal 5 percent. When fewer than 1,000 examinees
are analyzed, \code{caution} carries a warning; confirm the choice with AIC,
BIC and substantive judgment.
}
\examples{
\donttest{
X <- read.csv(system.file("extdata", "fci_sphere.csv", package = "PCDStudio"))
Q <- read.csv(system.file("extdata", "fci_qmatrix_le2025.csv", package = "PCDStudio"),
              row.names = 1)[, 1:2]
X <- X[rowSums(X) > 0, ]
f1 <- pcds_fit_cdm(X, Q, model = "DINA", engine = "native")
f2 <- pcds_fit_cdm(X, Q, model = "G-DINA", engine = "native")
pcds_nested_lrt(f1, f2)[c("delta_G2", "delta_df", "p_value")]
}
}
