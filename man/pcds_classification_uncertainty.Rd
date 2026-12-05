\name{pcds_classification_uncertainty}
\alias{pcds_classification_uncertainty}
\title{Classification accuracy and uncertainty}
\description{
Computes model-based estimates of pattern-level and attribute-level
classification accuracy (Wang, Song, Chen, Meng, & Ding, 2015) and, for each
examinee, the maximum posterior probability, the margin to the second most
likely profile and the normalized posterior entropy.
}
\usage{
pcds_classification_uncertainty(fit)
}
\arguments{
  \item{fit}{A fit from \code{\link{pcds_fit_cdm}}.}
}
\value{
A list with \code{summary} (data frame of indices), \code{attribute_accuracy},
\code{person_uncertainty}, \code{tau_pattern}, \code{mean_entropy} and
\code{n_uncertain} (examinees whose maximum posterior probability is below .50).
}
\details{
High accuracy can reflect a sample in which most examinees share one easily
recognized profile; read it together with the latent class proportions.
}
\references{
Wang, W., Song, L., Chen, P., Meng, Y., & Ding, S. (2015). Attribute-level and
pattern-level classification consistency and accuracy indices for cognitive
diagnostic assessment. \emph{Journal of Educational Measurement, 52}(4), 457--476.
}
\examples{
\donttest{
X <- read.csv(system.file("extdata", "fci_sphere.csv", package = "PCDStudio"))
Q <- read.csv(system.file("extdata", "fci_qmatrix_le2025.csv", package = "PCDStudio"),
              row.names = 1)[, 1:2]
fit <- pcds_fit_cdm(X[rowSums(X) > 0, ], Q, model = "DINA", engine = "native")
pcds_classification_uncertainty(fit)$tau_pattern
}
}
