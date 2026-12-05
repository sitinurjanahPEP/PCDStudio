\name{pcds_empirical_qval}
\alias{pcds_empirical_qval}
\title{Empirical Q-matrix validation (PVAF)}
\description{
Applies the general method of empirical Q-matrix validation of de la Torre and
Chiu (2016). For each item, the q-vector chosen is the simplest one whose
proportion of variance accounted for (PVAF) reaches \code{eps}. Items whose
chosen q-vector differs from the specified one are flagged for expert review.
}
\usage{
pcds_empirical_qval(fit, eps = 0.95, Q = NULL, X = NULL)
}
\arguments{
  \item{fit}{A G-DINA fit from \code{\link{pcds_fit_cdm}}. With the \pkg{GDINA}
    engine the computation is done by \code{GDINA::Qval}; otherwise by the native
    implementation.}
  \item{eps}{PVAF cutoff.}
  \item{Q, X}{Q-matrix and response data. Needed only for fits that do not store them.}
}
\value{
A list with \code{engine}, \code{eps}, \code{original_Q}, \code{suggested_Q},
\code{flagged_items}, \code{n_flagged}, and an item table
(\code{evaluation_table} from the native implementation, \code{pvaf_table} from
\code{GDINA::Qval}).
}
\details{
Suggestions are evidence for review, not automatic revisions. With few
attributes that are strongly related, the data carry little information to
separate attributes and the method tends to suggest more complex q-vectors.
}
\references{
de la Torre, J., & Chiu, C.-Y. (2016). A general method of empirical Q-matrix
validation. \emph{Psychometrika, 81}(2), 253--273.
}
\examples{
\donttest{
X <- read.csv(system.file("extdata", "fci_sphere.csv", package = "PCDStudio"))
Q <- read.csv(system.file("extdata", "fci_qmatrix_le2025.csv", package = "PCDStudio"),
              row.names = 1)[, 1:2]
X <- X[rowSums(X) > 0, ]
fit <- pcds_fit_cdm(X, Q, model = "G-DINA", engine = "native")
pcds_empirical_qval(fit, Q = Q, X = X)$n_flagged
}
}
