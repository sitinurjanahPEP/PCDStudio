\name{pcds_qmatrix_advanced_diagnostics}
\alias{pcds_qmatrix_advanced_diagnostics}
\title{Structural diagnostics for a Q-matrix}
\description{
Checks whether each attribute is measured by a single-attribute item
(completeness; Chiu, Douglas, & Li, 2009) and summarizes item complexity and
Q-matrix density. Run it before estimation: when an attribute is not
identified, examinees can be split between profiles that the data cannot tell
apart.
}
\usage{
pcds_qmatrix_advanced_diagnostics(Q, item_names = NULL, attr_names = NULL)
}
\arguments{
  \item{Q}{Binary Q-matrix, items in rows and attributes in columns.}
  \item{item_names, attr_names}{Optional names; by default the dimnames of \code{Q}.}
}
\value{
A list with \code{is_identifiable} (logical), \code{identifiability_table}
(one row per attribute), \code{complexity_table}, \code{density},
\code{mean_attributes_per_item}, \code{items_total} and \code{attributes_total}.
}
\references{
Chiu, C.-Y., Douglas, J. A., & Li, X. (2009). Cluster analysis for cognitive
diagnosis: Theory and applications. \emph{Psychometrika, 74}(4), 633--665.
}
\examples{
Q <- read.csv(system.file("extdata", "fci_qmatrix_le2025.csv", package = "PCDStudio"),
              row.names = 1)
pcds_qmatrix_advanced_diagnostics(Q)$is_identifiable
}
