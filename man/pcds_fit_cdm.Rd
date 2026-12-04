\name{pcds_fit_cdm}
\alias{pcds_fit_cdm}
\title{Estimate a cognitive diagnosis model}
\description{
Fits one of six cognitive diagnosis models by marginal maximum likelihood and
returns a standardized result object. By default (\code{engine = "auto"}) the
model is estimated with the \pkg{GDINA} package; \code{engine = "native"} uses
the PCDS reference EM engine, which reproduces \pkg{GDINA} estimates (see
Details) and supports multiple starting values.
}
\usage{
pcds_fit_cdm(dat, Q, model = c("DINA", "DINO", "G-DINA", "A-CDM", "LLM", "LCDM"),
             engine = c("auto", "GDINA", "native"), max_iter = 5000, tol = 1e-6,
             seed = 2026, estimator = c("mle", "regularized"),
             conv_crit = c("both", "relative_loglik", "param_change"),
             start_values = NULL, n_starts = 1)
}
\arguments{
  \item{dat}{Binary (0/1) response matrix or data frame, examinees in rows and items in columns. Missing responses (\code{NA}) are allowed.}
  \item{Q}{Binary Q-matrix with one row per item and one column per attribute.}
  \item{model}{Model to estimate. \code{"LCDM"} is the saturated log-linear (logit-link) model; \code{"LLM"} is the additive logit model.}
  \item{engine}{\code{"auto"} uses \pkg{GDINA} when it is installed, \code{"GDINA"} requires it, \code{"native"} uses the PCDS reference EM engine.}
  \item{max_iter}{Maximum number of EM iterations.}
  \item{tol}{Convergence tolerance on the maximum absolute parameter change.}
  \item{seed}{Random seed (used for the random starts of the native engine).}
  \item{estimator}{Native engine only: \code{"mle"} (default) or \code{"regularized"} (posterior mode under a Beta(1.05, 1.05) prior on item probabilities).}
  \item{conv_crit}{Native engine only. \code{"both"} (default) requires the parameter change to fall below \code{tol} and the absolute log-likelihood change below \code{1e-4}.}
  \item{start_values}{Native engine only: optional list with elements \code{P_matrix} (latent classes by items) and \code{class_probabilities}.}
  \item{n_starts}{Native engine only: number of EM starts. Values above 1 add random starts (and, for A-CDM, a least-squares start path); the solution with the highest log-likelihood is returned.}
}
\details{
The native engine was validated against \pkg{GDINA} (version 2.9) and \pkg{CDM}
(version 8.3) on the ECPE data and on simulated data for all six models: the
log-likelihoods agreed within 0.01, item response probabilities within 0.001,
and the classifications of examinees agreed for at least 99.8 percent.
Its standard errors for item parameters equal those of \pkg{GDINA} with
\code{SE.type = 2}; they do not include uncertainty in the latent-class
proportions.

When the number of latent classes (\eqn{2^K}) is large relative to the sample
size, the likelihood can have several local maxima. The native engine then
adds a note to \code{diagnostic_notes}; use \code{n_starts >= 10}.
}
\value{
An object of class \code{pcds_model_fit}: a list that includes \code{logLik},
\code{deviance}, \code{AIC}, \code{BIC}, \code{npar}, \code{converged},
\code{n_iter}, \code{P_matrix} (success probability for each latent class and
item), \code{class_probabilities}, \code{patterns} (attribute patterns, in the
row order of \code{P_matrix}), \code{posterior}, \code{map} and \code{mp}
(examinee classifications and marginal mastery probabilities),
\code{item_params}, \code{engine}, and, for the native engine,
\code{multistart} and \code{diagnostic_notes}.
}
\references{
Ma, W., & de la Torre, J. (2020). GDINA: An R package for cognitive diagnosis modeling. \emph{Journal of Statistical Software, 93}(14), 1--26. \doi{10.18637/jss.v093.i14}
}
\examples{
set.seed(1)
Q <- rbind(diag(3), c(1, 1, 0), c(0, 1, 1), c(1, 0, 1))
alpha <- matrix(rbinom(300 * 3, 1, 0.5), 300, 3)
eta <- (alpha \%*\% t(Q)) == matrix(rowSums(Q), 300, nrow(Q), byrow = TRUE)
X <- matrix(rbinom(length(eta), 1, ifelse(eta, 0.85, 0.15)), 300, nrow(Q))
fit <- pcds_fit_cdm(X, Q, model = "DINA", engine = "native")
fit$logLik
head(fit$item_params[, c("Item", "Guessing", "Slipping")])
}
