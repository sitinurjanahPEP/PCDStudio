# PCDStudio: Physics Cognitive Diagnostic Studio
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24855011.svg)](https://doi.org/10.5281/zenodo.24855011)

Web version (no installation needed): https://pcdstudio.shinyapps.io/PCDStudio/

PCDStudio is an R package with a Shiny application that guides researchers and
teachers through a complete cognitive diagnostic assessment workflow:

1. response data screening,
2. attribute specification,
3. Q-matrix development and empirical validation,
4. estimation of six cognitive diagnosis models (DINA, DINO, G-DINA, A-CDM, LLM, LCDM),
5. model and item evaluation,
6. individual diagnostic reports with English/Indonesian interpretation,
7. replication materials.

## Installation

```r
# install.packages("remotes")
remotes::install_github("sitinurjanahPEP/PCDStudio", dependencies = TRUE)
```

## Usage

```r
library(PCDStudio)
run_pcds()                      # opens the application in the browser

# estimation from code
fit <- pcds_fit_cdm(X, Q, model = "G-DINA")              # GDINA engine
fit2 <- pcds_fit_cdm(X, Q, model = "G-DINA", engine = "native", n_starts = 10)
```

Example templates for response data and Q-matrices:
`system.file("extdata", package = "PCDStudio")`.

## Estimation engines

Models are estimated with the GDINA package (Ma & de la Torre, 2020) by
default. PCDStudio also contains an independent marginal maximum likelihood EM
engine (`engine = "native"`), which reproduces GDINA estimates on the ECPE data
and on simulated data for all six models (log-likelihood within 0.01, item
probabilities within 0.001, classification agreement at least 99.8%) and adds
multiple starting values for data with many latent classes.
