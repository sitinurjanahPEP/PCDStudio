# PCDStudio 1.1.1

* Preparation for CRAN: functions that set a random seed now restore the user's
  random number stream on exit; graphical parameters and the working directory are
  restored on exit; shorter package title.

# PCDStudio 1.1.0

* Two vignettes: "Getting started with PCDStudio" (a complete scripted analysis of
  the bundled FCI example) and "Validation and simulation" (agreement with CDM and
  GDINA, and two simulation studies).
* New exported functions for scripted analyses: `pcds_qmatrix_advanced_diagnostics()`,
  `pcds_empirical_qval()`, `pcds_classification_uncertainty()` and `pcds_nested_lrt()`.
* Example data: Force Concept Inventory responses from the SPHERE data set (CC BY 4.0)
  and the Q-matrix of Le et al. (2025), in `inst/extdata`.
* Validation result files in `inst/validation`.
* GDINA engine: per-iteration console output is suppressed.

# PCDStudio 1.0.3

* GDINA engine: convergence is now read correctly. `GDINA::extract(fit, "convergence")`
  returns a logical value; earlier versions expected an integer code and therefore
  labelled every GDINA fit as "not converged". Estimates were never affected.

# PCDStudio 1.0.2

* Report generator: the data-preparation paragraph is now computed from the data
  (missing data, zero and perfect scores, zero-variance items, duplicated non-zero
  patterns). Earlier versions printed a fixed sentence stating that no anomalies
  were found, whatever the data contained.
* Report generator: the abstract now states the estimated pattern-level
  classification accuracy from the fit, in place of a fixed sentence claiming high
  accuracy.

# PCDStudio 1.0.1

* Empirical Q-matrix validation (PVAF) with the native engine was not
  functional: it computed PVAF from model-implied probabilities that already
  follow the current Q-matrix, so no item could ever be flagged, and it showed
  an invented PVAF value for flagged items. It now follows de la Torre and Chiu
  (2016), using the empirical success probabilities of the latent classes
  weighted by the class proportions. (With the GDINA engine, `GDINA::Qval()`
  is used as before.)
* Native-engine fits now store the Q-matrix and the response data, which the
  validation needs.
* The nested likelihood ratio test now adds a caution when N < 1000, based on
  the PCDStudio simulation study (inflated Type I error with small samples and
  low item quality).

# PCDStudio 1.0.0

First release as an installable R package (previously distributed as the
stand-alone "PCDS Research Edition" Shiny application).

## Packaging

* The application now starts with `run_pcds()` on Windows, macOS and Linux;
  the Windows-only launchers are no longer needed.
* Model estimation is available from code through `pcds_fit_cdm()`.
* `GDINA` is a required dependency and the default estimation engine.

## Estimation engine (validated against GDINA and CDM)

* Convergence: the former rule stopped EM after about 26 iterations while
  reporting convergence; EM now stops when both the parameter change and the
  absolute log-likelihood change are small (defaults: `tol = 1e-6`,
  `max_iter = 5000`).
* A-CDM and LLM: exact maximum-likelihood M-steps (constrained / bounded),
  replacing least-squares and clipped updates that could decrease the
  log-likelihood.
* DINA/DINO: constrained ML monotonicity adjustment; starting values inside the
  model space; probability bounds of 1e-4 (as in GDINA).
* Default estimator is now `"mle"`; `"regularized"` remains available.
* New `n_starts` argument (and interface option) for multiple EM starts, with a
  warning when there are fewer than 20 examinees per latent class.
* GDINA adapter: examinee classifications now use the estimated latent-class
  proportions (previously a uniform prior); LLM and LCDM are mapped to GDINA's
  `"LLM"` and `"logitGDINA"` models (previously LLM returned the A-CDM solution
  and LCDM fell back to the native engine).
* Item tables: `P_Min`/`P_Max` are P(X = 1) for the groups mastering none / all
  required attributes, consistent with their standard errors. Standard errors
  are labelled as item-parameter OPG standard errors (equal to GDINA
  `SE.type = 2`).
* Generated reproduction scripts use the corrected GDINA model mapping.

## Application

* The "Save / Load .pcds" and "New Session" buttons and the Overview
  "jump to stage" control called a function that does not exist
  (`updateNavsetPillList()`), so they stopped the session with an error; they
  now use `bslib::nav_select()`.
