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
