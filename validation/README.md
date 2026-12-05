# Validation scripts

Scripts that produced the result files in `inst/validation` and the tables of the
"Validation and simulation" vignette. This folder is not part of the installed package.

- `benchmark/`: native engine against CDM (log-likelihoods, item probabilities,
  classifications) and against GDINA (standard errors). These scripts were run during
  development, before the code was packaged: they load the engine file from a
  project folder set at the top of each script (`PCDS_DIR`).
- `simulation/`: Study 1 (`study1_run.R`) and Study 2 (`study2_run.R`), both using the
  installed package; `summarize_all.R` writes the tables. `sim_core.R` holds the data
  generation and scoring functions.
- `fci_example/`: the FCI analysis. Set `FOLDER_ANALISIS` and `ENGINE_DEFAULT` at the top
  of `fci_analysis.R`, run it, then run `fci_extra.R`. The data are in `inst/extdata`.
