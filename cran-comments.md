## Submission

This is a new submission.

## R CMD check results

0 errors | 0 warnings | 1 note

* "New submission" (CRAN incoming feasibility).

## Test environments

* Windows 11 x64, R 4.6.1 (local)
* Ubuntu Linux, R 4.5.3 (local)
* win-builder, R-devel

## Notes for the reviewers

* The package bundles MathJax 3.2.1 (Apache License 2.0) in inst/app/www/mathjax so
  that formulas render in the 'shiny' application without an internet connection.
  The MathJax Consortium is listed as contributor and copyright holder in
  Authors@R, and the licence is recorded in inst/COPYRIGHTS.
* inst/extdata/fci_sphere.csv is a published data set released under CC BY 4.0;
  its source and licence are recorded in inst/COPYRIGHTS.
* Examples that fit models are wrapped in \donttest{} because each takes about
  0.5 seconds; run_pcds() is wrapped in if (interactive()).
