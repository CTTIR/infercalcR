## Submission

This is a new submission: infercalcR 0.1.0.

## Test environments

* Linux, Ubuntu 26.04.1 LTS x86_64, R 4.6.2: full
  `R CMD check --as-cran`, 17 December 2026.
* The exact same source archive on Linux R-devel
  (2026-12-15 r91104): full `R CMD check --as-cran`, 17 December 2026.
* Both local checks include examples, tests, all three vignettes and the
  PDF/HTML manuals, with `NOT_CRAN` unset and `INFER_SUITE_FULL=true`.
  The full mode also runs the retained testthat regression lane, live
  optional-backend comparisons, Monte Carlo and lme4 fixtures.
* Native Windows/macOS and additional Linux-version checks of this revision
  run separately in GitHub Actions. Earlier win-builder results from
  17 November 2026 checked a previous revision and do not validate this one.

## R CMD check results

On both current local environments:

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE

  New submission.

No misspelling or invalid-link diagnostics were reported in these checks.
The release-R tests took approximately 63 seconds, including the full
regression lane. Portability diagnostics also completed on both checked
installations; the regression tests enforce the numerical acceptance rules.

## Changes relevant to portability

* Fisher exact-test estimates and intervals are checked against the running
  R version at the original strict tolerance, accommodating R 4.7's improved
  root convergence. Frozen p-values and all other result fields remain
  checked. Negative tests reject deliberate estimate, interval and p-value
  changes.
* Two precisely identified R 4.7 deprecation notices from older geepack
  versions no longer invalidate an otherwise valid GEE fit. Unknown and
  numerical warnings still prevent inference; regression tests exercise
  both accepted and rejected warning cases.

## Notes

* Optional back ends are declared in Suggests and used conditionally through
  `requireNamespace()`. Procedures requiring an unavailable back end fail
  explicitly, and the relevant optional tests skip.
* The vignettes use synthetic data only. Chunks requiring digest or jsonlite
  run only when those packages are installed.
