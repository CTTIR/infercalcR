# infercalcR 0.1.0

* Logistic GEE models recognize R 4.7's two known `model.extract()`
  deprecation notices from older 'geepack' releases. Numerical warnings,
  convergence failures and correlation boundaries still prevent inference.

* Numerical regression checks accommodate the improved Fisher exact-test
  estimate and interval precision in R 4.7 while retaining strict checks
  against the running R version and the frozen p-value.

* Every classed condition the package raises now inherits from
  `infercalcR_error`, as the conditions of the diagnostic and exact-test
  functions already did, so `tryCatch(..., infercalcR_error = )` catches all of
  them. Argument checks of a few low-level helpers (for example `ig_status()`)
  still signal plain errors without a package class.

* Add a package help page (`?infercalcR`) and list it on the documentation
  site; the README gains status badges and a "Quick start" heading.
* The vignettes print the descriptive summary, the classification metrics and
  the exact-test tables within the page width, so the columns of these tables
  no longer wrap onto a separate block.

* `describe_data()` counts an explicit NA factor level (as created by
  `addNA()`) as missing. It previously returned NA counts with status `ok`.

* `as_inference()` for fitted models rejects classes that extend `lm` or `glm`
  with their own summary (`aov`, multivariate `mlm`, `MASS::rlm`, ...) as
  unsupported. An `aov` fit previously returned every coefficient as "aliased"
  and the others failed with an unrelated contract error. A saturated fit (no
  residual degrees of freedom) now returns its coefficients with explicit NA
  standard errors, tests and intervals and status `undefined` instead of
  failing. Converted rows no longer carry row names from the coefficient table.
* `as_inference()` for `htest` objects accepts a bare `NA` for unknown `n` and
  `n_excluded`, as its error message already stated.

* Errors raised inside a method now name the method. `run_inference()` reports
  omitted required arguments as an `infercalcR_invalid_input` condition that
  lists them (previously "argument ... is missing, with no default"). Any other
  error from a method keeps its classes and message, gains the prefix
  `"Method <method_id>: "` and additionally inherits from
  `infercalcR_method_error`. The error for unknown method arguments lists the
  accepted ones. `parallel_analysis()` and `predict_inference()` report errors
  of their procedures in the same way.
* `method_spec()` objects gain a print method showing the method identity and
  settings.

* The GPL-provenance audit is complete: all 69 methods are recorded as
  `clear` in `inst/methods/provenance.csv` (wrappers around exported functions
  or original implementations; no code adapted from GPL sources).

* Compute the rank-sum probability-of-superiority denominator in double
  precision. Groups with more than 2^31-1 pairwise comparisons previously
  produced missing descriptive effects through integer overflow.

* Thirteen methods gain a reference engine. `method_spec(engine =
  "reference")` computes them with the validated original (the function
  DescrTab2 uses, Exact for Boschloo's test, or the established package);
  `engine = "base"` stays the default. The originals are optional, and a
  missing original is an error, never a silent fallback. Both engines are
  benchmarked on the originals' help-page examples, and
  `inst/methods/provenance.csv` records each method's source, original and
  literature reference.
* `anova_repeated_one_way_gg` treats a within-subject residual below the
  numerical resolution of the inputs as zero. An exactly additive occasion
  pattern previously left platform-dependent rounding residue and could
  return a meaningless F test instead of "not applicable".
* The README and every vignette now acknowledge and cite DescrTab2
  (Institute of Medical Biometry, Heidelberg University), which deeply
  inspired the suite, the Methodenberatung pages of the University of
  Zurich and G*Power; the README also cites R and the packages used.
* First CRAN submission.
* Add three vignettes: getting started, diagnostic accuracy and classifier
  metrics, and exact tests for two-by-two tables. A pkgdown documentation
  site is published at <https://cttir.github.io/infercalcR/>.
* The maintainer address is now raban.heller@uni-ulm.de.
* DESCRIPTION gains a fuller Description with a reference for Boschloo's
  test, and declares `Language: en-US`; `inst/WORDLIST` records the
  technical terms used in the documentation.
* `parallel_analysis()` and `predict_inference()` gain runnable examples.
* The GitHub Actions check matrix adds R-devel and R oldrel-1 on Linux.
* Add a CTTIR v5 hex logo in the statistical inference colour shared with
  the other inference packages; `tools/branding/render.R` draws it in R.
* Introduce common finalised result/accessor contracts, explicit method
  specifications, descriptive summaries and declared-family p-value adjustment.
* Extract Boschloo, classifier, distribution and calculator engines from
  inferguidR while preserving historical numerical and identity contracts.
* Promote 68 executable analysis procedures and three callable helpers to
  production adapters with explicit optional backends and preserved scope.
* Add installed base-R contract, numerical, semantic, mapping and regression
  tests; retain existing numerical coverage during the suite transition.
