library(infercalcR)

if (requireNamespace("geepack", quietly = TRUE) &&
    requireNamespace("testthat", quietly = TRUE)) {
  fixture <- readRDS(system.file("methods", "synthetic-baseline.rds",
                                package = "infercalcR"))[["gee_logistic_exchangeable"]]
  run <- function() do.call(infercalcR:::.obs_gee_logistic_exchangeable_analyse,
                            fixture$arguments)
  original <- geepack::geeglm
  check_warning <- function(condition, expected) {
    testthat::local_mocked_bindings(geeglm = function(...) {
      warning(condition)
      do.call(original, list(...))
    }, .package = "geepack")
    result <- run()
    stopifnot(identical(result$status, expected))
    if (expected == "ok") {
      stopifnot(isTRUE(all.equal(result, fixture$expected, tolerance = 1e-12)))
    } else {
      stopifnot(is.null(result$p_value), length(result$warnings) > 0L)
    }
  }
  notice <- function(component) structure(list(
    message = "Backend model.extract() deprecation", call = NULL,
    old = "passing a bare name as 'component' to model.extract()",
    new = paste0('the string "', component, '"'), package = NULL
  ), class = c("deprecatedWarning", "warning", "condition"))
  for (component in c("id", "waves")) check_warning(notice(component), "ok")
  check_warning(notice("unrecognized"), "not_applicable")
  check_warning(simpleWarning("Synthetic numerical warning"), "not_applicable")
  cat("PASS known backend notices and conservative numerical warning handling\n")
} else {
  cat("SKIP optional geepack warning checks\n")
}
