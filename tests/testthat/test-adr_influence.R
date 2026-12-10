test_that("adr_influence returns a data frame (invisibly) with expected columns", {
  dat <- crop_data[, vapply(crop_data, is.numeric, logical(1))]
  fit <- lm(dat[[1]] ~ dat[[2]], data = dat)

  out <- adr_influence(fit)

  expect_true(is.data.frame(out))

  expect_named(out, c(
    "index", "residual", "std_residual", "leverage", "cooks_distance",
    "outlier", "high_leverage", "influential"
  ))

  expect_equal(nrow(out), length(stats::residuals(fit)))
  expect_equal(length(out$std_residual), length(stats::residuals(fit)))

  expect_type(out$outlier, "logical")
  expect_type(out$high_leverage, "logical")
  expect_type(out$influential, "logical")
})

test_that("adr_influence errors on non-lm input", {
  expect_error(adr_influence(1), "class 'lm'")
})
