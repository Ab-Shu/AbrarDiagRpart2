test_that("adr_residuals returns the expected output", {

  dat <- crop_data[, vapply(crop_data, is.numeric, logical(1))]
  fit <- lm(dat[[1]] ~ dat[[2]], data = dat)

  out <- adr_residuals(fit,plots=FALSE)

  expect_type(out, "list")
  expect_named(out, c("summary_small", "cutoffs", "counts", "max_cooks", "max_leverage"))
})

test_that("adr_residuals given an error for non 'lm' input", {
  expect_error(adr_residuals(1), "class 'lm'")
})
