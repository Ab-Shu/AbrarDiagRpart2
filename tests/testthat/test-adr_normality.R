test_that("adr_normality returns expected output", {

  dat <- crop_data[, vapply(crop_data, is.numeric, logical(1))]
  fit <- lm(dat[[1]] ~ dat[[2]], data = dat)

  out <- adr_normality(fit)

  expect_type(out, "list")
  expect_named(out, c("shapiro", "skewness", "kurtosis"))
})
test_that("adr_normality given an error on non-lm input", {
  expect_error(adr_normality(1), "class 'lm'")
})
