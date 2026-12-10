test_that("adr_vif returns expected output", {

  x <- crop_data[, vapply(crop_data, is.numeric, logical(1))]

  out <- adr_vif(x)

  expect_type(out, "list")
  expect_named(out, c("vif", "r2", "eigen_values", "condition_index"))
  expect_equal(length(out$vif), ncol(x))
})
test_that("adr_vif errors when less than two predictors are provided", {

  x <- crop_data[, sapply(crop_data, is.numeric)]
  x1 <- x[, 1, drop = FALSE]

  expect_error(adr_vif(x1), "At least two predictors")
})
test_that("adr_vif gives an error when non-numeric predictors are included", {
  dat_bad <- data.frame(a = 1:5, b = c("x", "y", "z", "w", "v"))
  expect_error(adr_vif(dat_bad), "must be numeric")
})
