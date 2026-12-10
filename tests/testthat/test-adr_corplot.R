test_that("adr_corplot works on the crop dataset", {
  data_crop<-crop_data[,vapply(crop_data,is.numeric, logical(1))]
  out <- adr_corplot(data_crop, method= "pearson",na.rm=TRUE)
  expect_type(out,"list")
  expect_named(out, c("cor_mat","method","plot"))

  expect_true(is.matrix(out$cor_mat))
  expect_equal(dim(out$cor_mat), c(ncol(data_crop), ncol(data_crop)))
  expect_equal(out$method, "pearson")
})

test_that("adr_corplot given an error for non-numeric data",{
  bad_data <- data.frame(
    a = c(1,2,3,4),
    b = c("a","b","c","d")
  )
  expect_error(adr_corplot(bad_data), "All columns in the data must be numeric")
})
