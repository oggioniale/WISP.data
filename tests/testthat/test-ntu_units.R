library(testthat)
library(httptest2)

# Test: NTU units is registered
test_that("NTU unit is registered", {
  expect_s3_class(units::set_units(1, "NTU"), "units")
})