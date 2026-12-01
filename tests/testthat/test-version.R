test_that("grw_version returns a package_version", {
  expect_s3_class(grw_version(), "package_version")
})
