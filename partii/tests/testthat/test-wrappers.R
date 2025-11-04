library(ggplot2)

test_that("height_weight_test returns list", {
  data(project2025)
  res <- height_weight_test(project2025)
  expect_type(res, "list")
  expect_true("p_value" %in% names(res))
})

test_that("gender_height_test works", {
  data(project2025)
  res <- gender_height_test(project2025)
  expect_true(res$decision %in% c("Reject H0", "Fail to reject H0"))
})

test_that("gender_activity_test works", {
  data(project2025)
  res <- gender_activity_test(project2025)
  expect_true("p_value" %in% names(res))
})
