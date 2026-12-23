library(testthat)

# Test Cases
test_that("mdru function calculates mdru correctly", {
  # Create sample data
  ## Non-ordered
  set.seed(123)
  pop <- round(rnorm(25, 1000, 300))
  est <- rbinom(25, 1000, .065)
  se <- rbinom(25, 100, .045)
  ordered <- rep(0, 25)
  fav <- rep(1, 25)
  scale <- rep(100, 25)
  ref <- rep(0, 25)
  ref[sample(25, 1)] <- 1

  # Call the mdru function
  result <- mdru(pop = pop,
                est = est,
                se = se,
                scaleval = scale,
                favourable_indicator = fav,
                reference_subgroup = ref)

  # Expected values
  expected_mdru <- 7.2399998

  # Compare the calculated values with the expected values
  expect_equal(result$estimate, expected_mdru, tolerance = 1e-4)
})

test_that("mdru returns NA confidence intervals when se or scaleval is missing", {
  est <- c(10, 20, 30, 40)
  ref <- c(0, 0, 0, 1)
  scale <- rep(100, 4)

  expect_warning(
    res_no_se <- mdru(est = est, scaleval = scale, reference_subgroup = ref),
    "Standard errors are missing"
  )
  expect_equal(res_no_se$estimate, 15)
  expect_true(is.na(res_no_se$lowerci))
  expect_true(is.na(res_no_se$upperci))

  expect_warning(
    res_no_scale <- mdru(est = est, se = rep(1, 4), reference_subgroup = ref),
    "Indicator scale variable is missing"
  )
  expect_equal(res_no_scale$estimate, 15)
  expect_true(is.na(res_no_scale$lowerci))
  expect_true(is.na(res_no_scale$upperci))
})
