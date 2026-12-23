library(testthat)

# Test Cases
test_that("mdrw function calculates mdrw correctly", {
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

  # Call the mdrw function
  result <- mdrw(pop = pop,
                est = est,
                se = se,
                scaleval = scale,
                favourable_indicator = fav,
                reference_subgroup = ref)

  # Expected values
  expected_mdrw <- 7.2228465

  # Compare the calculated values with the expected values
  expect_equal(result$estimate, expected_mdrw, tolerance = 1e-4)
})

test_that("mdrw returns NA confidence intervals when se or scaleval is missing", {
  est <- c(10, 20, 30, 40)
  pop <- rep(100, 4)
  ref <- c(0, 0, 0, 1)
  scale <- rep(100, 4)

  expect_warning(
    res_no_se <- mdrw(est = est, pop = pop, scaleval = scale, reference_subgroup = ref),
    "Standard errors are missing"
  )
  expect_equal(res_no_se$estimate, 15)
  expect_true(is.na(res_no_se$lowerci))
  expect_true(is.na(res_no_se$upperci))

  expect_warning(
    res_no_scale <- mdrw(est = est, se = rep(1, 4), pop = pop, reference_subgroup = ref),
    "Indicator scale variable is missing"
  )
  expect_equal(res_no_scale$estimate, 15)
  expect_true(is.na(res_no_scale$lowerci))
  expect_true(is.na(res_no_scale$upperci))
})
