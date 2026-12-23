library(testthat)

# Test Cases
test_that("mdbw function calculates mdbw correctly", {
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

  # Call the mdbw function
  result <- mdbw(pop = pop,
                est = est,
                se = se,
                scaleval = scale,
                favourable_indicator = fav)

  # Expected values
  expected_mdbw <- 16.293156
  expected_se <- NA

  # Compare the calculated values with the expected values
  expect_equal(result$estimate, expected_mdbw, tolerance = 1e-4)
})

test_that("mdbw returns NA confidence intervals when se or scaleval is missing", {
  est <- c(10, 20, 30, 40)
  pop <- rep(100, 4)
  fav <- rep(1, 4)
  scale <- rep(100, 4)

  expect_warning(
    res_no_se <- mdbw(est = est, pop = pop, favourable_indicator = fav, scaleval = scale),
    "Standard errors are missing"
  )
  expect_equal(res_no_se$estimate, 15)
  expect_true(is.na(res_no_se$lowerci))
  expect_true(is.na(res_no_se$upperci))

  expect_warning(
    res_no_scale <- mdbw(est = est, se = rep(1, 4), pop = pop, favourable_indicator = fav),
    "Indicator scale variable is missing"
  )
  expect_equal(res_no_scale$estimate, 15)
  expect_true(is.na(res_no_scale$lowerci))
  expect_true(is.na(res_no_scale$upperci))
})
