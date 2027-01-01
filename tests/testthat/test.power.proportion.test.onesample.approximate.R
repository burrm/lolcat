context("One-sample proportion approximate power")

pow <- function(n, p0, p1, alternative = "two.sided", alpha = .05) {
  power.proportion.test.onesample.approximate(
    sample.size = n, null.hypothesis.proportion = p0,
    alternative.hypothesis.proportion = p1, alpha = alpha,
    alternative = alternative, details = FALSE)
}

test_that("two-sided power uses the null SE for cutoffs and the alternative SE for spread", {
  # Also given by G*Power 3.1.9.7, generic z test, two tails,
  # mu = (p1 - p0) / sqrt(p0 * (1 - p0) / n), sd = se_alt / se_null
  expect_equal(pow(12, .5, .9), 0.9118435, tolerance = 1e-6)
  expect_equal(pow(5, .5, .4), 0.0683096, tolerance = 1e-6)
})

test_that("two-sided power equals alpha when the null is true", {
  for (p in c(.1, .5, .8)) expect_equal(pow(50, p, p), .05)
})

test_that("two-sided power is the one-sided power at alpha/2 plus the far limb", {
  one <- pow(50, .5, .7, "greater", alpha = .025)
  far <- pnorm((-qnorm(.975) * .5 - sqrt(50) * .2) / sqrt(.7 * .3))
  expect_equal(pow(50, .5, .7), one + far)
})

test_that("the recommended sample size reaches the requested power", {
  for (p0 in c(.1, .3, .5, .9)) for (p1 in c(.05, .2, .6, .95)) {
    res <- sample.size.proportion.test.onesample.approximate(
      null.hypothesis.proportion = p0, alternative.hypothesis.proportion = p1,
      alpha = .05, beta = .1, alternative = "two.sided")
    expect_gte(res$power, .9)
  }
})

test_that("alternative proportions of 0 and 1 give a finite power", {
  expect_equal(pow(20, .5, 1), 1)
  expect_equal(pow(20, .5, 0), 1)
})

test_that("one-sided results are unchanged from 2.0.3", {
  expect_equal(pow(50, .5, .7, "greater"),
               pnorm((sqrt(50) * .2 - qnorm(.95) * .5) / sqrt(.7 * .3)))
  expect_true(is.na(pow(50, .5, .7, "less")))
})
