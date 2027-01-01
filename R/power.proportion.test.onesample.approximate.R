# -----------------------------------------------------------------------------
# power.proportion.test.onesample.approximate
#
# Normal-approximation power for a one-sample proportion z test.
#
#   Critical values use the null standard error,        sqrt(pi0 * (1 - pi0)).
#   Spread of the estimate under H1 uses the alternative, sqrt(pi1 * (1 - pi1)).
#
# Two-sided power is the sum of both rejection limbs:
#
#   mu    = sqrt(n) * |pi0 - pi1|
#   power = Phi((mu - z_{a/2} * se_null) / se_alt) +
#           Phi((-z_{a/2} * se_null - mu) / se_alt)
#
# Changed from 2.0.3, where the two-sided branch used the null standard error
# for both steps (a shifted normal with sd = 1). This is the same form as the
# one-sided branch below, sample.size.proportion.test.onesample.approximate,
# and power.proportion.test.twosample.approximate.
# -----------------------------------------------------------------------------
power.proportion.test.onesample.approximate <- function(
    sample.size, null.hypothesis.proportion, alternative.hypothesis.proportion,
    alpha = 0.05, alternative = c("two.sided", "less", "greater"), details = TRUE) {
  validate.htest.alternative(alternative = alternative)
  n <- sample.size
  p0 <- null.hypothesis.proportion
  p1 <- alternative.hypothesis.proportion
  se_null <- sqrt(p0 * (1 - p0))
  se_alt <- sqrt(p1 * (1 - p1))
  mu <- sqrt(n) * abs(p0 - p1)

  if (alternative[1] == "two.sided") {
    z_a <- qnorm(alpha / 2, lower.tail = FALSE)
    pow <- pnorm((mu - z_a * se_null) / se_alt) +
      pnorm((-z_a * se_null - mu) / se_alt)
  } else {
    z_alpha <- qnorm(alpha, lower.tail = FALSE)
    z_beta <- (mu - z_alpha * se_null) / se_alt
    pow <- pnorm(z_beta, lower.tail = TRUE)
    if (alternative[1] == "less" && p1 > p0) {
      pow <- NA
    } else if (alternative[1] == "greater" && p1 < p0) {
      pow <- NA
    }
  }
  if (details) {
    as.data.frame(list(
      test = "proportion", type = "one.sample", alternative = alternative[1],
      sample.size = sample.size, actual = sample.size,
      null.hypothesis.proportion = p0,
      alternative.hypothesis.proportion = p1,
      alpha = alpha, conf.level = 1 - alpha, beta = 1 - pow, power = pow
    ))
  } else {
    pow
  }
}
