library(EnvStats)

# variance-covariance matrix for singly censored data agrees with the inverse information
neg.loglik <- function(theta, x, cen, lower) {
  -sum(dnorm(x[!cen], theta[1], theta[2], log = TRUE)) -
    sum(pnorm(x[cen], theta[1], theta[2], lower.tail = lower, log.p = TRUE))
}

z <- qnorm(ppoints(1000), mean = 3, sd = 2)
for (side in c("left", "right")) {
  T1 <- if (side == "left") 3 else 4
  cen <- if (side == "left") z < T1 else z > T1
  x <- ifelse(cen, T1, z)
  for (method in c("mle", "bcmle")) {
    fit <- enormCensored(x, cen, method = method, censoring.side = side,
      ci = TRUE, ci.method = "normal.approx")
    V <- solve(optimHess(fit$parameters, neg.loglik, x = x, cen = cen, lower = side == "left"))
    expect_equal(unname(fit$var.cov.params), unname(V), tolerance = 0.02)
    expect_equal(unname(diff(fit$interval$limits)), 2 * qnorm(0.975) * sqrt(V[1, 1]), tolerance = 0.02)
  }
}
