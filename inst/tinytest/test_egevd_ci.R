library(EnvStats)

# the observed information agrees with the numerical Hessian of the log-likelihood
neg.loglik <- function(theta, x) -sum(log(dgevd(x, theta[1], theta[2], theta[3])))
half.width <- function(x, param, information) {
  limits <- egevd(x, ci = TRUE, ci.parameter = param, information = information)$interval$limits
  unname(diff(limits)) / 2
}

for (shape in c(0.2, -0.2)) {
  x <- qgevd(ppoints(500), location = 3, scale = 2, shape = shape)
  V <- solve(optimHess(egevd(x)$parameters, neg.loglik, x = x, control = list(ndeps = rep(1e-4, 3))))
  for (param in c("location", "scale", "shape")) {
    observed <- half.width(x, param, "observed")
    expect_equal(observed, qt(0.975, 498) * sqrt(V[param, param]), tolerance = 1e-3)
    expect_equal(observed, half.width(x, param, "expected"), tolerance = 0.1)
  }
}
