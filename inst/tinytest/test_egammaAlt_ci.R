library(EnvStats)

# egamma() and egammaAlt() give the same confidence interval for the mean
x <- c(3.1, 5.4, 2.2, 8.9, 4.7, 6.3, 1.8, 7.5, 3.9, 12.4)
for (ci.method in c("normal.approx", "profile.likelihood", "chisq.approx", "chisq.adj")) {
  for (ci.type in c("two-sided", "lower", "upper")) {
    expect_equal(
      egammaAlt(x, ci = TRUE, ci.method = ci.method, ci.type = ci.type)$interval,
      egamma(x, ci = TRUE, ci.method = ci.method, ci.type = ci.type)$interval)
  }
}
