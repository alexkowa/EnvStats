library(EnvStats)

# observation i is drawn with the i-th value of each (recycled) parameter
set.seed(1)
odd <- c(TRUE, FALSE)
values <- function(x) list(sort(unique(round(x[odd]))), sort(unique(round(x[!odd]))))

expect_equal(values(rnormMix(200, c(1, 2), 1e-6, c(11, 12), 1e-6)), list(c(1, 11), c(2, 12)))
expect_equal(values(log(rlnormMix(200, c(1, 2), 1e-6, c(11, 12), 1e-6))), list(c(1, 11), c(2, 12)))
expect_equal(values(rlnormMixAlt(200, c(1, 2), 1e-6, c(11, 12), 1e-6)), list(c(1, 11), c(2, 12)))
expect_equal(values(rzmnorm(200, c(1, 2), 1e-6)), list(c(0, 1), c(0, 2)))
expect_equal(values(log(pmax(rzmlnorm(200, c(1, 2), 1e-6), 1))), list(c(0, 1), c(0, 2)))
expect_equal(values(rzmlnormAlt(200, c(1, 2), 1e-6)), list(c(0, 1), c(0, 2)))

expect_equal(length(revd(4, location = c(1, 2), scale = c(1, 2))), 4)
expect_error(revd(2, scale = c(1, 0)), "must be positive")
