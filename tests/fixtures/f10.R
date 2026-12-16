set.seed(4); n <- 60
dat <- data.frame(id = 1:n, g = factor(rep(c("a","b"), each = 30)), y = round(rnorm(n, 70, 10), 1),
  x1 = round(rnorm(n, 50, 10)), x2 = round(rnorm(n, 53, 10)))
dat$y[5] <- NA; dat$x1[2] <- NA
