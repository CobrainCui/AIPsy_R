set.seed(3); n <- 60
dat <- data.frame(id = 1:n, g = factor(rep(c("a","b","c"), each = 20)), h = factor(sample(c("m","f"), n, TRUE)),
  y = round(rnorm(n, 60, 15)), x = round(rnorm(n, 50, 10)), x1 = round(rnorm(n, 50, 10)), x2 = round(rnorm(n, 52, 10)), x3 = round(rnorm(n, 54, 10)))
dat$y[c(4, 9)] <- NA; dat$x1[3] <- NA
