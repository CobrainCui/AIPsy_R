set.seed(2); n <- 60
dat <- data.frame(id = 1:n, g = sample(1:5, n, TRUE), h = sample(1:5, n, TRUE), r = sample(1:3, n, TRUE),
  k = sample(c("低","中","高"), n, TRUE), x = round(rnorm(n, 60, 15)), y = round(rnorm(n, 60, 15)),
  x1 = round(rnorm(n, 50, 10)), x2 = round(rnorm(n, 52, 10)),
  s1 = sample(1:5, n, TRUE), s2 = sample(1:5, n, TRUE), s3 = sample(1:5, n, TRUE), s4 = sample(1:5, n, TRUE))
dat$h[3] <- NA; dat$y[4] <- NA; dat$s1[5] <- NA; dat$s3[5] <- NA; dat$s2[8] <- NA; dat$x[6] <- NA
