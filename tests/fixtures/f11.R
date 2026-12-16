set.seed(5); n <- 80
dat <- data.frame(id = 1:n, g = rep(1:4, each = 20), y = round(rnorm(n, 40, 7) + rep(c(0, -5, -5, -12), each = 20), 1),
  x1 = rnorm(n, 40), x2 = rnorm(n, 42), x3 = rnorm(n, 45))
