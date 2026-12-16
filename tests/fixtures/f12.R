set.seed(6); n <- 40
b <- rnorm(n, 0, 6)
dat <- data.frame(id = 1:n, x1 = round(35 + b + rnorm(n, 0, 3), 1), x2 = round(32 + b + rnorm(n, 0, 3), 1), x3 = round(31 + b + rnorm(n, 0, 3), 1))
