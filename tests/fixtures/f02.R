set.seed(1); n <- 60
dat <- data.frame(id = 1:n, g = factor(rep(c("a","b","c"), each = 20)), x = round(rnorm(n, 50, 10), 1),
                  x1 = round(rnorm(n, 50, 10)), x2 = round(rnorm(n, 52, 10)), x3 = round(rnorm(n, 54, 10)))
dat$x[c(3, 9)] <- NA; dat$x[5] <- 99; dat$x1[7] <- 99
d1 <- dat[1:40, c("id", "x")]; d2 <- dat[41:60, c("id", "x")]; d1 <- rbind(d1, d2[0, ])
d3 <- data.frame(id = c(1:35, 61:65), z = rnorm(40))
d2 <- dat[41:60, c("id", "x")]
