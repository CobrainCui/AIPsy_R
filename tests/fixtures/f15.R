set.seed(15)
n <- 60
x <- round(rnorm(n, 10, 3), 2)
y <- round(20 + 2.5 * x + rnorm(n, 0, 4), 2)    # y 对 x 有明显线性关系，便于看出回归结果
dat <- data.frame(
  id = 1:n,
  x = x,
  y = y
)
dat$x[4] <- NA                                   # 造两个缺失，验证第 1 节的清理
dat$y[9] <- NA
