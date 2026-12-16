set.seed(14)
n <- 60
x <- round(rnorm(n, 50, 10), 1)
y <- round(0.6 * x + rnorm(n, 0, 8), 1)      # y 和 x 有正相关，便于看出结果
dat <- data.frame(
  id = 1:n,
  x = x,
  y = y,
  g = rep(c("甲", "乙"), each = n / 2),        # 真正的二分变量（文字水平）
  h = rep(c(0, 1), times = n / 2),             # 另一个二分变量（0/1）
  q1 = sample(1:6, n, TRUE),                   # 等级题目：1–4 有效，5–6 是缺失编码
  q2 = sample(1:6, n, TRUE),
  x1 = round(rnorm(n, 10, 2), 1),
  x2 = round(rnorm(n, 10, 2), 1),
  x3 = round(rnorm(n, 10, 2), 1)
)
dat$x[3] <- NA                                  # 造两个缺失，验证第 1 节的清理
dat$y[5] <- NA
