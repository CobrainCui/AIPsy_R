# 生成一份「练习用模拟数据」：完全随机生成，不来自任何真实研究或老师的数据集。
# 结构仿照课程机考常见题型：多种缺失码、反向题、分组变量、前后测、三组以上分组。
# 运行：Rscript make_synthetic_data.R  → 生成 ../data-synthetic/practice_survey.csv

set.seed(20261123)
n <- 90

dept   <- sample(1:3, n, replace = TRUE, prob = c(0.4, 0.4, 0.2))  # 1=研发 2=市场 3=行政
gender <- sample(1:2, n, replace = TRUE)                           # 1=男 2=女
age    <- round(rnorm(n, 35, 9))
tenure <- pmax(0, round(age - 22 - abs(rnorm(n, 0, 4))))
salary <- round(rnorm(n, 9000 + 250 * tenure, 2500), -1)

likert <- function(mu) pmin(5, pmax(1, round(rnorm(n, mu, 0.9))))
stress1 <- likert(3.2); stress2 <- likert(2.8); stress3 <- likert(3.1); stress4 <- likert(2.9)
support1 <- likert(3.5); support2 <- likert(3.3); support3 <- likert(3.6); support4 <- likert(3.4)

overtime <- round(rexp(n, 1 / 6))
absent   <- rpois(n, 4)
perform  <- pmin(10, pmax(1, round(rnorm(n, 6.5 + 0.4 * (dept == 2) - 0.5 * (dept == 3), 1.6))))

# 前后测（配对样本用）
pre  <- round(rnorm(n, 12, 3))
post <- round(pre - rnorm(n, 1.5, 2.5))

# 缺失码：age/salary/量表题 用 0；absent 用 999
put_missing <- function(x, k, code) { x[sample(seq_along(x), k)] <- code; x }
age      <- put_missing(age, 2, 0)
salary   <- put_missing(salary, 3, 0)
stress1  <- put_missing(stress1, 1, 0)
stress2  <- put_missing(stress2, 2, 0)
support2 <- put_missing(support2, 1, 0)
absent   <- put_missing(absent, 2, 999)

dat <- data.frame(id = 1:n, dept, gender, age, tenure, salary,
                  stress1, stress2, stress3, stress4,
                  support1, support2, support3, support4,
                  overtime, absent, perform, pre, post)

out <- file.path("..", "data-synthetic", "practice_survey.csv")
write.csv(dat, out, row.names = FALSE)
cat("已生成", out, "\n")
