# ==============================================================
# 06 概率分布与抽样模拟
# ==============================================================
# 目录
#   1 d p q r 四类函数
#   2 正态分布：概率、临界值（分位数）
#   3 二项分布：概率、累积概率、区间概率
#   4 t 分布、F 分布：p 值和临界值
#   5 随机数与随机种子
#   6 模拟正态分布并叠加理论密度曲线
#   7 二项分布的形态（不同试验次数）
#   8 抽样分布与中心极限定理
#     8.1 replicate 重复抽样   8.2 用 for 循环（样本平均数 vs 样本中位数）   8.3 用矩阵一次抽完
#   9 模拟检验：虚无假设成立时的拒绝比例（第一类错误）、置信区间覆盖率
# 记号：m=平均数  s=标准差  n=样本量  size=试验次数  prob=成功概率  v=模拟抽出的数值  k=成功次数  i=循环计数  sz=每次循环用的试验次数
# 函数名 = 前缀 + 分布名：前缀 d 概率密度（离散变量是概率）、p 累积概率、q 由累积概率求分位数、r 随机数
#                      分布名 norm 正态、binom 二项、t、f
# ==============================================================


# ---- 1 四类函数 ----
dnorm(0)                                        # 标准正态在 0 处的概率密度
pnorm(1.96)                                     # 累积概率 P(Z ≤ 1.96)，默认左尾
qnorm(0.975)                                    # 累积概率 0.975 对应的 Z 值
rnorm(3)                                        # 3 个标准正态随机数


# ---- 2 正态分布 ----
pnorm(85, mean = 80, sd = 10)                          # P(X ≤ 85)，左尾
#   mean = 总体平均数  sd = 总体标准差
#   lower.tail = FALSE 改取右尾概率
pnorm(85, mean = 80, sd = 10, lower.tail = FALSE)      # P(X > 85)，右尾（也可写 1 - pnorm(...)）
pnorm(90, mean = 80, sd = 10) - pnorm(70, mean = 80, sd = 10)   # P(70 < X < 90) 区间概率
pnorm(-abs(2.1)) * 2                                   # 双侧概率：Z = 2.1 时的双尾概率
qnorm(0.05, mean = 100, sd = 20)                       # 左边占 5% 的分界值
qnorm(0.05, mean = 100, sd = 20, lower.tail = FALSE)   # 右边占 5% 的分界值
qnorm(c(0.025, 0.975))                                 # 双侧 α = 0.05 的临界值（-1.96 和 1.96）
(85 - 80) / 10                                         # 标准化：Z = (X - 平均数) / 标准差


# ---- 3 二项分布 ----
dbinom(3, size = 6, prob = 0.6)                        # P(X = 3)
#   size = 试验次数  prob = 每次试验的成功概率
dbinom(0:6, size = 6, prob = 0.6)                      # X = 0 到 6 各自的概率
pbinom(4, size = 6, prob = 0.6)                        # P(X ≤ 4)
pbinom(3, size = 6, prob = 0.6, lower.tail = FALSE)    # P(X > 3) = P(X ≥ 4)
pbinom(4, size = 6, prob = 0.6) - pbinom(3, size = 6, prob = 0.6)   # P(X = 4) 用累积概率相减；区间 P(a ≤ X ≤ b) = pbinom(b) - pbinom(a - 1)
qbinom(0.5, size = 6, prob = 0.6)                      # 累积概率 0.5 对应的成功次数
6 * 0.6                                                # 二项分布的平均数 n×p
sqrt(6 * 0.6 * 0.4)                                    # 标准差 sqrt(n×p×q)


# ---- 4 t 分布、F 分布 ----
qt(0.975, df = 20)                                     # t 分布双侧 α = 0.05 的临界值
#   df = 自由度  df1 df2 = 分子、分母自由度
qt(0.05, df = 49)                                      # 左侧单侧 α = 0.05 的临界值
pt(-2.5, df = 49)                                      # 左尾概率；右尾 pt(2.5, df = 49, lower.tail = FALSE)
2 * pt(-abs(2.5), df = 49)                             # 双侧 p 值
qf(0.95, df1 = 3, df2 = 96)                            # F 分布 α = 0.05 的临界值（df1 处理间自由度，df2 处理内自由度）
pf(20.73, df1 = 3, df2 = 96, lower.tail = FALSE)       # F 值对应的 p 值（F 检验只看右尾）


# ---- 5 随机数与随机种子 ----
set.seed(1234)                                         # 固定随机种子，同样的代码得到同样的随机数；放在抽样语句之前
rnorm(n = 10, mean = 100, sd = 15)                     # 从 N(100, 15²) 抽 10 个
#   n = 要抽的个数  mean sd = 抽自哪个正态总体
rbinom(n = 10, size = 20, prob = 0.5)                  # 10 个随机数，每个是 20 次试验中成功的次数
sample(1:100, size = 5)                                # 无放回抽 5 个


# ---- 6 模拟正态分布并叠加理论密度曲线 ----
library(ggplot2)
set.seed(123)
sim <- data.frame(v = rnorm(10000))   # sim：模拟抽出的 10000 个数，v 是这一列的列名，下面 aes(x = v) 用它
ggplot(sim, aes(x = v)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40, fill = "gray80", color = "gray20") +   # 纵轴用概率密度，面积合计为 1
  stat_function(fun = dnorm, args = list(mean = 0, sd = 1))                                     # 理论曲线：fun 是密度函数，args 传参数
#   bins = 直方图分成多少格


# ---- 7 二项分布的形态 ----
bin1 <- data.frame(k = 0:10, prob = dbinom(0:10, size = 10, prob = 0.3))   # bin1：成功次数 k 与对应概率 prob 两列，画条形图用
ggplot(bin1, aes(x = k, y = prob)) + geom_col() + labs(x = "成功次数", y = "概率")   # 离散分布用条形图
# 比较不同试验次数（成功概率不变）：先算每个 size 的概率，合并，再 facet_wrap 分成并排小图
bin3 <- do.call(rbind, lapply(c(10, 30, 100), function(sz)   # bin3：三个试验次数各自的成功次数与概率，合并成一张长表
  data.frame(size = sz, k = 0:sz, prob = dbinom(0:sz, size = sz, prob = 0.3))))
#   sz = 这一轮循环用的试验次数
ggplot(bin3, aes(x = k, y = prob)) + geom_col() +
  facet_wrap(~ size, ncol = 3, scales = "free_x") +      # scales = "free_x" 每个小图横轴独立
#   ncol = 每行放几个小图
  labs(x = "成功次数", y = "概率")


# ---- 8 抽样分布与中心极限定理 ----
# 8.1 replicate(次数, 表达式)：把表达式重复执行，结果装进向量
set.seed(123)
smean <- replicate(5000, mean(rbinom(n = 30, size = 10, prob = 0.3)))   # 从二项总体 B(10, 0.3) 抽 30 个，求平均，重复 5000 次；smean：5000 个样本平均数，后面 mean()、sd()、hist() 都用它
mean(smean)                                            # 样本平均数的平均 ≈ 总体平均数 10 × 0.3 = 3
sd(smean)                                              # 样本平均数的标准差 = 标准误，理论值 sqrt(10 × 0.3 × 0.7) / sqrt(30)
hist(smean, main = "")
# 不同样本量并排比较（样本量 n 变化，试验次数 size 固定为 10）
csim <- data.frame(n = factor(rep(c(10, 30, 100), each = 5000)),   # csim：三种样本量各 5000 个样本平均数，n 列是样本量（因子），v 列是样本平均数
                   v = c(replicate(5000, mean(rbinom(10, 10, 0.3))),
                         replicate(5000, mean(rbinom(30, 10, 0.3))),
                         replicate(5000, mean(rbinom(100, 10, 0.3)))))
ggplot(csim, aes(x = v)) + geom_histogram(bins = 40, color = "white") + facet_wrap(~ n, ncol = 3)

# 8.2 for 循环：先建空向量（numeric(次数) 生成全 0 的向量），再逐次填入
set.seed(123)
mean_val <- numeric(10000)   # mean_val：10000 个样本平均数，循环里逐次填入
md_val <- numeric(10000)   # md_val：10000 个样本中位数，循环里逐次填入
for (i in 1:10000) {   # i：第几次抽样，1 到 10000
  temp <- rnorm(n = 100, mean = 200, sd = 20)          # 抽一个样本；temp：这一次抽出的 100 个数
  mean_val[i] <- mean(temp)                            # 样本平均数
  md_val[i] <- median(temp)                            # 样本中位数
}
sd(mean_val)                                           # 点估计的有效性：比较各自抽样分布的方差/标准差，越小越有效
sd(md_val)
library(tidyr)
samp <- data.frame(mean_val, md_val)   # samp：平均数、中位数两列的宽格式数据框
samp_long <- pivot_longer(samp, cols = everything(), names_to = "type", values_to = "val")   # 长格式，方便画在同一张图里；samp_long：type 列存统计量名称，val 列存数值
#   cols = 要转长的列  names_to = 新列存原列名
#   values_to = 新列存数值
ggplot(samp_long, aes(x = val)) +
  geom_histogram(binwidth = 1, boundary = 200, color = "white") +
  facet_wrap(~ type, ncol = 2) +
  labs(x = "样本平均数 / 样本中位数", y = "频数")

# 8.3 用矩阵一次抽完：每行是一个样本（共 1000 个样本，每个样本量 100）
set.seed(123)
samples <- matrix(rnorm(1000 * 100, mean = 300, sd = 25), ncol = 100)   # samples：1000 行 100 列的矩阵，每行是一个样本
#   ncol = 矩阵的列数，这里等于每个样本的人数
smean <- rowMeans(samples)                             # 每个样本的平均数；这里 smean 被重新赋值成 1000 个样本平均数
smd <- apply(samples, 1, median)                       # 每个样本的中位数；smd：1000 个样本中位数，apply 的 1 表示按行算
sd(smean)
sd(smd)


# ---- 9 模拟检验 ----
# 9.1 虚无假设成立时重复抽样做 Z 检验：拒绝的比例应接近 α（第一类错误率）
set.seed(123)
z_crit <- qnorm(0.01, lower.tail = FALSE)              # 右侧单侧 α = 0.01 的临界值；z_crit：临界值，后面拿它和 Z 值比
z_values <- replicate(2000, (mean(rnorm(n = 30, mean = 500, sd = 60)) - 500) / (60 / sqrt(30)))   # 每次的 Z 值；z_values：2000 次抽样各自算出的 Z 值
mean(z_values > z_crit)                                # Z 超过临界值的比例，应接近 0.01
sum(z_values > z_crit)                                 # 次数

# 9.2 置信区间的覆盖率：重复抽样，看区间包含总体平均数的比例，应接近 95%
set.seed(123)
cover <- replicate(1000, {   # cover：1000 次里区间有没有包含总体平均数（TRUE/FALSE），sum() 数次数、mean() 算覆盖率
  smp <- rnorm(n = 100, mean = 300, sd = 25)   # smp：这一次抽出的 100 个数
  se <- sd(smp) / sqrt(100)   # se：样本平均数的标准误（用样本标准差估）
  lo <- mean(smp) - qt(0.975, df = 99) * se   # lo：区间下限
  hi <- mean(smp) + qt(0.975, df = 99) * se   # hi：区间上限
  lo <= 300 & 300 <= hi                                # 总体平均数 300 是否在区间里
})
sum(cover)                                             # 覆盖次数
mean(cover)                                            # 覆盖率 = 覆盖次数 / 总次数
