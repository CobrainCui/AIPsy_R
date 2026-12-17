# ==============================================================
# 09 参数估计：置信区间
# ==============================================================
# 目录
#   1 数据格式：长格式还是宽格式
#   2 点估计与标准误
#   3 区间估计（置信区间）
#     3.1 单样本平均数   3.2 两个独立样本的平均数差   3.3 两个相关样本的差值   3.4 换置信水平
#   4 带置信区间的图
#     4.1 条形图 + 误差棒（手算区间）   4.2 stat_summary 自动算区间
#     4.3 重复测量的折线图 + 误差棒   4.4 配对差值的区间图
#   5 报告写法（填空模板）
# 记号：dat=数据框  y=数值变量  g=分组变量（因子）  x1 x2=同一批人的第一次、第二次测量  m=样本平均数  s=样本标准差  n=样本量  s0=已知的总体标准差  n1 n2=两组人数  m1 m2=两组平均数  s1 s2=两组标准差  D=每人两次测量的差值  dat_long=长格式数据框  time=测量时间列  score=测量数值列
# 总体方差（标准差）未知时，不论样本大小，都用 t 分布（qt），不能直接用 1.96
# 置信区间的惯例写法是中括号 [下限, 上限]；只要求区间估计时，不要说做了 t 检验、不要写虚无假设
# 置信区间覆盖率的模拟见 06 号文件 9.2
# ==============================================================


# ---- 1 数据格式 ----
# 独立样本的区间、画分组条形图 → 长格式（y 一列、g 一列）
# 相关样本的区间（t.test(x2, x1, paired = TRUE)）→ 宽格式（x1、x2 两列）；画重复测量折线图 → 长格式
# 转换办法见本文件 4.3 或 02 号文件 4


# ---- 2 点估计与标准误 ----
n <- sum(!is.na(dat$y))   # n：y 的有效人数（不算缺失）
m <- mean(dat$y, na.rm = TRUE)                         # 平均数的点估计；m：样本平均数
s <- sd(dat$y, na.rm = TRUE)   # s：样本标准差
s / sqrt(n)                                            # 样本平均数的估计标准误 = s / sqrt(n)


# ---- 3 区间估计 ----
# 3.1 单样本平均数的置信区间
t.test(dat$y, conf.level = 0.95)$conf.int              # 直接给出区间（σ 未知）
# 手算：区间 = 平均数 ± 临界值 × 标准误
se <- s / sqrt(n)   # se：样本平均数的估计标准误
t_crit <- qt(0.975, df = n - 1)                        # 95% 双侧：qt(0.975)；99%：qt(0.995)；即 1 - α/2；t_crit：t 临界值
#   df = 自由度，单样本是 n - 1
c(下限 = m - t_crit * se, 上限 = m + t_crit * se)
# 总体标准差已知（s0）时用 Z：
s0 <- 10   # s0：已知的总体标准差（按题目改）
z_crit <- qnorm(0.975)   # z_crit：Z 临界值
c(下限 = m - z_crit * s0 / sqrt(n), 上限 = m + z_crit * s0 / sqrt(n))

# 3.2 两个独立样本的平均数差（第一个水平 − 第二个水平）的置信区间
t.test(y ~ g, data = dat, var.equal = TRUE)$conf.int   # 方差齐性成立
t.test(y ~ g, data = dat, var.equal = FALSE)$conf.int  # 不成立（Welch）
# 手算（方差齐性成立）：n1 n2 两组人数，m1 m2 平均数，s1 s2 标准差
n1 <- 30; n2 <- 30; m1 <- 538.7; m2 <- 536.8; s1 <- 99.3; s2 <- 93.6   # n1 n2 m1 m2 s1 s2：题目给的两组人数、平均数、标准差
sp2 <- ((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2)    # 合并方差；sp2：合并方差
se_d <- sqrt(sp2 * (1 / n1 + 1 / n2))                          # 平均数差的标准误；se_d：平均数差的标准误
(m1 - m2) + c(-1, 1) * qt(0.975, df = n1 + n2 - 2) * se_d      # 下限、上限

# 3.3 两个相关样本：差值（第二次 − 第一次）的置信区间
t.test(dat$x2, dat$x1, paired = TRUE)$conf.int

# 3.4 换置信水平：conf.level 填 1 - α，如 α = 0.01 → 0.99
t.test(dat$y, conf.level = 0.99)$conf.int


# ---- 4 带置信区间的图 ----
library(tidyverse)
# 4.1 各组平均数的条形图 + 95% 置信区间误差棒（手算区间）
stats <- dat %>%   # stats：各组的汇总表，M 平均数、SD 标准差、N 人数、SE 标准误、ci_lower 与 ci_upper 区间上下限
  filter(!is.na(y), !is.na(g)) %>%
  group_by(g) %>%
  summarise(M = mean(y), SD = sd(y), N = n(), SE = SD / sqrt(N),
            ci_lower = M - qt(0.975, df = N - 1) * SE,
            ci_upper = M + qt(0.975, df = N - 1) * SE, .groups = "drop") %>%
  as.data.frame()                                      # 转普通数据框，查看 stats 时展开完整小数
ggplot(stats, aes(x = g, y = M)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2) +
#   ymin ymax = 误差棒的下端和上端
#   width = 误差棒两端横线的宽度
  labs(x = "组别", y = "平均数")

# 4.2 用 stat_summary 自动算：fun 得到一个汇总值（如 mean）；fun.data 得到平均数和区间上下限（一个数据框）
#     mean_cl_normal 来自 Hmisc 包（不用 library，装了就行），给出基于 t 分布的 95% 置信区间
ggplot(dat, aes(x = g, y = y)) +
  stat_summary(fun = "mean", geom = "col", width = 0.6) +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.2) +
  labs(x = "组别", y = "平均数")

# 4.3 重复测量：各时间点平均数的折线图 + 95% 置信区间
#     要长格式：宽格式（x1 x2）→ 长格式（time 一列、score 一列）
dat_long <- pivot_longer(dat, cols = c(x1, x2), names_to = "time", values_to = "score")   # dat_long：长格式数据框，time 是测量时间列，score 是数值列
#   cols = 要转长的列  names_to = 新列存原列名
#   values_to = 新列存数值
dat_long$time <- factor(dat_long$time, levels = c("x1", "x2"), labels = c("第一次", "第二次"))   # 明确水平顺序和显示名；levels 写原来的列名，labels 写图上显示的名字
ggplot(dat_long, aes(x = time, y = score, group = 1)) +
  stat_summary(geom = "line", fun = "mean", linewidth = 1.2) +
  stat_summary(geom = "point", fun = "mean", size = 4) +
  stat_summary(geom = "errorbar", fun.data = mean_cl_normal, width = 0.1) +
  labs(x = "测量时间", y = "平均数")

# 4.4 配对差值的区间图：每个人的差值（灰点）+ 差值平均数和 95% 置信区间
dat$D <- dat$x2 - dat$x1   # D：新列，每人的差值（第二次 − 第一次）
res <- t.test(dat$x2, dat$x1, paired = TRUE)   # res：配对 t 检验结果，res$estimate 是差值平均数，res$conf.int 是差值的 95% 置信区间
ggplot(dat, aes(x = "", y = D)) +
  geom_jitter(width = 0.1, height = 0, alpha = 0.5, size = 2, color = "gray40") +
  annotate("point", x = "", y = res$estimate, size = 5) +
  annotate("errorbar", x = "", ymin = res$conf.int[1], ymax = res$conf.int[2], width = 0.2, linewidth = 1) +
  labs(x = NULL, y = "差值（第二次 - 第一次）")


# ---- 5 报告写法（填空模板）----
# 【报告：单样本平均数的置信区间】
#   y 的样本平均数为 [m]，标准差为 [s]，有效人数 n = [n]，平均数的 95% 置信区间为 [下限, 上限]。
#   总体标准差已知为 [s0] 时：y 的平均数的 95% 置信区间为 [下限, 上限]（用 Z 临界值）。
# 提醒：总体方差未知时不论样本大小都用 t 统计量，不能直接用 1.96；置信区间惯例写成中括号 [下限, 上限]。
# 【报告：两个独立样本平均数差的置信区间】
#   依据 g 分组，两组 y 的平均数分别为 [m1] 和 [m2]，平均数差（第一个水平减第二个水平）的 95% 置信区间为 [下限, 上限]。
#   方差齐性成立时用合并方差算出的区间；方差不齐时用 Welch 检验给出的区间。
# 提醒：区间包含 0 时写「现有样本没有提供充分证据认为两组平均数存在差异」，不要写「接受两组相等」。
# 【报告：配对差值的置信区间】
#   两次测量的差值（第二次减第一次）平均数为 [均值]，有效配对数为 [n]，差值平均数的 95% 置信区间为 [下限, 上限]。
# 提醒：差值的标准差用每个人的差值算，不是两次标准差相减；差值方向按题目写。
# 【报告：换置信水平】
#   α = [α] 时置信水平取 [1 - α]，y 的平均数的 [置信水平] 置信区间为 [下限, 上限]。
# 提醒：conf.level 填 1 - α，如 α = 0.01 填 0.99；区间变宽不代表结果更显著。
# 【报告：估计标准误】
#   y 的样本平均数的估计标准误为 [se]（s / sqrt(n)）；标准误越小，点估计越有效。
# 提醒：比较两个点估计的有效性要比较各自抽样分布的标准误，不能只看箱线图（箱线图反映的是四分位距）。
# 提醒：只要求区间估计时不要说做了 t 检验，也不要写虚无假设和备择假设。
