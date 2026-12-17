# ==============================================================
# 10 效应量与统计检验力
# ==============================================================
# 目录
#   1 数据格式：长格式还是宽格式
#   2 效应量
#     2.1 Cohen's d（单样本 / 独立样本 / 配对样本）   2.2 手算 d   2.3 变异解释比例 R²
#     （方差分析的效应量 η²、Cohen's f 见 11、12 号文件）
#   3 t 检验的统计检验力与样本量规划（pwr.t.test）
#     3.1 已知样本量 → 检验力   3.2 已知目标检验力 → 样本量   3.3 单样本 / 配对 / 单侧
#     3.4 两组人数不等（pwr.t2n.test）   3.5 考虑流失   3.6 检验力曲线
#     （方差分析的检验力见 11、12 号文件）
#   4 报告写法（填空模板）
# 记号：dat=数据框  y=因变量（数值）  g=分组变量（恰好两个水平的因子）  x1 x2=同一批人的第一次、第二次测量  m1 m2=两组平均数  s1 s2=两组标准差  n1 n2=两组人数  d=效应量 Cohen's d  n=样本量
# 效应量参考：d 小 0.2、中 0.5、大 0.8
# ==============================================================


# ---- 1 数据格式 ----
# 独立样本：长格式（y 一列、g 一列，公式写 y ~ g）
# 配对样本：宽格式（x1、x2 两列，每行同一个人，写 effectsize::cohens_d(dat$x2, dat$x1, paired = TRUE)）
# 转换办法见 02 号文件 4


# ---- 2 效应量 ----
# 2.1 Cohen's d（effectsize 包默认只打 2 位小数，要求三位小数时外面加 print(..., digits = 3)）
library(effectsize)
print(effectsize::cohens_d(dat$y, mu = 530), digits = 3)                      # 单样本：mu 是虚无假设的总体平均数
# 【查冲突】cohens_d 被 rstatix 盖住
# 写 effectsize::cohens_d()
print(effectsize::cohens_d(y ~ g, data = dat), digits = 3)                    # 独立样本：默认用合并标准差（假定方差齐性），d = 第一个水平 − 第二个水平
print(effectsize::cohens_d(y ~ g, data = dat, pooled_sd = FALSE), digits = 3) # 方差齐性不成立时：不合并标准差
print(effectsize::cohens_d(y ~ g, data = dat, ci = 0.99), digits = 3)         # 换置信区间的水平（默认 0.95）
print(effectsize::cohens_d(dat$x2, dat$x1, paired = TRUE), digits = 3)        # 配对样本：宽格式的两列
# 结果里的 Cohens_d 是效应量，CI_low、CI_high 是 d 的置信区间（不是平均数差的区间）
res <- effectsize::cohens_d(y ~ g, data = dat)                                # res：d 和它的置信区间，res$Cohens_d 取数值
res$Cohens_d                                                                  # 取出数值；res$CI_low、res$CI_high

# 2.2 手算 d
m1 <- 538.7; m2 <- 536.8; s1 <- 99.3; s2 <- 93.6; n1 <- 248; n2 <- 246   # 两组的平均数、标准差、人数，按题目给的数改
sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))   # sp：合并标准差，手算独立样本 d 时做分母
(m1 - m2) / sp                                              # 独立样本：d = 平均数差 / 合并标准差
(mean(dat$y, na.rm = TRUE) - 530) / sd(dat$y, na.rm = TRUE) # 单样本：d = (平均数 - μ0) / 标准差
D <- dat$x2 - dat$x1                                        # D：每个人的差值（第二次减第一次），算配对 d 用
mean(D, na.rm = TRUE) / sd(D, na.rm = TRUE)                 # 配对：d = 差值平均数 / 差值标准差

# 2.3 变异解释比例 R² = t² / (t² + df)
tt <- t.test(y ~ g, data = dat, var.equal = TRUE)           # tt：t 检验结果，tt$statistic 是 t 值，tt$parameter 是自由度
as.numeric(tt$statistic^2 / (tt$statistic^2 + tt$parameter))   # t 值和自由度取自 t.test 的结果
# 不要把 Cohen's d 的置信区间、平均数差的置信区间、R² 混在一起


# ---- 3 t 检验的统计检验力与样本量规划 ----
library(pwr)
# pwr.t.test(n, d, sig.level, power, type, alternative)：n 样本量、d 效应量、sig.level 显著性水平 α、power 检验力
# 给定其中三个，把要求的那个设为 NULL（或不写），函数算出来
# type："one.sample" 单样本、"two.sample" 独立样本、"paired" 配对样本
# 独立样本的 n 是每组人数；单样本、配对样本的 n 是人数（对子数）
# 3.1 已知样本量 → 检验力
pwr.t.test(n = 50, d = 0.5, sig.level = 0.05, power = NULL, type = "two.sample", alternative = "two.sided")

# 3.2 已知目标检验力 → 样本量
res <- pwr.t.test(d = 0.5, sig.level = 0.05, power = 0.80, type = "two.sample", alternative = "two.sided")   # res：样本量规划结果，res$n 是每组人数
res
ceiling(res$n)                                              # 每组人数向上取整
2 * ceiling(res$n)                                          # 两组一共（先取整，再乘组数）
pwr.t.test(d = 0.5, sig.level = 0.05, power = 0.90, type = "two.sample")    # 目标检验力提高到 0.90
pwr.t.test(d = 0.67 * 0.8, sig.level = 0.05, power = 0.80, type = "two.sample")   # 效应量缩小到 0.8 倍

# 3.3 单样本、配对样本、单侧检验
pwr.t.test(d = 0.5, sig.level = 0.05, power = 0.80, type = "one.sample")
pwr.t.test(d = 0.5, sig.level = 0.05, power = 0.80, type = "paired")
pwr.t.test(d = 0.5, sig.level = 0.05, power = 0.80, type = "two.sample", alternative = "greater")   # 单侧："greater" / "less"
pwr.t.test(n = 50, sig.level = 0.05, power = 0.80, type = "two.sample")     # 反过来求能检出的最小 d

# 3.4 两组人数不等：已知一组 n1，求另一组 n2（pwr.t2n.test）
# n1 n2 = 两组各自的人数，求哪个就把哪个设成 NULL
# d、sig.level、power 同 pwr.t.test
pwr.t2n.test(n1 = 40, n2 = NULL, d = 0.5, sig.level = 0.05, power = 0.80)
pwr.t2n.test(n1 = 40, n2 = 60, d = 0.5, sig.level = 0.05, power = NULL)    # 已知两组人数求检验力

# 3.5 考虑流失：先得到向上取整的有效人数，再除以 (1 - 流失率) 并再次向上取整
ceiling(ceiling(res$n) / (1 - 0.15))                        # 每组，预计流失 15%
2 * ceiling(ceiling(res$n) / (1 - 0.15))                    # 总招募人数

# 3.6 检验力随每组样本量变化的曲线（标出达到 0.80、0.90 的样本量）
library(ggplot2)
d <- 0.67                                                    # d：预估的效应量，按研究假设或已有研究给定
n_seq <- 5:80                                               # 每组样本量的取值范围
# k = sapply 依次取到的每组样本量
power_val <- sapply(n_seq, function(k) pwr.t.test(d = d, n = k, sig.level = 0.05, type = "two.sample")$power)   # power_val：每个样本量对应的检验力
power_dat <- data.frame(n = n_seq, power = power_val)       # power_dat：样本量与检验力的数据框，画曲线用
n_80 <- power_dat$n[power_dat$power >= 0.80][1]             # 第一次达到 0.80 的样本量
n_90 <- power_dat$n[power_dat$power >= 0.90][1]             # 第一次达到 0.90 的样本量
p_80 <- power_dat$power[power_dat$n == n_80]                # n_80 对应的检验力
p_90 <- power_dat$power[power_dat$n == n_90]                # n_90 对应的检验力
ggplot(power_dat, aes(x = n, y = power)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = c(0.80, 0.90), linetype = "dashed") +            # 目标检验力参考线
  annotate("point", x = n_80, y = p_80, size = 3.5) +                      # 标出两个点
  annotate("point", x = n_90, y = p_90, size = 3.5) +
  annotate("text", x = n_80, y = p_80 + 0.04, label = paste0("n = ", n_80)) +
  annotate("text", x = n_90, y = p_90 + 0.04, label = paste0("n = ", n_90)) +
  scale_x_continuous(breaks = seq(5, 80, by = 5)) +                        # 题目若要求 5 到 120、每隔 5 标刻度，把 n_seq 改 5:120、这里改 seq(5, 120, by = 5)
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
  labs(x = "每组样本量", y = "统计检验力") +
  theme_classic()


# ---- 4 报告写法（填空模板）----
# 【报告：单样本 Cohen's d】
#   y 的平均数与题目给定的总体平均数相差 [d] 个标准差，Cohen's d = [d]，95% CI [下限, 上限]，属于[小/中/大]效应。
#   效应量参考：d 小 0.2、中 0.5、大 0.8。
# 提醒：d 的置信区间不是平均数差的置信区间，两者不要混。
# 【报告：独立样本 Cohen's d】
#   依据 g 分组，两组 y 的平均数相差 [d] 个标准差，Cohen's d = [d]，95% CI [下限, 上限]，属于[小/中/大]效应。
#   方差齐性不成立时写：按不合并标准差计算，Cohen's d = [d]，95% CI [下限, 上限]。
# 提醒：默认用合并标准差；这样写要求 g 恰好两个水平。
# 【报告：配对样本 Cohen's d】
#   两次测量差值的平均数为 [均值]，差值平均数是差值标准差的 [d] 倍，Cohen's d = [d]，95% CI [下限, 上限]，属于[小/中/大]效应。
# 提醒：差值的标准差用每个人的差值算，不是两次标准差相减；差值方向按题目写。
# 【报告：变异解释比例 R²】
#   g 能解释 y 的变异的 [百分比]%，R² = [R²]，属于[小/中/大]效应。
#   不显著：现有样本没有提供充分证据认为 g 能解释 y 的变异，R² = [R²]。
# 提醒：R² = t² / (t² + df)；R²、d 的置信区间、平均数差的置信区间是三个不同的东西。
# 【报告：检验力与样本量规划】
#   依据 g 分组做独立样本 t 检验，预计效应量 d = [d]、显著性水平 α = [α]、目标检验力 [power]，每组至少需要 [n] 人，两组共 [2n] 人。
#   考虑 [流失率] 的流失后，每组需要招募 [n] 人，两组共 [总人数] 人。
#   已知样本量时写：每组 [n] 人时检验力为 [power]。
# 提醒：pwr.t.test(type = "two.sample") 给的 n 是每组人数，先向上取整，再做流失调整，再算总人数；d 是预估值时由研究假设或已有研究给定。
