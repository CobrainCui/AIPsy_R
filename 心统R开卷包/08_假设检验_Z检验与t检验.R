# ==============================================================
# 08 假设检验：Z 检验与 t 检验
# ==============================================================
# 目录
#   1 数据格式：长格式还是宽格式
#   2 两个独立样本（不同的人）→ 独立样本 t 检验
#     2.1 描述统计   2.2 方差齐性检验   2.3 等方差 / Welch   2.4 差值方向、顺序   2.5 两个向量的写法
#   3 两个相关样本（同一批人测两次）→ 配对样本 t 检验（相关样本 t 检验）
#     3.1 差值   3.2 检验   3.3 长格式转宽格式
#   4 单样本
#     4.1 总体标准差未知 → 单样本 t 检验（t.test；只给平均数、标准差、样本量时手算）
#     4.2 总体标准差已知 → Z 检验（ZTest；手算 p 值法、临界值法）
#   5 取出结果里的数值
#
# 使用提示：每小段代码后面紧跟【输出怎么看】和【报告怎么写】，照着控制台抄数填空即可
# 记号：dat=数据框  y=数值变量  g=分组变量（两个水平的因子）  x1 x2=同一批人的第一次、第二次测量
#       id=被试编号  m0=虚无假设的总体平均数  s=已知的总体标准差  n=样本量  m=样本平均数
#       D=每人两次测量的差值  dat_long=长格式数据框  dat_wide=宽格式数据框  time=测量时间列  score=测量数值列
# 判断：p 值和 α 比（p ≤ α 拒绝虚无假设）；或者检验统计量和临界值比（落在拒绝域拒绝）。两种方法不要混着比
# ==============================================================


# ---- 1 数据格式 ----
# 长格式（long format）：每个被试每次测量占一行。独立样本 t 检验用长格式：一列数值 y，一列分组 g
# 宽格式（wide format）：每个被试只占一行，每次测量各占一列。配对样本 t 检验用宽格式：x1 是第一次、x2 是第二次
# 转换的办法见 02 号文件 4，也可以看本文件 3.3


# ---- 2 两个独立样本 ----
# 要求长格式：y 是数值，g 是两个水平的因子（不是因子先 dat$g <- factor(dat$g)，见 03 号文件）

# 2.1 描述统计
table(dat$g)                                           # 各组人数（有缺失时用 table(dat$g[!is.na(dat$y)]) 得到有效人数）
aggregate(y ~ g, data = dat, FUN = function(v) round(mean(v), 3))   # 各组平均数，保留 3 位小数（不舍入直接写 FUN = mean）
aggregate(y ~ g, data = dat, FUN = function(v) round(sd(v), 3))     # 各组标准差，保留 3 位小数（不舍入直接写 FUN = sd）
aggregate(y ~ g, data = dat, FUN = function(v) c(有效人数 = length(v), 平均数 = round(mean(v), 3), 标准差 = round(sd(v), 3)))   # 一次算三个，保留 3 位小数
#   FUN = 对每组算什么（mean 平均数、sd 标准差）

# 2.2 方差齐性检验：虚无假设"两总体方差相等"；p > α 不能拒绝，可以认为方差齐性
var.test(y ~ g, data = dat)                            # F = 第一组方差 / 第二组方差，num df 分子自由度，denom df 分母自由度

# 【输出怎么看（var.test 方差齐性检验）】
#   F               = 两组方差的比值（第一组方差 / 第二组方差）
#   num df          = 分子自由度（df1 = 第一组人数 - 1）
#   denom df        = 分母自由度（df2 = 第二组人数 - 1）
#   p-value         = 方差齐性的 p 值（决定下面选 var.equal = TRUE 还是 FALSE！）
#   ratio of variances = 两组样本方差比（与 F 相同）
#
#   怎么判断（默认 α = 0.05）：
#     p > 0.05  → 方差齐性成立   → 下面跑 var.equal = TRUE（经典独立样本 t 检验）
#     p ≤ 0.05  → 方差齐性不成立 → 下面跑 var.equal = FALSE（Welch 独立样本 t 检验）
#
# 【报告怎么写（方差齐性检验）】
#   方差齐（p > α）：
#     方差齐性检验结果为 F([df1], [df2]) = [F]，p = [p]；
#     p > α，无法拒绝两总体方差相等的虚无假设，可以认为满足方差齐性。
#
#   方差不齐（p ≤ α）：
#     方差齐性检验结果为 F([df1], [df2]) = [F]，p [p]；
#     p ≤ α，拒绝方差齐性的虚无假设，两组方差不齐，改用 Welch 独立样本 t 检验。
#
#   提醒：方差齐性检验的结果也要写进报告，不能只报 t 检验。


# 2.3 独立样本 t 检验
t.test(y ~ g, data = dat, alternative = "two.sided", var.equal = TRUE)    # 方差齐性成立：独立样本 t 检验（合并方差）
t.test(y ~ g, data = dat, alternative = "two.sided", var.equal = FALSE)   # 方差齐性不成立：Welch 独立样本 t 检验（也是默认值，自由度会是小数）
t.test(y ~ g, data = dat, var.equal = TRUE, conf.level = 0.99)            # 换置信水平（α = 0.01 对应 0.99）
#   var.equal = TRUE 等方差  FALSE 用 Welch
#   conf.level = 置信水平，默认 0.95

# 2.4 差值方向：均值差 = 第一个水平 − 第二个水平，顺序由 levels() 决定
levels(dat$g)
t.test(y ~ g, data = dat, var.equal = TRUE, alternative = "greater")      # 检验的是"第一个水平组 − 第二个水平组 > 0"
dat$g <- relevel(dat$g, ref = "b")                     # 想把某一组放第一位：ref 填它的水平名。顺序变了，t 值的正负号、置信区间都跟着变
dat$g <- factor(dat$g, levels = c("a", "b"))           # 或直接指定顺序

# 2.5 两组数据在两个向量里（没有分组变量）的写法
t.test(dat$y[dat$g == "a"], dat$y[dat$g == "b"], var.equal = TRUE)
var.test(dat$y[dat$g == "a"], dat$y[dat$g == "b"])

# 【输出怎么看（独立样本 t.test）】
#   顶部标题会写明你用的是哪一种：
#     Two Sample t-test       = 经典等方差独立样本 t 检验（var.equal = TRUE）
#     Welch Two Sample t-test = Welch 独立样本 t 检验（var.equal = FALSE，df 会是小数）
#
#   控制台里每一项是什么：
#     t                       = t 统计量（正号说明第一组平均数 > 第二组；负号说明第一组 < 第二组）
#     df                      = 自由度（等方差是 n1 + n2 - 2；Welch 是带小数的校正自由度）
#     p-value                 = p 值（≤ 0.05 差异显著；> 0.05 不显著；看到 e-05 这类写 p < .001）
#     alternative hypothesis  = 备择假设方向（双侧是 not equal to 0；单侧看 greater / less）
#     95 percent confidence interval
#                             = 下面紧跟的两个数就是「两组平均数差」的 95% 置信区间 [下限, 上限]
#                               （不含 0 对应双侧显著；包含 0 对应双侧不显著）
#     sample estimates        = 下面两列 mean in group 甲、mean in group 乙 = 两组各自的样本平均数
#
# 【报告怎么写（独立样本 t 检验）】
#   先写描述统计 + 方差齐性，再写 t 检验：
#
#   差异显著（p ≤ α）：
#     依据 g 分组，[甲] 组（n = [n1]，M = [m1]，SD = [s1]）与 [乙] 组（n = [n2]，M = [m2]，SD = [s2]）
#     在 y 上的平均数差异显著，t([df]) = [t]，p [p]，95% CI [下限, 上限]，
#     Cohen's d = [d]，属于[小/中/大]效应。
#
#   差异不显著（p > α）：
#     依据 g 分组，[甲] 组（n = [n1]，M = [m1]，SD = [s1]）与 [乙] 组（n = [n2]，M = [m2]，SD = [s2]），
#     现有样本没有提供充分证据认为两组 y 的平均数存在差异，t([df]) = [t]，p = [p]，95% CI [下限, 上限]。
#
#   提醒：
#     1. 方差不齐时写明“采用 Welch 独立样本 t 检验”，df 照实保留小数。
#     2. 一定要先报告两组各自的有效人数、平均数、标准差；平均数差 = 第一水平 − 第二水平（看 levels()）。
#     3. Cohen's d 的代码和大小标准见 10 号文件；p 小于 0.001 写 p < .001，不显著时不要写「接受虚无假设」。


# ---- 3 两个相关样本（配对）----
# 要求宽格式：每行是同一个人，x1 第一次、x2 第二次。差值的方向按题目写（常见"第二次 − 第一次"）

# 3.1 差值
dat$D <- dat$x2 - dat$x1                               # 差值 D = 第二次 − 第一次；D：新列，存每人的差值
mean(dat$D, na.rm = TRUE)                              # 差值的平均数
sd(dat$D, na.rm = TRUE)                                # 差值的标准差（用差值算，不是两次标准差相减）
mean(dat$x1, na.rm = TRUE); sd(dat$x1, na.rm = TRUE)   # 第一次的平均数、标准差
mean(dat$x2, na.rm = TRUE); sd(dat$x2, na.rm = TRUE)   # 第二次的平均数、标准差
sum(complete.cases(dat$x1, dat$x2))                    # 有效配对数

# 3.2 配对样本 t 检验：差值 = 第一个参数 − 第二个参数
t.test(dat$x2, dat$x1, paired = TRUE, alternative = "two.sided")          # 双侧
t.test(dat$x2, dat$x1, paired = TRUE, alternative = "greater")            # 右侧：第二次 > 第一次；左侧用 "less"
t.test(dat$D, mu = 0)                                                     # 等价写法：对差值做单样本 t 检验
# 题目要"第一次 − 第二次"就把两个变量对调；正的 t 值表示第一个参数大于第二个参数
#   paired = TRUE 表示配对（同一批人两次测量）

# 3.3 数据给的是长格式（每人两行）时，先转成宽格式
library(tidyr)
dat_long <- pivot_longer(dat[c("id", "x1", "x2")], cols = c(x1, x2), names_to = "time", values_to = "score")   # 宽 → 长；dat_long：长格式数据框，time 是测量时间列，score 是数值列
#   cols = 要转长的列  names_to = 新列存原列名
#   values_to = 新列存数值
dat_wide <- pivot_wider(dat_long, names_from = time, values_from = score)                                      # 长 → 宽：列名取自 time 的取值；dat_wide：宽格式数据框
#   names_from = 列名取自哪一列
#   values_from = 数值取自哪一列
t.test(dat_wide$x2, dat_wide$x1, paired = TRUE)
# time 的取值是数字 1、2 时，宽格式的列名是 1 和 2，取用要加反引号：dat_wide$`2`、dat_wide$`1`

# 【输出怎么看（配对样本 t.test）】
#   顶部标题会写 Paired t-test（千万确认有 Paired 字样，漏写 paired = TRUE 会错算成独立样本！）：
#     t                       = t 统计量（正号表示第一个变量 x2 > 第二个变量 x1）
#     df                      = 自由度（= 有效配对数 n - 1）
#     p-value                 = p 值（≤ 0.05 差异显著；> 0.05 不显著）
#     95 percent confidence interval
#                             = 差值平均数（x2 - x1）的 95% 置信区间 [下限, 上限]
#     mean difference         = 差值的平均数（即 mean(x2 - x1)）
#
# 【报告怎么写（配对样本 t 检验）】
#   差异显著（p ≤ α）：
#     有效配对数 n = [n]。第一次测量平均数为 [m1]（SD = [s1]），第二次测量平均数为 [m2]（SD = [s2]），
#     两次测量的差值（第二次减第一次）平均数为 [均值]（SD = [差值标准差]）。
#     配对样本 t 检验结果显示差异显著，t([df]) = [t]，p [p]，95% CI [下限, 上限]，
#     Cohen's d = [d]，属于[小/中/大]效应。
#
#   差异不显著（p > α）：
#     有效配对数 n = [n]。两次测量的差值（第二次减第一次）平均数为 [均值]（SD = [差值标准差]），
#     现有样本没有提供充分证据认为两次测量的差值平均数不等于 0，t([df]) = [t]，p = [p]，95% CI [下限, 上限]。
#
#   提醒：
#     1. 差值方向按题目写，正的 t 值表示第一个参数大于第二个参数。
#     2. 差值的标准差必须用每个人的差值 D 来算 sd(dat$D)，不是两次标准差直接相减！


# ---- 4 单样本 ----

# 4.1 单样本 t 检验（总体标准差未知）
t.test(dat$y, mu = 530, alternative = "two.sided", conf.level = 0.95)
t.test(dat$y, mu = 530, alternative = "less")          # 左侧单侧；右侧用 "greater"
# 输出：t 值、df 自由度、p-value、置信区间（confidence interval）、sample estimates 样本平均数
#   mu = 虚无假设的总体平均数
#   alternative = "two.sided" 双侧
#   "greater" 右侧单侧  "less" 左侧单侧
#   conf.level = 置信水平，默认 0.95

# 只给了样本平均数 m、虚无假设平均数 m0、样本标准差 s、样本量 n 时手算
m <- 12.5; m0 <- 13; s <- 1.5; n <- 50   # m m0 s n：题目给的样本平均数、虚无假设平均数、样本标准差、样本量
tv <- (m - m0) / (s / sqrt(n))                         # t = (样本平均数 - μ0) / (s / sqrt(n))；tv：t 统计量
pt(tv, df = n - 1)                                     # 左侧 p 值
pt(tv, df = n - 1, lower.tail = FALSE)                 # 右侧 p 值
2 * pt(-abs(tv), df = n - 1)                           # 双侧 p 值
qt(0.05, df = n - 1)                                   # 左侧临界值（α = 0.05）
qt(0.95, df = n - 1)                                   # 右侧临界值
qt(c(0.025, 0.975), df = n - 1)                        # 双侧临界值
# 把上面几步包成自定义函数（要先运行这段定义，再调用）：这里是左侧单侧检验
t_summary <- function(mean_x, mu0, sd_x, n, alpha) {
  #   mean_x = 样本平均数  mu0 = 虚无假设平均数
  #   sd_x = 样本标准差  n = 样本量
  #   alpha = 显著性水平（这里是左侧单侧）
  df <- n - 1   # df：自由度 = n - 1
  t_value <- (mean_x - mu0) / (sd_x / sqrt(n))   # t_value：t 统计量
  p_value <- pt(t_value, df)                           # 左侧单侧 p 值；p_value：p 值
  crit <- qt(alpha, df)                                # 左侧单侧临界值；crit：临界值
  return(c(t = t_value, p = p_value, crit = crit))
}
round(t_summary(mean_x = 12.5, mu0 = 13, sd_x = 1.5, n = 50, alpha = 0.05), 4)

# 【输出怎么看（单样本 t.test）】
#   顶部标题是 One Sample t-test：
#     t                       = t 统计量（正号说明样本平均数 > mu；负号说明样本平均数 < mu）
#     df                      = 自由度（= 有效人数 n - 1）
#     p-value                 = p 值（≤ 0.05 差异显著；> 0.05 不显著）
#     95 percent confidence interval
#                             = 样本总体平均数的 95% 置信区间 [下限, 上限]（单侧检验会有一端是 Inf 或 -Inf）
#     mean of x               = 你的样本平均数
#
# 【报告怎么写（单样本 t 检验）】
#   差异显著（p ≤ α）：
#     有效人数 n = [n]。y 的平均数 [m]（SD = [s]）与虚无假设平均数 m0 = [m0] 差异显著，
#     t([df]) = [t]，p [p]，95% CI [下限, 上限]，Cohen's d = [d]，属于[小/中/大]效应。
#
#   差异不显著（p > α）：
#     有效人数 n = [n]。y 的平均数为 [m]（SD = [s]），
#     现有样本没有提供充分证据认为 y 的总体平均数与 m0 = [m0] 存在差异，t([df]) = [t]，p = [p]。
#
#   提醒：
#     总体方差未知时一律用 t 检验，不能直接用 Z = 1.96；
#     p 小于 0.001 写 p < .001；不显著时不要写「接受虚无假设」。


# 4.2 Z 检验（总体标准差已知）
library(DescTools)
ZTest(x = dat$y, mu = 70, sd_pop = 10, alternative = "two.sided")   # 双侧
ZTest(x = dat$y, mu = 70, sd_pop = 10, alternative = "greater")     # 右侧单侧；左侧用 "less"
#   mu 虚无假设的总体平均数；sd_pop 已知的总体标准差；conf.level 置信水平（默认 0.95）

# 手算（样本量 n、样本平均数 m）
n <- sum(!is.na(dat$y))   # n：y 的有效人数（不算缺失）
m <- mean(dat$y, na.rm = TRUE)   # m：样本平均数
z <- (m - 70) / (10 / sqrt(n))                         # Z = (样本平均数 - μ0) / (σ / sqrt(n))；z：Z 统计量
2 * pnorm(-abs(z))                                     # 双侧 p 值
pnorm(z, lower.tail = FALSE)                           # 右侧 p 值（P(Z > z)）
pnorm(z)                                               # 左侧 p 值
qnorm(c(0.025, 0.975))                                 # 双侧临界值（α = 0.05）：拒绝域 Z < -1.96 或 Z > 1.96
qnorm(0.95)                                            # 右侧临界值（α = 0.05）；α = 0.01 用 qnorm(0.99)
qnorm(0.05)                                            # 左侧临界值

# 【输出怎么看（ZTest）】
#   z                       = Z 统计量
#   Std. Dev. Population    = 你输入的已知总体标准差 σ
#   p-value                 = p 值（≤ α 拒绝虚无假设；> α 无法拒绝）
#   95 percent confidence interval = 总体平均数的 95% 置信区间 [下限, 上限]
#   mean of x               = 样本平均数
#
# 【报告怎么写（Z 检验）】
#   前提说明：总体标准差已知为 [s]，y 的样本平均数为 [m]，有效人数 n = [n]。
#
#   p 值法（显著）：
#     Z 检验结果显示 Z = [Z]，p [p]；p ≤ α，拒绝虚无假设，认为 y 的总体平均数与 m0 = [m0] 差异显著。
#
#   p 值法（不显著）：
#     Z 检验结果显示 Z = [Z]，p = [p]；现有样本没有提供充分证据认为 y 的总体平均数与 m0 = [m0] 存在差异。
#
#   临界值法：
#     Z = [Z]，[双侧/单侧] α = [α] 的临界值为 [±1.96 等]，
#     Z [落在/未落在]拒绝域内，[拒绝/无法拒绝]虚无假设。
#
#   提醒：
#     p 值和 α 比，或者 Z 和临界值比，两种方法不要混着比；
#     单侧还是双侧、α 是 0.05 还是 0.01 都严格按题目。


# ---- 5 取出结果里的数值 ----
res <- t.test(y ~ g, data = dat, var.equal = TRUE)   # res：检验结果，res$statistic 是 t 值，res$p.value 是 p 值，res$conf.int 是置信区间
res$statistic                                          # t 值
res$parameter                                          # 自由度 df
res$p.value                                            # p 值（很小时显示科学计数法，format(res$p.value, scientific = FALSE) 展开）
res$conf.int                                           # 置信区间；res$conf.int[1] 下限，res$conf.int[2] 上限
res$estimate                                           # 样本平均数（两个独立样本是两组平均数；配对和单样本是一个）
round(res$statistic, 3)                                # 保留 3 位小数
round(res$statistic^2, 4)                              # t 的平方（配对时等于重复测量方差分析的 F，见 12 号文件）

# 【输出怎么看】
#   t.test() 默认打印有时会四舍五入成 4 位或科学计数法；
#   用 res$... 取出来再 round(..., 3) 或 print(res, digits = 8)，就能准确抄到三位小数，不怕看错。
