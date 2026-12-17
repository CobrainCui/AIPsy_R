# ==============================================================
# 14 相关分析与检验
# ==============================================================
# 目录
#   1 数据格式、选方法速查与数据准备
#   2 皮尔逊相关与显著性检验（连续 + 连续）
#   3 斯皮尔曼等级相关（等级 / 非正态）
#   4 点二列相关（真正的二分变量 + 连续变量）
#   5 Φ 相关（两个二分变量，2×2 列联表）
#   6 检验相关是否显著不等于某个非零常数（Fisher Z）
#   7 肯德尔和谐系数（多位评价者的一致性）
#   8 二列相关（人为二分变量 + 连续变量）
#   9 相关矩阵（三个以上连续变量）
#   10 统计检验力、样本量规划与检验力曲线
#   11 取出数值、报告顺序
#
# 使用提示：每小段代码后面紧跟【输出怎么看】和【报告怎么写】，照着控制台抄数填空即可
# 记号：dat=数据框  x y=连续变量（数值）  x1 x2 x3=多个连续变量
#       q1 q2=等级题目（李克特 1–4 分）  g h=真正的二分变量  g01 g2=新生成的编码列
# 相关只说明两个变量一起变，不说明谁导致了谁
# 课件的效应量定性：|r| < 0.3 低相关，0.3 ≤ |r| < 0.5 中等相关，|r| ≥ 0.5 强相关
# ==============================================================


# ---- 1 数据格式、选方法速查与数据准备 ----
# 【按变量类型选相关方法速查】
#   1. 两个连续变量（线性、近似正态）              → 2 皮尔逊相关（cor.test(..., method = "pearson")）
#   2. 至少一个等级变量（李克特/排名）或明显非正态   → 3 斯皮尔曼等级相关（cor.test(..., method = "spearman", exact = FALSE)）
#   3. 真正的二分变量（0/1）+ 连续变量               → 4 点二列相关（先编 0/1 再 cor.test(..., method = "pearson")）
#   4. 两个真正的二分变量（2×2 列联表）              → 5 Φ 相关（chisq.test(..., correct = FALSE) + sqrt(卡方 / 总人数)）
#   5. 连续变量人为二分 + 连续变量                   → 8 二列相关（polycor::polyserial）
#
# 长格式：每个被试一行；要算相关的两个变量各占一列（x、y），二分变量一列（g 或 h）
# 等级题目按 1–4 计分，5–9 这类无效作答先剔除（剔除办法见 02 号文件 3）
# cor.test 会自动只用成对完整的数据；polyserial、corr.test 之前先把缺失行去掉
dat <- dat[!is.na(dat$x) & !is.na(dat$y) & !is.na(dat$g) & !is.na(dat$h), ]   # dat：去掉相关变量有缺失的行


# ---- 2 皮尔逊相关与显著性检验 ----
# 适用条件：两个连续变量、线性关系、每个变量近似正态（正态性检验见 07 号文件）
# 不满足条件时改用 3 的等级相关；一个变量是二分变量时看 4 或 8
res <- cor.test(dat$x, dat$y, method = "pearson")   # res：相关检验结果（t、df、p、95% CI、r）
print(res, digits = 8)                              # htest 默认 7 位（digits = 6 反而变短），写 digits = 8 展开更多小数
res$estimate                                        # 皮尔逊相关系数 r
res$parameter                                       # 自由度 df = 有效人数 - 2
res$p.value                                         # p 值
res$conf.int                                        # 总体相关系数的 95% 置信区间
cor(dat$x, dat$y, use = "complete.obs")             # 只算相关系数，不做检验（加 use 防止遇到 NA 直接返回 NA）
cov(dat$x, dat$y, use = "complete.obs")             # 协方差（r = 协方差 ÷ 两个标准差的乘积）

# 【输出怎么看（cor.test 皮尔逊相关）】
#   t                               = 检验相关是否显著不为 0 的 t 统计量
#   df                              = 自由度（= 有效成对人数 n - 2）
#   p-value                         = p 值（≤ 0.05 说明相关显著；看到 e-05 这类写 p < .001）
#   95 percent confidence interval  = 总体相关系数 ρ 的 95% 置信区间 [下限, 上限]（不含 0 对应显著）
#   sample estimates -> cor         = 最底下这个数才是皮尔逊相关系数 r！（正数 = 正相关，负数 = 负相关）
#
#   相关强弱怎么判断（看绝对值 |r|）：
#     |r| < 0.3         → 低相关（小效应）
#     0.3 ≤ |r| < 0.5   → 中等相关（中等效应）
#     |r| ≥ 0.5         → 强相关（大效应）
#
# 【报告怎么写（皮尔逊相关）】
#   相关显著（p ≤ α）：
#     有效人数 n = [df + 2]。皮尔逊相关分析显示，x 与 y 之间存在显著[正/负]相关，
#     r([df]) = [r]，p [p]，95% CI [下限, 上限]，属于[低/中等/强]相关（[小/中/大]效应）。
#     说明 x 越高的被试，y 通常也越[高/低]。
#
#   相关不显著（p > α）：
#     有效人数 n = [df + 2]。现有样本没有提供充分证据认为 x 与 y 之间存在显著线性相关，
#     r([df]) = [r]，p = [p]，95% CI [下限, 上限]。
#
#   提醒：相关不等于因果！千万不要写“x 导致了 y”；p 小于 0.001 写 p < .001。


# ---- 3 斯皮尔曼等级相关 ----
# 适用：变量是等级变量（李克特作答、排名），明显不满足正态或线性关系时用
# 课件做法：先只保留有效作答（1–4 分），缺失编码（5–9）不算
dat_clean <- dat[dat$q1 %in% c(1, 2, 3, 4) & dat$q2 %in% c(1, 2, 3, 4), ]   # dat_clean：只保留两题都有效作答的行
sum(complete.cases(dat_clean$q1, dat_clean$q2))     # 成对有效人数 n（斯皮尔曼不输出自由度，有效人数要单独算）
res_s <- cor.test(dat_clean$q1, dat_clean$q2, method = "spearman", exact = FALSE)   # res_s：斯皮尔曼相关结果
print(res_s, digits = 8)                            # htest 写 digits = 8 展开更多小数
res_s$estimate    # 斯皮尔曼等级相关系数 r_s（输出里叫 rho）
res_s$p.value     # p 值（并列分数多时用近似算法，所以写 exact = FALSE）

# 【输出怎么看（斯皮尔曼相关）】
#   S                       = 斯皮尔曼检验统计量（报告一般不抄它，抄下面的 rho 和 p-value）
#   p-value                 = p 值（≤ 0.05 相关显著；> 0.05 不显著）
#   sample estimates -> rho = 斯皮尔曼等级相关系数 r_s！（注意它不输出 df，有效人数要看上面 sum(complete.cases(...))）
#
# 【报告怎么写（斯皮尔曼等级相关）】
#   显著时：
#     有效成对人数 n = [n]。q1 与 q2 的作答等级之间存在显著[正/负]相关，
#     斯皮尔曼等级相关系数 r_s = [rho]，p [p]，属于[低/中等/强]相关。
#
#   不显著时：
#     有效成对人数 n = [n]。现有样本没有提供充分证据认为 q1 与 q2 的作答等级之间存在相关，
#     r_s = [rho]，p = [p]。
#
#   提醒：并列分数（相同等级）较多时加 exact = FALSE，避免报 Cannot compute exact p-value with ties 警告。


# ---- 4 点二列相关（真正的二分变量 + 连续变量）----
# 真正的二分变量（如性别、有无某特征）先编码成 0/1，再和连续变量算皮尔逊相关
dat$g01 <- ifelse(dat$g == "甲", 1, 0)   # g01：把 g 编码成 0/1（谁是 1 按题目要求）
res_pb <- cor.test(dat$g01, dat$y, method = "pearson")   # res_pb：点二列相关结果（r_pb）
print(res_pb, digits = 8)
# 0/1 编码方式只影响 r_pb 的正负号，绝对值和显著性结论不变

# 【输出怎么看（点二列相关）】
#   输出格式和皮尔逊相关完全一样：
#     df  = 自由度（n - 2）
#     cor = 点二列相关系数 r_pb（正号说明编码为 1 的那组 y 平均数更高；负号说明编码为 0 的那组更高）
#     p-value = p 值（≤ 0.05 显著）
#
# 【报告怎么写（点二列相关）】
#   显著时：
#     将 g 编码为 [甲=1，乙=0]，点二列相关分析显示 g 与 y 之间存在显著相关，
#     r_pb([df]) = [r_pb]，p [p]，95% CI [下限, 上限]，说明 [编码=1/0] 组的 y 分数显著更高。
#
#   不显著时：
#     g 与 y 之间的点二列相关未达到显著水平，r_pb([df]) = [r_pb]，p = [p]，
#     本样本中没有充分证据表明 g 与 y 之间存在显著相关。
#
#   提醒：0/1 谁编 1 只影响 r_pb 的正负号，绝对值和 p 值不变；报告里要说清哪一类编成了 1。


# ---- 5 Φ 相关（两个二分变量，2×2 列联表）----
# 两个都是真正的二分称名变量时用；Φ 建立在 2×2 列联表上，常作为独立性卡方检验的效应量（第 19 章另讲）
mytable <- table(dat$g, dat$h)                        # mytable：2×2 列联表
mytable
round(prop.table(mytable, margin = 1) * 100, 1)       # 行百分比：辅助解释两类之间谁的比例更高
chisq_result <- chisq.test(mytable, correct = FALSE)  # chisq_result：卡方检验结果（correct = FALSE 不做连续性校正）
print(chisq_result, digits = 8)
phi <- sqrt(chisq_result$statistic / sum(mytable))    # phi：Φ 系数 = sqrt(卡方 ÷ 总人数)
phi
# 【查冲突】phi 被 effectsize 盖住
# 课件的 Φ 不用 phi()，按上面手算

# 【输出怎么看（2×2 卡方与 Φ 相关）】
#   chisq.test 输出：
#     X-squared = 卡方统计量 χ²（注意不要把 X-squared 抄成 Φ！）
#     df        = 自由度（2×2 列联表永远是 1）
#     p-value   = 卡方检验的 p 值（≤ 0.05 说明两个二分变量存在显著关联）
#   phi         = 手算出的 Φ 系数（取值 0~1，衡量关联强度；配合上面的行百分比说明哪类比例更高）
#
# 【报告怎么写（Φ 相关）】
#   显著时：
#     列联表卡方检验与 Φ 相关分析显示，g 与 h 之间存在显著关联，
#     Φ = [phi]，χ²(1) = [X-squared]，p [p]；
#     结合行百分比可知，[甲] 类中 h 为 [乙] 的比例（[行百分比1]%）高于 [丙] 类（[行百分比2]%）。
#
#   不显著时：
#     未发现 g 与 h 之间存在显著关联，Φ = [phi]，χ²(1) = [X-squared]，p = [p]。
#
#   提醒：Φ 用 2×2 列联表加卡方（correct = FALSE，不做连续性校正）手算，不要直接调用 phi()。


# ---- 6 检验相关是否显著不等于某个非零常数（Fisher Z）----
# 要检验 r 来自的总体相关是否显著高于（或不同于）某个非零常数 rho0：先做 Fisher Z 变换，再做 Z 检验
r <- unname(res$estimate)             # r：样本相关系数（去掉名字只留数值；题目直接给了 r 就写题目给的）
n <- nrow(dat)                        # n：有效人数（成对完整的人数）
rho0 <- 0.5                           # rho0：待检验的总体相关系数（非零常数，按题目改）
library(psych)
z_r <- fisherz(r)                     # z_r：样本 r 的 Fisher Z 值
z_rho0 <- fisherz(rho0)               # z_rho0：rho0 的 Fisher Z 值
se <- 1 / sqrt(n - 3)                 # se：标准误
z_stat <- (z_r - z_rho0) / se         # z_stat：Z 统计量
p_value <- pnorm(z_stat, lower.tail = FALSE)   # p_value：单侧 p 值（H1：rho > rho0）
z_stat
p_value
# 双侧检验写 p_value * 2；H1 是 rho < rho0 时用 pnorm(z_stat)
# 也可以用 DescTools::FisherZ(r)：psych 是 fisherz，DescTools 是 FisherZ，大小写别混

# 【输出怎么看（Fisher Z 检验）】
#   z_stat  = Z 统计量（正数表示样本相关 r > 目标常数 rho0；负数表示 r < rho0）
#   p_value = p 值（≤ 0.05 说明总体相关显著不同于/高于 rho0；> 0.05 无充分证据）
#
# 【报告怎么写（Fisher Z 检验）】
#   经 Fisher Z 变换检验样本相关 r = [r]（n = [n]）是否显著[高于/不同于]常数 ρ0 = [rho0]：
#     显著时：  Z = [z_stat]，p [p_value]，拒绝虚无假设，认为总体相关显著[高于/不同于] [rho0]。
#     不显著时：Z = [z_stat]，p = [p_value]，现有样本没有提供充分证据认为总体相关[高于/不同于] [rho0]。


# ---- 7 肯德尔和谐系数（多位评价者的一致性）----
# 适用：多位评价者对同一批对象做等级评定，看一致性；数据是「行 = 评价对象、列 = 评价者」
ratings <- data.frame(               # ratings：等级评定矩阵，每列一位评价者，每行一个评价对象
  j1 = c(3, 4, 2, 6, 1, 5),
  j2 = c(4, 3, 1, 5, 2, 6),
  j3 = c(2, 1, 3, 6, 4, 5),
  j4 = c(1, 3, 4, 5, 2, 6)
)
rownames(ratings) <- paste0("candidate", 1:6)   # 行名：每个评价对象一个名字，输出里好认
library(DescTools)
result <- KendallW(ratings, test = TRUE)   # result：和谐系数 W、卡方、df、p（test = TRUE 同时做卡方检验）
result
result$estimate    # W（取值 0–1，越大一致性越高）
result$statistic   # 卡方值 χ²
result$parameter   # df（后面还有 subjects、raters）
result$p.value     # p 值

# 【输出怎么看（KendallW）】
#   Kendall chi-squared = 卡方值 χ²
#   df                  = 自由度（= 评价对象数 - 1）
#   subjects / raters   = 评价对象个数 / 评价者人数（核对有没有把行和列弄反！）
#   p-value             = p 值（≤ 0.05 说明多位评价者的评分具有显著一致性）
#   Wt                  = 最底下的 Wt 就是肯德尔和谐系数 W（取值 0~1，越接近 1 一致性越高）
#
# 【报告怎么写（肯德尔和谐系数）】
#   显著时：
#     [raters] 位评价者对 [subjects] 个对象等级评定的一致性达到显著水平，
#     肯德尔和谐系数 W = [W]，χ²([df]) = [χ²]，p [p]，说明评价者之间具有较好的一致性。
#
#   不显著时：
#     现有样本没有提供充分证据认为评价者的等级评定具有一致性，
#     W = [W]，χ²([df]) = [χ²]，p = [p]。


# ---- 8 二列相关（人为二分变量 + 连续变量）----
# 连续变量被人为分成两组（如按中位数分高/低）时用二列相关
# 第一个参数是连续变量，第二个是人为二分变量
dat$g2 <- ifelse(dat$x > median(dat$x, na.rm = TRUE), 1, 0)   # g2：按 x 的中位数人为分成两组（1 = 高，0 = 低）
library(polycor)
res_b <- polyserial(dat$y, as.factor(dat$g2), ML = TRUE, std.err = TRUE)   # res_b：二列相关结果（r_b、标准误、阈值）
res_b
se_b <- sqrt(res_b$var[1, 1])                    # se_b：r_b 的标准误（输出里 r_b 后面括号里的数）
z_b <- res_b$rho / se_b                          # z_b：Z 值 = r_b ÷ 标准误
p_b <- pnorm(abs(z_b), lower.tail = FALSE) * 2   # p_b：双侧 p 值
z_b
p_b
# 注意：var[1, 1] 是 r_b 的方差
# var[2, 2] 是阈值的方差，别取错

# 【输出怎么看（polyserial 二列相关）】
#   Correlation = ... (括号里的数) → 前面是二列相关系数 r_b，括号里是它的标准误 SE
#   z_b / p_b                       → 我们手算出来的 Z 检验值和双侧 p 值（≤ 0.05 显著）
#
# 【报告怎么写（二列相关）】
#   显著时：
#     按 [中位数等分界方式] 划分的 g2 分组与 y 之间的二列相关系数显著不为 0，
#     r_b = [r_b]，Z = [z_b]，p [p_b]，属于[低/中等/强]相关。
#
#   不显著时：
#     现有样本没有提供充分证据认为 g2 分组与 y 之间存在相关，
#     r_b = [r_b]，Z = [z_b]，p = [p_b]。
#
#   提醒：polyserial 第一个参数必须是连续变量，第二个参数是人为二分变量，顺序别写反！


# ---- 9 相关矩阵（三个以上连续变量）----
round(cor(dat[, c("x1", "x2", "x3")], use = "pairwise.complete.obs"), 3)   # 两两皮尔逊相关矩阵（加 use 防 NA 污染整格，保留 3 位小数）
library(psych)
ct <- corr.test(dat[, c("x1", "x2", "x3")])   # ct：相关矩阵 + p 值 + 显著性星号
ct$r                                           # 相关系数矩阵
ct$p                                           # p 值矩阵
ct$stars                                       # 带星号的矩阵：* p < .05，** p < .01，*** p < .001

# 【输出怎么看（corr.test 相关矩阵）】
#   ct$r     = 对称矩阵，对角线都是 1，交叉格是每两个变量之间的皮尔逊 r
#   ct$p     = 重点看「下三角」（对角线左下角）是原始未校正 p 值；「上三角」（右上角）是 Holm 多重校正后的 p 值
#   ct$stars = 直接在 r 右上角标好了显著星号：* p < .05，** p < .01，*** p < .001
#
# 【报告怎么写（相关矩阵）】
#   用三线表呈现 x1、x2、x3 两两皮尔逊相关（通常只填下三角，对角线写 1 或 —），
#   表注写：注：* p < .05，** p < .01，*** p < .001。正文再挑出关键的显著相关解释方向和强弱。


# ---- 10 统计检验力与样本量规划 ----

# 10.1 单次检验力与样本量规划
# pwr.r.test：r = 预期相关系数，n = 人数，sig.level = 显著性水平，power = 目标检验力，alternative = "two.sided" 双侧
library(pwr)
pwr.r.test(r = 0.3, n = 54, sig.level = 0.05, alternative = "two.sided")       # 给 n 求检验力
pwr.r.test(r = 0.3, power = 0.80, sig.level = 0.05, alternative = "two.sided") # 给 power 求样本量（结果向上取整）

# 10.2 检验力随样本量变化的曲线（标出达到 0.80 的最小样本量）
library(ggplot2)
n_seq <- 20:200                                        # n_seq：样本量取值范围（按题目改）
power_val <- pwr.r.test(r = 0.3, n = n_seq, sig.level = 0.05, alternative = "two.sided")$power   # power_val：各样本量对应的检验力
power_dat <- data.frame(n = n_seq, power = power_val)  # power_dat：画检验力曲线用的数据框
n_80 <- power_dat$n[power_dat$power >= 0.80][1]        # n_80：第一次达到 0.80 的样本量
p_80 <- power_dat$power[power_dat$n == n_80]           # p_80：n_80 对应的检验力
ggplot(power_dat, aes(x = n, y = power)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0.80, linetype = "dashed") + # 目标检验力参考线
  annotate("point", x = n_80, y = p_80, size = 3.5) +
  annotate("text", x = n_80, y = p_80 + 0.04, label = paste0("n = ", n_80)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
  labs(x = "样本量", y = "统计检验力") +
  theme_classic()

# 【输出怎么看（pwr.r.test）】
#   n = 总有效人数（带小数时用 ceiling() 向上取整，不需要乘 2！）
#   r = 预期相关系数；sig.level = α；power = 统计检验力
#
# 【报告怎么写（相关检验力与样本量规划）】
#   在预期相关系数 r = [r]、双侧显著性水平 α = [α]、目标检验力 [0.80] 的条件下，
#   至少需要有效样本 [ceiling(n)] 人。


# ---- 11 取出数值、报告顺序 ----
# 皮尔逊、点二列：res$estimate（r）、res$parameter（df）、res$p.value、res$conf.int
# 斯皮尔曼：res_s$estimate（r_s）、res_s$p.value（有效人数用 sum(complete.cases(...))）
# Φ：phi、chisq_result$statistic（χ²）、chisq_result$parameter（df）、chisq_result$p.value
# 肯德尔：result$estimate（W）、result$statistic（χ²）、result$parameter（df）、result$p.value
# 二列：res_b$rho（r_b）、se_b（标准误）、z_b、p_b
# 报告总顺序：变量与有效样本量 → 相关方法与系数数值 → 自由度（皮尔逊/点二列）→ p 值 → 95% CI（有条件时）→ 强弱定性
# 不显著时一律写「现有样本没有提供充分证据认为……」，不要写「接受虚无假设」
