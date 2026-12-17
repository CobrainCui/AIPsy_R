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
#   12 报告写法（填空模板）
# 记号：dat=数据框  x y=连续变量（数值）  x1 x2 x3=多个连续变量  q1 q2=等级题目（李克特 1–4 分）  g h=真正的二分变量  g01 g2=新生成的编码列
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


# ---- 3 斯皮尔曼等级相关 ----
# 适用：变量是等级变量（李克特作答、排名），明显不满足正态或线性关系时用
# 课件做法：先只保留有效作答（1–4 分），缺失编码（5–9）不算
dat_clean <- dat[dat$q1 %in% c(1, 2, 3, 4) & dat$q2 %in% c(1, 2, 3, 4), ]   # dat_clean：只保留两题都有效作答的行
sum(complete.cases(dat_clean$q1, dat_clean$q2))     # 成对有效人数 n（斯皮尔曼不输出自由度，有效人数要单独算）
res_s <- cor.test(dat_clean$q1, dat_clean$q2, method = "spearman", exact = FALSE)   # res_s：斯皮尔曼相关结果
print(res_s, digits = 8)                            # htest 写 digits = 8 展开更多小数
res_s$estimate    # 斯皮尔曼等级相关系数 r_s（输出里叫 rho）
res_s$p.value     # p 值（并列分数多时用近似算法，所以写 exact = FALSE）


# ---- 4 点二列相关（真正的二分变量 + 连续变量）----
# 真正的二分变量（如性别、有无某特征）先编码成 0/1，再和连续变量算皮尔逊相关
dat$g01 <- ifelse(dat$g == "甲", 1, 0)   # g01：把 g 编码成 0/1（谁是 1 按题目要求）
res_pb <- cor.test(dat$g01, dat$y, method = "pearson")   # res_pb：点二列相关结果（r_pb）
print(res_pb, digits = 8)
# 0/1 编码方式只影响 r_pb 的正负号，绝对值和显著性结论不变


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


# ---- 9 相关矩阵（三个以上连续变量）----
round(cor(dat[, c("x1", "x2", "x3")], use = "pairwise.complete.obs"), 3)   # 两两皮尔逊相关矩阵（加 use 防 NA 污染整格，保留 3 位小数）
library(psych)
ct <- corr.test(dat[, c("x1", "x2", "x3")])   # ct：相关矩阵 + p 值 + 显著性星号
ct$r                                           # 相关系数矩阵
ct$p                                           # p 值矩阵
ct$stars                                       # 带星号的矩阵：* p < .05，** p < .01，*** p < .001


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


# ---- 11 取出数值、报告顺序 ----
# 皮尔逊、点二列：res$estimate（r）、res$parameter（df）、res$p.value、res$conf.int
# 斯皮尔曼：res_s$estimate（r_s）、res_s$p.value（有效人数用 sum(complete.cases(...))）
# Φ：phi、chisq_result$statistic（χ²）、chisq_result$parameter（df）、chisq_result$p.value
# 肯德尔：result$estimate（W）、result$statistic（χ²）、result$parameter（df）、result$p.value
# 二列：res_b$rho（r_b）、se_b（标准误）、z_b、p_b
# 报告顺序：变量与样本量 → 相关系数类型与数值 → 自由度（皮尔逊、点二列）→ p 值 → 95% CI（有条件时）→ 效应量定性
# 不显著时写「现有样本没有提供充分证据认为……」，不要写「接受虚无假设」


# ---- 12 报告写法（填空模板）----
# 【报告：皮尔逊相关】
#   x 与 y 之间存在显著[正/负]相关，r([df]) = [r]，95% CI [下限, 上限]，p [p]，属于[小/中/大]效应。
#   说明 x 越高的被试，y 通常也越[高/低]。
#   不显著：现有样本没有提供充分证据认为 x 与 y 之间存在相关，r([df]) = [r]，p = [p]。
# 提醒：相关不等于因果；p 小于 .001 写 p < .001；效应量定性按课件的界限写。
# 【报告：斯皮尔曼等级相关】
#   q1 与 q2 的作答等级之间存在显著[正/负]相关，斯皮尔曼等级相关系数 r_s = [r_s]，p [p]，属于[小/中/大]效应。
#   不显著：现有样本没有提供充分证据认为两题的作答等级之间存在相关，r_s = [r_s]，p = [p]。
# 提醒：并列分数多时写 exact = FALSE，用近似 p 值。
# 【报告：肯德尔和谐系数】
#   [评价者数] 位评价者对 [对象数] 个对象等级评定的一致性较高，肯德尔和谐系数 W = [W]，χ²([df]) = [χ²]，p = [p]，属于[小/中/大]效应。
#   不显著：现有样本没有提供充分证据认为评价者的等级评定具有一致性，W = [W]，χ²([df]) = [χ²]，p = [p]。
# 提醒：W 取值 0–1，越大一致性越高。
# 【报告：点二列相关】
#   g 与 y 之间的点二列相关[达到/未达到]显著水平，r_pb([df]) = [r_pb]，p = [p]。
#   未显著时写：本样本中没有充分证据表明 g 与 y 之间存在显著相关。
# 提醒：0/1 编码只影响 r_pb 的正负号，绝对值和显著性不变。
# 【报告：二列相关】
#   按 [分界方式] 划分的 g2 分组与 y 之间的二列相关系数显著不为 0，r_b = [r_b]，p [p]，属于[小/中/大]效应。
#   不显著：现有样本没有提供充分证据认为 g2 分组与 y 之间存在相关，r_b = [r_b]，p = [p]。
# 提醒：第一个参数是连续变量，第二个是人为二分变量。
# 【报告：Φ 相关】
#   [未发现/发现] g 与 h 之间存在显著关联，Φ = [Φ]，χ²([df]) = [χ²]，p = [p]。
# 提醒：Φ 用 2×2 列联表加卡方手算，不要用 phi() 函数；不做连续性校正。
# 【报告：相关矩阵】
#   用表格呈现 x1、x2、x3 两两皮尔逊相关，对角线为 1，* 表示 p < .05，** 表示 p < .01，*** 表示 p < .001。
# 提醒：星号来自 corr.test 的 stars。
