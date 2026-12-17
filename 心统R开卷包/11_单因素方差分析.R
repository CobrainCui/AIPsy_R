# ==============================================================
# 11 单因素方差分析（完全随机设计）
# ==============================================================
# 目录
#   1 数据格式：长格式还是宽格式
#   2 描述统计
#   3 方差齐性检验（莱文检验、哈特莱检验）
#   4 方差分析：aov + summary
#   5 效应量：η²、Cohen's f
#   6 事后检验（整体 F 显著之后才做）
#     6.1 HSD（TukeyHSD）  6.2 邦弗伦尼（pairwise.t.test）  6.3 雪费（ScheffeTest）
#     6.4 emmeans 统一写法（三种方法 + 两两比较的 Cohen's d）
#   7 统计检验力与样本量规划（pwr.anova.test）
#   8 题目要求"不用 aov、用自定义函数手算"
#     8.1 手算 SS、MS、F   8.2 自定义函数 F_ratio + 模拟   8.3 多次两两 t 检验的家庭错误率
#   9 报告写法（填空模板）
# 记号：dat=数据框  y=因变量（数值）  g=分组变量（因子，三个及以上水平）  x1 x2 x3=每组数据各占一列时的列名
# 一个因素、不同的人分在不同组 → 本文件；同一批人测多次 → 12 号文件（重复测量方差分析）；两个组间因素 → 13 号文件（两因素方差分析）
# ==============================================================


# ---- 1 数据格式 ----
# 要求长格式（long format）：一列数值 y，一列分组 g，每个被试一行
# 如果每组数据各占一列（宽格式 wide format：x1 x2 x3 三列），先转成长格式：
library(tidyr)
dat_long <- pivot_longer(dat[c("x1", "x2", "x3")], cols = everything(), names_to = "g", values_to = "y")   # dat_long：长格式数据框，一列分组 g、一列数值 y
#   dat[c(...)] 先选出各组所在的列；names_to 新的分组列（原来的列名变成它的取值）；values_to 新的数值列
# 分组变量必须是因子，数字编码的先转：
dat$g <- factor(dat$g)                                 # 或带标签：factor(dat$g, levels = c(1, 2, 3), labels = c("甲", "乙", "丙"))，见 03 号文件
# 有缺失值的行先去掉：dat <- dat[!is.na(dat$y) & !is.na(dat$g), ]


# ---- 2 描述统计 ----
table(dat$g)                                           # 各组人数
aggregate(y ~ g, data = dat, FUN = function(v) round(mean(v), 3))   # 各组平均数，保留 3 位小数（不舍入直接写 FUN = mean）
aggregate(y ~ g, data = dat, FUN = function(v) round(sd(v), 3))     # 各组标准差，保留 3 位小数（不舍入直接写 FUN = sd）
aggregate(y ~ g, data = dat, FUN = function(v) c(有效人数 = length(v), 平均数 = round(mean(v), 3), 标准差 = round(sd(v), 3)))   # 一次算三个，保留 3 位小数


# ---- 3 方差齐性检验 ----
# 莱文（Levene）检验：不要求各组人数相等，对正态性不敏感（中位数中心化更稳健），推荐；p > α → 方差齐性
# 参数：第一个是数据框，第二个是公式
library(rstatix)
levene_test(dat, y ~ g)
as.data.frame(levene_test(dat, y ~ g))                 # 转成普通数据框展开全部小数，方便按要求保留 3 位小数
# 哈特莱（Hartley）最大 F 比率法：要求各组人数相等，对偏离正态敏感
# library(vartest); hartley.test(y ~ g, data = dat)   # 需要 vartest 包


# ---- 4 方差分析 ----
result <- aov(y ~ g, data = dat)                       # result：方差分析模型，summary() 看 F 和 p；aov(因变量 ~ 自变量, data = 数据框)
summary(result)                                        # g 那一行是处理间，Residuals 是处理内；Df 自由度、Sum Sq 平方和、Mean Sq 均方、F value、Pr(>F) 即 p
print(summary(result), digits = 6)                     # 默认打印会截断小数，要求保留三位小数时加 digits = 6
# 取出数值
summary(result)[[1]]                                   # 方差分析表（数据框）
summary(result)[[1]][["F value"]][1]                   # F 值
summary(result)[[1]][["Df"]]                           # 处理间、处理内自由度
summary(result)[[1]][["Pr(>F)"]][1]                    # p 值（太小显示成 e-10，用 format(..., scientific = FALSE) 展开）
# F 不会是负数，但可以小于 1：处理间均方小于处理内均方，不能拒绝虚无假设


# ---- 5 效应量 ----
library(effectsize)
print(effectsize::eta_squared(result, partial = FALSE), digits = 3)   # η²：小 ≈ 0.01、中 ≈ 0.06、大 ≈ 0.14（digits = 3 保留三位小数）
# 【查冲突】eta_squared 被 rstatix 盖住
# 写 effectsize::eta_squared()
print(cohens_f(result, partial = FALSE), digits = 3)   # Cohen's f：小 0.10、中 0.25、大 0.40
# 结果里的 CI 是对应效应量的 95% 置信区间


# ---- 6 事后检验（整体 F 显著之后才做）----
# 6.1 HSD 检验
TukeyHSD(result)                                       # diff 两组平均数之差；lwr、upr 差值 95% 置信区间；p adj 校正后的 p

# 6.2 邦弗伦尼检验
pairwise.t.test(dat$y, dat$g, p.adjust.method = "bonferroni")   # 矩阵里是校正后的 p，直接和 α 比，不用再校正 α

# 6.3 雪费检验
library(DescTools)
ScheffeTest(result)

# 6.4 emmeans：统一调用三种方法，并给两两比较的效应量
library(emmeans)
em <- emmeans(result, pairwise ~ g)                    # em：边际平均数与两两比较结果，em$emmeans、em$contrasts 分别取；pairwise ~ 分组变量名，默认 Tukey（HSD）
em$emmeans                                             # 各组边际平均数
em$contrasts                                           # 两两比较
em_bonf <- emmeans(result, pairwise ~ g, adjust = "bonferroni")   # 邦弗伦尼；em_bonf：校正后的边际平均数与两两比较
print(summary(em_bonf$contrasts), digits = 6)          # 展开三位小数
emmeans(result, pairwise ~ g, adjust = "scheffe")      # 雪费
as.data.frame(em$contrasts)                            # 转成数据框，方便取数
d_post <- eff_size(em_bonf$emmeans, sigma = sigma(result), edf = df.residual(result))   # 两两比较的 Cohen's d：sigma 是处理内均方的平方根，edf 是处理内自由度
print(summary(d_post), digits = 6)                     # 展开三位小数


# ---- 7 统计检验力与样本量规划 ----
library(pwr)
# pwr.anova.test(k, n, f, sig.level, power)：k 组数、n 每组人数、f Cohen's f、sig.level α、power 检验力；给定四个，求第五个（设为 NULL）
pwr.anova.test(k = 4, n = 25, f = 0.8, sig.level = 0.05, power = NULL)       # 求检验力
res <- pwr.anova.test(k = 4, n = NULL, f = 0.4, sig.level = 0.05, power = 0.80)   # res：样本量规划结果，res$n 是每组人数
res
ceiling(res$n)                                         # 每组人数向上取整
4 * ceiling(res$n)                                     # 总人数 = 组数 × 每组人数


# ---- 8 不用 aov，手算 ----
# 8.1 手算平方和、均方、F
y <- dat$y                                              # y：取出因变量这一列
g <- as.character(dat$g)                                # g：各组的名称（转成字符，按名字取组）
N <- length(y)                                         # 总人数
gs <- unique(g)                                        # 各组名称
k <- length(gs)                                        # 组数
gm <- mean(y)                                          # 总平均数
cat("总自由度", N - 1, "，处理间自由度", k - 1, "，处理内自由度", N - k)
gmean <- n_j <- numeric(k)                             # 各组平均数、各组人数（先建空向量）
names(gmean) <- gs
for (i in 1:k) {
  idx <- g == gs[i]                                    # 第 i 组的位置
  gmean[i] <- mean(y[idx])
  n_j[i] <- sum(idx)
}
ssb <- sum(n_j * (gmean - gm)^2)                       # SS 处理间
ssw <- sum((y - gmean[g])^2)                           # SS 处理内
sst <- ssb + ssw                                       # SS 总
msb <- ssb / (k - 1)                                   # MS 处理间
msw <- ssw / (N - k)                                   # MS 处理内
Fv <- msb / msw                                        # F 比值
round(c(SS总 = sst, SS处理间 = ssb, SS处理内 = ssw, MS处理间 = msb, MS处理内 = msw, F = Fv), 3)
qf(0.95, df1 = k - 1, df2 = N - k)                     # 临界值（α = 0.05）：F 大于它就拒绝虚无假设
pf(Fv, df1 = k - 1, df2 = N - k, lower.tail = FALSE)   # p 值

# 8.2 自定义函数：输入数值向量 y 和分组 g，返回 F 比值（要先运行定义，再调用）
F_ratio <- function(y, g) {
  g <- as.character(g)
  N <- length(y)
  k <- length(unique(g))
  gmean <- tapply(y, g, mean)                          # 各组平均数
  n_j <- tapply(y, g, length)                          # 各组人数
  ssb <- sum(n_j * (gmean - mean(y))^2)
  ssw <- sum((y - gmean[g])^2)
  (ssb / (k - 1)) / (ssw / (N - k))
}
# 参数：y = 数值向量，g = 分组向量
# 返回：F 比值
F_ratio(dat$y, dat$g)                                  # 和 summary(result) 里的 F value 一样
# 模拟：虚无假设成立（所有组来自同一总体）时，F 超过临界值的比例应接近 α
set.seed(123)
g_sim <- factor(rep(1:4, each = 10))                   # 4 组，每组 10 人
F_crit <- qf(0.95, df1 = 3, df2 = 36)                  # F_crit：F 的临界值（α = 0.05）
F_sim <- replicate(10000, F_ratio(rnorm(40, mean = 0, sd = 1), g_sim))   # F_sim：模拟 10000 次得到的 F 比值
mean(F_sim > F_crit)                                   # 拒绝比例，约 0.05

# 8.3 多次两两 t 检验的家庭错误率：6 个两两 t 检验里至少有一个"显著"的比例
#     6 个检验共用同一批组、彼此相关，所以约 21%，不是 1 - 0.95^6 = 26.5%
set.seed(123)
prs <- combn(4, 2)                                     # 4 组两两配对：6 对
fw <- replicate(2000, {                                 # fw：2000 次模拟里「至少一个两两检验显著」的结果
  y_s <- rnorm(40)                                      # y_s：一次模拟抽出的 40 个数值
  # ij：每一对里的两个组号
  any(apply(prs, 2, function(ij)
    t.test(y_s[g_sim == ij[1]], y_s[g_sim == ij[2]], var.equal = TRUE)$p.value < 0.05))
})
mean(fw)


# ---- 9 报告写法（填空模板）----
# 【报告：描述统计】
#   依据 g 分类，各组人数为 [人数]，平均数为 [均值]，标准差为 [标准差]。
# 提醒：独立样本要先报告各组各自的有效样本量。
# 【报告：方差齐性（莱文检验）】
#   莱文检验 F([df1], [df2]) = [F]，p = [p]；p > α，无法拒绝方差齐性的虚无假设，可以认为满足方差齐性。
# 提醒：方差齐性检验的结果也要报告，不能只报方差分析的 F。
# 【报告：单因素方差分析】
#   依据 g 分类，y 的平均数在各组之间差异显著，F([df1], [df2]) = [F]，p [p]，η²p = [值]，属于[小/中/大]效应。
#   不显著：现有样本没有提供充分证据认为各组 y 的平均数存在差异，F([df1], [df2]) = [F]，p = [p]。
# 提醒：单因素设计里 η²p 与 η² 数值相等，参考小 0.01、中 0.06、大 0.14；p 小于 .001 写 p < .001。
# 【报告：事后两两比较】
#   经 [Tukey/邦弗伦尼/雪费] 事后检验，[甲] 组与 [乙] 组差异显著，p = [p]，Cohen's d = [d]，属于[小/中/大]效应。
#   不显著：现有样本没有提供充分证据认为这两组 y 的平均数存在差异，p = [p]。
# 提醒：整体 F 显著之后才做事后；邦弗伦尼直接输出校正后的 p，直接和 α 比，不用再校正 α；d 的定性界限见 10 号文件。
# 【报告：方差分析的检验力与样本量规划】
#   依据 g 分类（[k] 组），预计效应量 f = [f]、α = [α]、目标检验力 [power]，每组至少需要 [n] 人，共 [总人数] 人。
# 提醒：pwr.anova.test 给的 n 是每组人数，向上取整；总人数 = 组数 × 每组人数。
