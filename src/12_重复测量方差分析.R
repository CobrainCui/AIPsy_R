# ==============================================================
# 12 重复测量单因素方差分析
# ==============================================================
# 目录
#   1 数据格式：长格式还是宽格式
#   2 宽格式 ↔ 长格式
#   3 描述统计
#     3.1 各时间点的平均数、标准差   3.2 各时间点两两相关
#   4 重复测量方差分析
#     4.1 aov + Error（基础函数，不给球形检验）
#     4.2 aov_ez（afex 包，推荐）：莫奇利球形检验、GG 与 HF 校正
#     4.3 校正后的方差分析表：anova、nice
#   5 效应量：η²p、η²、Cohen's f
#   6 事后比较（emmeans）
#   7 统计检验力与样本量规划（pwrss 的 power.f.mixed.anova）
#   8 只有两次测量时：配对 t 检验与 F 的关系
#   9 用 R 自带数据练习（sleep、lme4 的 sleepstudy）
#
# 使用提示：每小段代码后面紧跟【输出怎么看】和【报告怎么写】，照着控制台抄数填空即可
# 记号：dat=宽格式数据框  dat_long=长格式数据框  id=被试编号  time=测量时间（因子）  y=因变量（数值）  x1 x2 x3=同一批人的三次测量
# 同一批人测多次 → 本文件；不同的人分在不同组 → 11 号文件
# ==============================================================


# ---- 1 数据格式 ----
# 长格式（long format）：每个被试每次测量占一行，列：id、time、y。aov、aov_ez、画图都要长格式
# 宽格式（wide format）：每个被试占一行，每次测量各占一列，列：id、x1、x2、x3。算两两相关、配对 t 检验用宽格式
# 拿到的是哪种，用 head(dat, 3) 看：同一个 id 出现好几行是长格式；每个 id 一行是宽格式


# ---- 2 宽格式 ↔ 长格式 ----
dat_cc <- dat[complete.cases(dat[, c("x1", "x2", "x3")]), ]   # 重复测量要求各时间点都完整，先用 complete.cases 剔除任一时间点缺失的行（老师推荐写法）
library(tidyr)
dat_long <- pivot_longer(dat_cc, cols = c(x1, x2, x3), names_to = "time", values_to = "y")   # dat_long：长格式数据框，每个被试每次测量一行（宽 → 长）
#   cols 要合并的列（也可写 x1:x3）；names_to 新列名，原来的列名变成它的取值；values_to 新列名，原来的数值放进这里
dat_long$time <- factor(dat_long$time, levels = c("x1", "x2", "x3"), labels = c("1个月", "3个月", "6个月"))   # 因子，按测量先后排顺序，labels 是显示名
dat_long$id <- factor(dat_long$id)                     # id 也要是因子（aov 的 Error 项需要）
# names_from 原来的时间列；values_from 数值列
dat_wide <- pivot_wider(dat_long, names_from = time, values_from = y)                      # dat_wide：宽格式数据框，每个被试一行（长 → 宽）


# ---- 3 描述统计 ----
# 3.1 各时间点的平均数和标准差
library(dplyr)
dat_long %>% group_by(time) %>%
  summarise(有效人数 = sum(!is.na(y)), 平均数 = round(mean(y, na.rm = TRUE), 3), 标准差 = round(sd(y, na.rm = TRUE), 3), .groups = "drop") %>%
  as.data.frame()                                      # 转普通数据框，避免 tibble 按 3 位有效数字截断 round(, 3)
# .groups = "drop"：算完不保留分组
# 3.2 各时间点之间的相关（用宽格式；重复测量的观测之间不独立，相关通常较高）
round(cor(dat[c("x1", "x2", "x3")], use = "complete.obs"), 3)   # use = "complete.obs"：只用成对完整的观测

# 【输出怎么看】
#   3.1 每一行是一个时间点（如 1个月、3个月、6个月），直接抄有效人数、平均数、标准差。
#   3.2 输出一个对称矩阵，对角线都是 1，非对角线是任意两个时间点之间的皮尔逊相关 r；
#       重复测量里同一个人的分数往往高度相关，算检验力时 rho.within 就参考这些相关系数。


# ---- 4 重复测量方差分析 ----

# 4.1 基础函数 aov：公式里加被试内误差项 Error(id / time)，用来区分被试间误差和被试内误差
summary(aov(y ~ time + Error(id / time), data = dat_long))   # 不提供球形检验和校正

# 4.2 afex 包的 aov_ez：id 被试编号、dv 因变量名、data 长格式数据、within 被试内因素（这三个名字写成带引号的字符串）
library(afex)
m <- aov_ez(id = "id", dv = "y", data = dat_long, within = "time")   # m：aov_ez 的结果对象，summary(m) 看球形检验和 GG/HF 校正
summary(m)
# summary 一次给出三部分：
#   Univariate Type III Repeated-Measures ANOVA：未校正的结果（球形假设成立时用）
#   Mauchly Tests for Sphericity：莫奇利球形检验，p < α 拒绝球形假设
#   Greenhouse-Geisser and Huynh-Feldt Corrections：GG 校正和 HF 校正（Pr(>F) 是校正后的 p；GG eps、HF eps 是校正系数 ε）
# 球形假设不满足时，报告校正后的结果；GG 偏保守（ε 估计更小），HF 较宽松
# 校正：两个自由度都乘以 ε（校正后自由度 = ε × 原自由度，所以通常不是整数）

# 4.3 校正后的方差分析表
anova(m)                                               # 默认 GG 校正：df 已校正，ges 是广义 η²
print(anova(m, correction = "GG", es = "pes"), digits = 6)   # GG 校正 + 偏 η²（pes）并展开小数（要求保留三位小数时推荐）
anova(m, correction = "HF", es = "pes")                # 换成 HF 校正；correction = "none" 不校正
nice(m)                                                # anova 的美化版本

# 【输出怎么看（先看球形检验，再决定抄未校正还是校正！）】
#   第 1 步：在 summary(m) 里找「Mauchly Tests for Sphericity」（莫奇利球形检验）
#     Test statistic = 莫奇利检验统计量 W
#     p-value        = 球形检验的 p 值（注意：只有 2 个时间点时不会出现球形检验，因为 2 水平自动满足球形！）
#
#     怎么判断：
#       p > 0.05 → 球形假设成立   → 去抄【未校正】结果（Univariate Type III 表里 time 那一行，或 anova(m, correction = "none")）
#       p ≤ 0.05 → 球形假设不成立 → 去抄【GG 校正】结果（直接看 4.3 的 print(anova(m, correction = "GG", es = "pes"), digits = 6) 最省事！）
#
#   第 2 步：在 summary(m) 的「Greenhouse-Geisser and Huynh-Feldt Corrections」里看校正系数：
#     GG eps         = 格林豪斯-盖瑟校正系数 ε（越偏离 1 说明违反球形越严重）
#     Pr(>F[GG])     = GG 校正后的 p 值
#     HF eps         = 休恩-费尔特校正系数 ε
#     Pr(>F[HF])     = HF 校正后的 p 值
#
#   第 3 步：在 anova(m, correction = "GG", es = "pes") 里抄正式报告数字（已帮你把自由度乘好 ε！）：
#     num Df         = 分子自由度 df1（校正后通常是小数，照抄不要凑整！）
#     den Df         = 分母自由度 df2（校正后通常是小数）
#     MSE            = 均方误差
#     F              = F 统计量
#     pes            = 偏 η²（η²p；如果跑的是 anova(m)，这一列叫 ges，是广义 η²）
#     Pr(>F)         = 最终要报的 p 值（≤ 0.05 差异显著，继续做第 6 节事后比较）
#
#   提醒：summary(m) 的第一张表里有一行叫 (Intercept)（截距项），不要看它！只看你的变量 time 那一行！


# ---- 5 效应量 ----
library(effectsize)
print(effectsize::eta_squared(m), digits = 3)                 # 偏 η²（η²p，默认 partial = TRUE；effectsize 默认只打 2 位，加 digits = 3）
# 【查冲突】eta_squared 被 rstatix 盖住
# 写 effectsize::eta_squared()
print(effectsize::eta_squared(m, partial = FALSE), digits = 3)   # 总的 η²（单因素重复测量里要 η² 必须写 partial = FALSE）
print(cohens_f(m), digits = 3)                                # 偏 Cohen's f
print(cohens_f(m, partial = FALSE), digits = 3)               # Cohen's f
# 单因素重复测量里 η² 和广义 η²（ges）数值相等；效应量参考：η² 小 0.01、中 0.06、大 0.14

# 【输出怎么看（效应量）】
#   Eta2 (partial) = 偏 η²（η²p），和 anova(..., es = "pes") 里的 pes 相同
#   Eta2           = 总 η²（partial = FALSE），在单因素重复测量里等于广义 η²（ges）
#   参考标准：小 ≈ 0.01，中 ≈ 0.06，大 ≈ 0.14
#
# 【报告怎么写（重复测量方差分析 + 效应量）】
#   情况 A：球形假设成立（莫奇利 p > α）
#     莫奇利球形检验结果显示 W = [W]，p = [p]，p > α，无法拒绝球形假设，采用未校正的结果。
#     显著时：  重复测量方差分析显示，各时间点 y 的平均数差异显著，
#               F([num Df], [den Df]) = [F]，p [p]，η²p = [pes]（或 ges = [ges]），属于[小/中/大]效应。
#     不显著时：现有样本没有提供充分证据认为各时间点 y 的平均数存在差异，
#               F([num Df], [den Df]) = [F]，p = [p]。
#
#   情况 B：球形假设不成立（莫奇利 p ≤ α）
#     莫奇利球形检验结果显示 W = [W]，p [p]，p ≤ α，拒绝球形假设，
#     采用格林豪斯-盖瑟（GG）校正后的结果（ε = [GG eps]）。
#     显著时：  各时间点 y 的平均数差异显著，
#               F([num Df], [den Df]) = [F]，p [p]，η²p = [pes]（或 ges = [ges]），属于[小/中/大]效应。
#     不显著时：现有样本没有提供充分证据认为各时间点 y 的平均数存在差异，
#               F([num Df], [den Df]) = [F]，p = [p]。
#
#   提醒：
#     1. GG 校正后的自由度通常不是整数，直接照抄 anova(m, correction = "GG") 里的 num Df 和 den Df。
#     2. GG 偏保守、HF 较宽松，题目指定哪种就用哪种，没指定默认 GG。


# ---- 6 事后比较 ----
library(emmeans)
em <- emmeans(m, pairwise ~ time)                      # em：各时间点的边际平均数与两两比较结果，em$contrasts 取比较表；直接用 aov_ez 的结果，默认 Tukey（HSD）
em$contrasts
em_bonf <- emmeans(m, pairwise ~ time, adjust = "bonferroni")     # 邦弗伦尼；校正后的 p 直接和 α 比
print(summary(em_bonf$contrasts), digits = 6)          # 展开三位小数
as.data.frame(em$contrasts)
# 球形假设不满足时：主效应报告 GG 校正后的 F，事后比较报告 emmeans 的两两比较结果，两者并列

# 【输出怎么看（emmeans 事后比较）】
#   contrast = 哪两个时间点在比（如 "1个月 - 3个月"，estimate 为负说明 3个月 > 1个月）
#   estimate = 两个时间点的平均数之差
#   SE       = 差值的标准误
#   df       = 自由度
#   t.ratio  = t 统计量
#   p.value  = 校正后的 p 值（直接和 0.05 比！≤ 0.05 说明这两个时间点差异显著）
#
# 【报告怎么写（事后比较）】
#   显著的时间点对：
#     经 [Tukey / 邦弗伦尼] 事后检验，[时间点1] 与 [时间点2] 的平均数差异显著，
#     均值差 = [estimate]，t([df]) = [t.ratio]，p [p.value]。
#
#   不显著的时间点对：
#     现有样本没有提供充分证据认为 [时间点1] 与 [时间点2] 的平均数存在差异，p = [p.value]。
#
#   提醒：球形假设不满足时，主效应报告 GG 校正后的 F，事后比较报告 emmeans 的两两比较，两者并列呈现。


# ---- 7 统计检验力与样本量规划 ----
library(pwrss)
# eta.squared 以偏 η² 的形式输入；factor.levels = c(组间因素的组数, 重复测量次数)，单组三次测量是 c(1, 3)
# rho.within 重复测量之间的相关（默认 0.5）；epsilon 非球形校正系数（1 = 满足球形，小于 1 表示校正）
# n.total 总人数；alpha 显著性水平；power 检验力；effect = "within" 看被试内效应
# 输出里有 "<<" 的行是要看的结果
power.f.mixed.anova(eta.squared = 0.12, factor.levels = c(1, 3), rho.within = 0.8, epsilon = 0.752,
                    n.total = 100, alpha = 0.05, power = NULL, effect = "within")      # 求检验力（power 设为 NULL）
power.f.mixed.anova(eta.squared = 0.12, factor.levels = c(1, 3), rho.within = 0.8, epsilon = 0.752,
                    n.total = NULL, alpha = 0.05, power = 0.80, effect = "within")     # 求样本量（n.total 设为 NULL，自动向上取整）
power.f.mixed.anova(eta.squared = 0.06, factor.levels = c(1, 4), epsilon = 1,
                    n.total = NULL, alpha = 0.05, power = 0.80, effect = "within")     # 四次测量，满足球形（epsilon = 1）
# 其他条件不变，rho.within 越低，检验力越低，需要的样本量越大

# 【输出怎么看（pwrss::power.f.mixed.anova）】
#   控制台输出会打印一大段文字，不要慌，直接找带箭头「<<」的那一行！
#     求检验力时：带 << 的行是 power = ...   → 抄这个检验力
#     求样本量时：带 << 的行是 n.total = ... → 抄这个总人数（单组重复测量本身就是总人数，且已自动向上取整）
#
# 【报告怎么写（重复测量的检验力与样本量规划）】
#   求样本量：
#     针对 [k] 次重复测量方差分析，在预计偏 η²p = [值]、重复测量间相关 ρ = [rho]、
#     非球形校正系数 ε = [epsilon]、α = [α]、目标检验力 [power] 的条件下，至少需要总样本 [n.total] 人。
#
#   求检验力：
#     在总样本 [n.total] 人、偏 η²p = [值]、ρ = [rho]、ε = [epsilon]、α = [α] 的条件下，
#     统计检验力为 [power]。
#
#   提醒：其他条件不变时，重复测量之间的相关 ρ 越低，检验力越低，需要的样本量越大。


# ---- 8 只有两次测量 ----
tt <- t.test(dat$x2, dat$x1, paired = TRUE)            # tt：配对样本 t 检验结果，tt$statistic 是 t 值
round(tt$statistic^2, 4)                               # t 的平方 = 两个水平的重复测量方差分析里的 F

# 【输出怎么看】
#   只有 2 次测量时，配对样本 t 检验与重复测量方差分析完全等价：F = t²，p 值完全相同。


# ---- 9 用 R 自带数据练习 ----
# sleep 数据：extra 因变量、group 测量条件（1、2）、ID 被试，已经是长格式
m2 <- aov_ez(id = "ID", dv = "extra", data = sleep, within = "group")   # m2：sleep 数据的重复测量方差分析结果
summary(m2)
# lme4 包的 sleepstudy：Reaction 因变量、Days 天数、Subject 被试，长格式
# install.packages("lme4")
data("sleepstudy", package = "lme4")
ss <- filter(sleepstudy, Days %in% c(0, 3, 6, 9))      # ss：只取其中几个时间点的长格式数据（%in% 见 02 号文件 3）
ss$Days <- factor(ss$Days)
m3 <- aov_ez(id = "Subject", dv = "Reaction", data = ss, within = "Days")   # m3：sleepstudy 数据的重复测量方差分析结果
summary(m3)
print(effectsize::eta_squared(m3), digits = 3)
emmeans(m3, pairwise ~ Days, adjust = "bonferroni")
