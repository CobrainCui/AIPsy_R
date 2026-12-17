# ==============================================================
# 04 描述统计
# ==============================================================
# 目录
#   1 频数分布与列联表
#     1.1 频数、相对频数、百分比   1.2 列联表（交叉表）、行列百分比、分组缺失   1.3 累积频数
#   2 分组描述统计
#     2.1 group_by + summarise   2.2 aggregate
#   3 缺失与有效人数
#   4 集中趋势：平均数、中位数、众数
#   5 离散程度：全距、四分位距、方差、标准差
#   6 多个变量一起算：rowMeans、colMeans、apply
#   7 一次输出多个统计量：summary、describe（偏度、峰度、标准误）
#   8 相对位置：百分等级、百分位数
#   9 报告写法（填空模板）
# 记号：dat=数据框  y=要描述的数值变量  g h=分类变量（因子）  x1 x2 x3=几个数值变量  freq=g 的频数表  tab=g 与 h 的列联表  res=按 g 分组汇总出的结果表  v=自定义函数拿到的单个变量的数值  .x=across 依次取到的每一列的数值
# 变量里有缺失值（NA）时，统计函数都要加 na.rm = TRUE
# ==============================================================


# ---- 1 频数分布与列联表 ----
# 1.1 频数、相对频数、百分比
table(dat$g)                                   # 频数表
table(dat$g, useNA = "ifany")                  # 缺失值也单独列出来
prop.table(table(dat$g))                       # 相对频数（比例）
round(prop.table(table(dat$g)) * 100, 1)       # 百分比，保留 1 位小数
as.data.frame(table(dat$g))                    # 频数表转成数据框（类别、频数两列）
# 连续变量先分档再做频数表：分档见 03 号文件 2

# 1.2 列联表（交叉表）：行是第一个变量，列是第二个变量
tab <- table(dat$g, dat$h)                             # tab：g 与 h 的列联表，行是 g、列是 h
tab
addmargins(tab)                                # 加上行合计、列合计
prop.table(tab, margin = 1)                    # 按行求比例（每行加起来是 1）
prop.table(tab, margin = 2)                    # 按列求比例（每列加起来是 1）
round(100 * prop.table(tab, margin = 1), 1)    # 行百分比
round(100 * prop.table(tab, margin = 2), 1)    # 列百分比
tapply(is.na(dat$h), dat$g, sum)               # 按 g 分组看每组 h 的缺失人数（交叉表常考附带项）
as.data.frame(tab)                             # 转成"行类别、列类别、频数"三列的长格式（画图时用）

# 1.3 累积频数
freq <- table(dat$g)                             # freq：g 的频数表（各类别的人数），下面用它算累积频数
cumsum(freq)                                   # 累积频数
cumsum(prop.table(freq))                       # 累积相对频数


# ---- 2 分组描述统计 ----
# 2.1 group_by + summarise：可以自己给每个统计量起名，适合同时算多个
# 提醒：summarise() 返回 tibble（默认只显示 3 位有效数字，会藏掉 round(, 3) 的小数），管道末尾统一接 %>% as.data.frame()
library(tidyverse)
dat %>%
  filter(!is.na(y), !is.na(g)) %>%                    # 同时去掉 y 和 g 缺失的行（避免多出一个 NA 组），n() 就是有效人数
  group_by(g) %>%
  summarise(有效人数 = n(),
            平均数 = round(mean(y), 3),
            标准差 = round(sd(y), 3),
            .groups = "drop") %>%                     # .groups = "drop" 取消分组，不影响后面的操作
  as.data.frame()                                     # 转普通数据框，完整显示三位小数（也可开头设 options(pillar.sigfig = 7)）
# group_by(g)：按 g 分组
# summarise(名字 = 函数)：每组算一个统计量
# n()：这一组的行数，即有效人数

dat %>% group_by(g) %>%                               # 不去掉缺失：用 na.rm = TRUE，有效人数用 sum(!is.na())
  summarise(有效人数 = sum(!is.na(y)),
            缺失人数 = sum(is.na(y)),
            平均数 = round(mean(y, na.rm = TRUE), 3),
            中位数 = round(median(y, na.rm = TRUE), 3),
            .groups = "drop") %>%
  as.data.frame()

dat %>% group_by(g, h) %>%                            # 两个分组变量
  summarise(有效人数 = sum(!is.na(y)),
            平均数 = round(mean(y, na.rm = TRUE), 3),
            标准差 = round(sd(y, na.rm = TRUE), 3),
            .groups = "drop") %>%
  as.data.frame()

dat %>% group_by(g) %>%                               # 几个变量一起算平均数（保留 3 位小数）
  summarise(across(c(x1, x2, x3), ~ round(mean(.x, na.rm = TRUE), 3)), .groups = "drop") %>%   # .x：across 依次取到的每一列
  as.data.frame()

# 存成普通数据框方便打印和导出：
res <- dat %>% group_by(g) %>% summarise(平均数 = round(mean(y, na.rm = TRUE), 3), .groups = "drop") %>% as.data.frame()   # res：各组平均数的结果表（普通数据框）
res

# 2.2 aggregate：aggregate(数值变量 ~ 分组变量, 数据框, FUN = 统计函数)（本身就是普通数据框，不会被截断）
# 左边 y 是要算的数值变量
# 右边 g 是分组变量
# data = 数据框  FUN = 统计函数（不舍入直接写 FUN = mean / FUN = sd）
aggregate(y ~ g, data = dat, FUN = function(v) round(mean(v), 3))              # 各组平均数，保留 3 位小数（有缺失的行自动去掉）
aggregate(y ~ g, data = dat, FUN = function(v) round(sd(v), 3))                # 各组标准差，保留 3 位小数
aggregate(y ~ g, data = dat, FUN = length)                                     # 各组有效人数
aggregate(y ~ g + h, data = dat, FUN = function(v) round(mean(v), 3))          # 两个分组变量，保留 3 位小数
aggregate(cbind(x1, x2) ~ g, data = dat, FUN = function(v) round(mean(v), 3))  # 几个数值变量（注意：任一列有 NA 会整行剔除；缺失位置不同时改用上面的 across）
aggregate(y ~ g, data = dat, FUN = function(v) c(有效人数 = length(v), 平均数 = round(mean(v), 3), 标准差 = round(sd(v), 3)))       # 单分组一次算三个，保留 3 位小数；v：这一组里 y 的数值
aggregate(y ~ g + h, data = dat, FUN = function(v) c(有效人数 = length(v), 平均数 = round(mean(v), 3), 标准差 = round(sd(v), 3)))   # 双分组一次算三个，保留 3 位小数


# ---- 3 缺失与有效人数 ----
sum(is.na(dat$y))                              # 缺失个数
mean(is.na(dat$y))                             # 缺失比例
sum(!is.na(dat$y))                             # 有效人数
colSums(is.na(dat))                            # 每个变量缺失个数


# ---- 4 集中趋势 ----
mean(dat$y, na.rm = TRUE)                      # 平均数
median(dat$y, na.rm = TRUE)                    # 中位数
library(DescTools)
Mode(dat$y, na.rm = TRUE)                      # 众数（DescTools 包）
names(which.max(table(dat$y)))                 # 众数的另一种写法：频数最高的取值
# 逻辑变量也能求平均：mean(is.na(dat$y)) 就是缺失比例（TRUE 当 1，FALSE 当 0）


# ---- 5 离散程度 ----
range(dat$y, na.rm = TRUE)                     # 最小值和最大值
max(dat$y, na.rm = TRUE) - min(dat$y, na.rm = TRUE)   # 全距
diff(range(dat$y, na.rm = TRUE))               # 全距，另一种写法
IQR(dat$y, na.rm = TRUE)                       # 四分位距
var(dat$y, na.rm = TRUE)                       # 方差（样本方差，除以 n-1）
sd(dat$y, na.rm = TRUE)                        # 标准差（样本标准差，除以 n-1）
sqrt(mean((dat$y - mean(dat$y, na.rm = TRUE))^2, na.rm = TRUE))   # 总体标准差（除以 n）手算


# ---- 6 多个变量一起算 ----
rowMeans(dat[c("x1", "x2", "x3")], na.rm = TRUE)   # 每一行（每个人）的平均数
colMeans(dat[c("x1", "x2", "x3")], na.rm = TRUE)   # 每一列（每个变量）的平均数
rowSums(dat[c("x1", "x2", "x3")], na.rm = TRUE)    # 每行加和
colSums(dat[c("x1", "x2", "x3")], na.rm = TRUE)    # 每列加和
# apply(数据, MARGIN, 函数, 函数的其他参数)：MARGIN = 1 按行（每个人），MARGIN = 2 按列（每个变量）
# MARGIN = 1 按行（每个人）
# MARGIN = 2 按列（每个变量）
apply(dat[c("x1", "x2", "x3")], 2, sd, na.rm = TRUE)                       # 每个变量的标准差
apply(dat[c("x1", "x2", "x3")], 2, quantile, probs = 0.9, na.rm = TRUE)    # 每个变量的第 90 百分位数
apply(dat[c("x1", "x2", "x3")], 1, function(v) mean(sort(v, decreasing = TRUE)[1:2]))   # 每个人最高两个分数的平均（逐行自定义函数）；v：这一行（这个人）的三个数值


# ---- 7 一次输出多个统计量 ----
summary(dat$y)                                 # 最小值、第一四分位数、中位数、平均数、第三四分位数、最大值、NA 个数
library(psych)
print(psych::describe(dat$y), digits = 3)                     # 默认只打 2 位小数，加 digits = 3 保留三位小数；加 psych:: 防被 Hmisc 盖住
print(psych::describe(dat[c("x1", "x2", "x3")]), digits = 3)  # 几个变量一起


# ---- 8 相对位置 ----
ecdf(dat$y)(75)                                # 百分等级：小于或等于 75 的比例（乘 100 就是百分等级）
quantile(dat$y, probs = 0.85, na.rm = TRUE)    # 百分位数：第 85 百分位数；probs = 要的百分位对应的比例（0 到 1）
quantile(dat$y, probs = c(0.1, 0.25, 0.5, 0.75, 0.9), na.rm = TRUE)   # 多个百分位数
# 标准分数（Z 分数、T 分数）见 03 号文件 5


# ---- 9 报告写法（填空模板）----
# 【报告：平均数与标准差】
#   y 的平均数为 [平均数]，标准差为 [标准差]，有效人数 n = [有效人数]。
#   依据 g 分组，[甲] 组 y 的平均数为 [平均数]，标准差为 [标准差]（n = [有效人数]）；[乙] 组……各组逐个写。
#   同时给出区间时写：平均数 [平均数]，95% CI [下限, 上限]（区间估计见 09 号文件）。
# 提醒：人数写整数，平均数与标准差保留三位小数；不要把标准误当成标准差；有缺失就写有效人数。
# 【报告：频数与百分比】
#   g 各类的频数为：[甲] 类 [频数] 人，占 [百分比]%；[乙] 类 [频数] 人，占 [百分比]%；合计 [总人数] 人。
#   连续变量要先分档再写频数：y 在 [区间一] 内有 [频数] 人，占 [百分比]%。
# 提醒：百分比保留一位小数；比例加起来是 1、百分比加起来是 100%，两种写法不要混；频数表和直方图的区间边界要统一。
# 【报告：交叉表的行百分比与列百分比】
#   在 g 的 [甲] 类中，h 为 [乙] 类的有 [频数] 人，占该类的 [行百分比]%（行百分比，每行加起来是 100%）。
#   在 h 的 [乙] 类中，g 为 [甲] 类的有 [频数] 人，占该类的 [列百分比]%（列百分比，每列加起来是 100%）。
# 提醒：写清是行百分比还是列百分比；频数和百分比必须来自同一张列联表。
# 【报告：偏度与峰度】
#   y 的分布偏度为 [偏度]，峰度为 [峰度]；两者都在 -1 到 1 之间，可以认为与正态分布较接近。
#   超出 -1 到 1 时写：y 的分布明显[偏斜/尖峭]，与正态分布差别较大。
# 提醒：偏度、峰度只是描述，不能代替正态性检验（见 07 号文件），不要据此写"正态"或"非正态"的检验结论。
# 【报告：缺失比例与有效人数】
#   y 的缺失人数为 [缺失人数]，缺失比例为 [缺失比例]（即 [缺失百分比]%），有效人数 n = [有效人数]。
#   被试缺失比例超过 [阈值] 的按题目规定处理（"超过"用 >，不是 >=）。
# 提醒：缺失值的编码按数据说明文件判断，不要自己猜，也不要自己模拟数据。
# 【报告：描述统计与推断的衔接】
#   描述统计只报数字，不写"显著"；组间差异是否显著要另做检验（见 08–13 号文件）。
#   显著时写：依据 g 分组，y 的平均数在两组之间差异显著，t([df]) = [t]，p [p]，95% CI [下限, 上限]。
#   不显著时写：现有样本没有提供充分证据认为两组 y 的平均数存在差异，t([df]) = [t]，p = [p]。
# 提醒：报告顺序是描述统计 → 前提检验 → 主检验 → 效应量 → 事后检验；p 小于 .001 写 p < .001，不要写 p = .000。
