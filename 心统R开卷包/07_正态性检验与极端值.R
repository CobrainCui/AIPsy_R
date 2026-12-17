# ==============================================================
# 07 正态性检验与极端值
# ==============================================================
# 目录
#   1 正态性检验
#     1.1 夏皮罗-威尔克（Shapiro-Wilk）检验   1.2 分组检验   1.3 图形：Q-Q 图   1.4 偏度和峰度
#   2 极端值
#     2.1 箱线图法（1.5 倍四分位距）   2.2 分组找极端值（含各组极端值个数）   2.3 三个标准差准则（Z 分数）
#   3 报告写法（填空模板）
# 记号：dat=数据框  y=要检验的数值变量  g=分组变量（因子）  v=分组函数里拿到的每组数值  out3=新生成的极端值标记列（1 是极端值）
# 直方图、箱线图怎么画见 05 号文件
# ==============================================================


# ---- 1 正态性检验 ----
# 1.1 夏皮罗-威尔克检验：虚无假设"总体服从正态分布"；p > α 不能拒绝，没有证据表明偏离正态
y_ok <- dat$y[!is.na(dat$y)]                           # 先去掉缺失值；y_ok：去掉缺失后的 y，length(y_ok) 是有效人数
length(y_ok)                                           # 有效人数（题目常要求报告）
shapiro.test(y_ok)                                     # W 和 p
res <- shapiro.test(y_ok)   # res：夏皮罗-威尔克检验结果，res$statistic 是 W，res$p.value 是 p
res$statistic                                          # W
res$p.value                                            # p

# 1.2 分组分别检验
tapply(dat$y, dat$g, function(v) shapiro.test(v[!is.na(v)])$p.value)   # 各组的 p
#   tapply(数值, 分组, 函数)：按 g 分组各算一次
#   v = 函数里拿到的这一组的数值
library(dplyr)
dat %>% filter(!is.na(y), !is.na(g)) %>% group_by(g) %>%
  summarise(有效人数 = n(),
            W = round(shapiro.test(y)$statistic, 3),
            p = shapiro.test(y)$p.value, .groups = "drop") %>%
  as.data.frame()                                      # 转普通数据框展开全部小数（p 不做 round，避免极小 p 变成 0）
#   .groups = "drop" 算完就取消分组

# 1.3 Q-Q 图（分位数-分位数图）：点大致落在直线附近 → 接近正态；明显偏离直线 → 可能不是正态
library(ggplot2)
ggplot(dat, aes(sample = y)) + stat_qq() + stat_qq_line() + labs(title = "Q-Q图")   # stat_qq 画点，stat_qq_line 画参考直线
qqnorm(dat$y); qqline(dat$y)                           # 基础绘图的写法

# 1.4 偏度（skewness）和峰度（kurtosis）
library(psych)
print(psych::describe(dat$y), digits = 3)              # skew 偏度，kurtosis 峰度（正态为 0），se 标准误；默认只打 2 位小数，加 digits = 3
# 偏度 > 0 右偏（右侧尾巴长），< 0 左偏；峰度 > 0 比正态尖峭，< 0 比正态扁平
# 一般偏度和峰度都在 -1 到 1 之间，认为与正态分布较接近


# ---- 2 极端值 ----
# 2.1 箱线图法：小于 Q1 - 1.5×IQR 或大于 Q3 + 1.5×IQR 的值
boxplot.stats(dat$y)$out                               # 极端值的数值（自动忽略 NA）
which(dat$y %in% boxplot.stats(dat$y)$out)             # 极端值所在行号
dat[which(dat$y %in% boxplot.stats(dat$y)$out), ]      # 极端值所在的整行
# boxplot.stats 返回的列表：stats（下须线、Q1、中位数、Q3、上须线）、n（有效个数）、conf、out（极端值）

# 手算（Q1 Q3 用 quantile，ggplot 画出的箱线图也是这个算法；boxplot.stats 的四分位数算法略有不同，个别数据结果会有出入）
q <- quantile(dat$y, probs = c(0.25, 0.75), na.rm = TRUE)   # q：Q1 和 Q3 两个分位数，q[1] 是 Q1，q[2] 是 Q3
#   probs = 要算的分位点  na.rm = TRUE 忽略缺失
iqr <- q[2] - q[1]                                     # 四分位距；iqr：四分位距 IQR
lower <- q[1] - 1.5 * iqr                              # 下界；lower：箱线图法的下界，比它小的值是极端值
upper <- q[2] + 1.5 * iqr                              # 上界；upper：箱线图法的上界，比它大的值是极端值
c(Q1 = q[[1]], Q3 = q[[2]], IQR = iqr, 下界 = lower, 上界 = upper)
dat$y[!is.na(dat$y) & (dat$y < lower | dat$y > upper)]   # 极端值（超出上下界的数值）
sum(!is.na(dat$y) & (dat$y < lower | dat$y > upper))     # 极端值个数

# 2.2 分组找极端值（每组各自的箱线图，同时给出上下界与极端值个数）
tapply(dat$y, dat$g, function(v) boxplot.stats(v)$out)         # 每组的极端值
dat %>% filter(!is.na(y), !is.na(g)) %>% group_by(g) %>%       # 每组的 Q1、Q3、IQR、上下界及极端值个数（与 ggplot 箱线图一致）
  summarise(有效人数 = n(),
            Q1 = quantile(y, 0.25, na.rm = TRUE),
            Q3 = quantile(y, 0.75, na.rm = TRUE),
            IQR = IQR(y, na.rm = TRUE),
            下界 = Q1 - 1.5 * IQR,
            上界 = Q3 + 1.5 * IQR,
            极端值个数 = sum(y < 下界 | y > 上界),
            .groups = "drop") %>%
  as.data.frame()                                              # 转普通数据框，完整显示各组上下界小数

# 2.3 三个标准差准则：|Z| > 3 的值
z <- as.vector(scale(dat$y))                           # Z 分数；z：每个值的 Z 分数（标准分数见 03 号文件 5）
outlier_z <- abs(z) > 3                                # 逻辑向量，TRUE 是极端值；outlier_z：TRUE 的那些行是极端值
sum(outlier_z, na.rm = TRUE)                           # 极端值个数
which(outlier_z)                                       # 行号
dat$y[which(outlier_z)]                                # 数值
dat$out3 <- ifelse(abs(z) > 3, 1, 0)                   # 新变量：1 = 极端值，0 = 不是；out3：新列，1 是极端值，0 不是


# ---- 3 报告写法（填空模板）----
# 【报告：正态性检验（夏皮罗-威尔克）】
#   有效人数 n = [n]。y 的正态性检验结果为 W = [W]，p = [p]；p > α，无法拒绝正态性的虚无假设，可以认为 y 近似服从正态分布。
#   显著偏离正态时：W = [W]，p [p]；p ≤ α，拒绝正态性的虚无假设，y 的分布显著偏离正态。
# 提醒：p > α 只说明现有样本没有提供充分证据认为 y 偏离正态，不要写「接受正态性」；p 小于 .001 写 p < .001。
# 【报告：Q-Q 图】
#   Q-Q 图上 y 的各点大致落在参考直线附近，可以认为 y 的分布接近正态。
#   明显偏离时：Q-Q 图上 y 的各点在两端明显偏离参考直线，提示 y 的分布偏离正态。
# 提醒：图形只作判断依据，要和 W、p 一起报告；直方图、箱线图画法见 05 号文件。
# 【报告：极端值（箱线图法）】
#   按 1.5 倍四分位距准则，y 共有 [个数] 个极端值；Q1 = [Q1]，Q3 = [Q3]，IQR = [IQR]，下界 = [下界]，上界 = [上界]。
#   极端值的数值为 [数值]，所在行号为 [行号]。
# 提醒：题目要求统计极端值个数时必须写出个数；要行号用 which()，要数值用逻辑向量作索引。
# 【报告：极端值（三个标准差准则）】
#   按三个标准差准则（|Z| > 3），y 共有 [个数] 个极端值，其 Z 分数为 [Z 值]。
#   处理说明：这些极端值[保留/剔除]，剔除后有效人数为 [人数]；报告里要写明处理方式与理由。
# 提醒：缺失值不算极端值；是否剔除按题目要求，不要自己悄悄删掉；剔除会改变结果。
