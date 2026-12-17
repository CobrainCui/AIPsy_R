# ==============================================================
# 02 数据处理小工具
# ==============================================================
# 目录
#   1 读入与查看数据
#   2 缺失值（看缺失、分组缺失、把 99 / 999 / 0 改成 NA、去掉缺失）
#   3 筛选行（filter、位置筛选、随机抽样）
#   4 长格式与宽格式互换
#   5 结果怎么展开显示、保留小数与导出
#   6 选择列、重命名
#   7 排序
#   8 合并数据框（纵向、横向、按标识符）
#   9 数据类型转换
#   10 管道操作符
# 记号：dat=数据框  id=被试编号列  g=分组列  x=某个数值列  x1 x2 x3=宽格式里同一变量的三次测量  d1 d2 d3=另外的数据框  v=要一起处理的变量名向量  dat_a=按 g 筛选出的数据框  dat_r=改名用的副本  rn=行名转成的列  dat_long=转成长格式后的数据框  dat_wide=转回宽格式后的数据框  time=长格式里第几次测量这一列  y=长格式里的分数列  res=按 g 分组汇总出的结果表  新名字=改名后的列名
# ==============================================================


# ---- 1 读入与查看数据 ----
# 1.1 读入（文件名按题目要求写，文件放在工作目录里）
dat <- read.csv("文件名.csv")                          # dat：读进来的数据框，后面各节都在它上面操作；csv 文件
dat <- read.csv("文件名.csv", header = FALSE)          # 第一行不是变量名时（列名自动变 V1 V2 ...）
dat <- read.csv("文件名.csv", fileEncoding = "GBK")    # 中文乱码时依次试 "GBK" "UTF-8" "UTF-8-BOM"
dat <- read_excel("文件名.xlsx")                       # Excel 文件（readxl 包），指定工作表 sheet = 2
dat <- read_sav("文件名.sav")                          # SPSS 文件（haven 包）
data("iris", package = "datasets")                     # 载入 R 包自带数据集（如 lme4、carData、ISLR2 等，按题目写数据集名和包名）
getwd()                                                # 查看工作目录
setwd("D:/路径")                                       # 修改工作目录

# 1.2 查看数据
str(dat)        # 数据结构：行数、列数、每列类型（读入对不对，先看这个）
head(dat)       # 前 6 行；head(dat, n = 10) 前 10 行
dim(dat)        # 行数和列数
nrow(dat)       # 行数，即样本量
ncol(dat)       # 列数，即变量个数
names(dat)      # 变量名
summary(dat)    # 每列的最小值、四分位数、平均数、缺失个数
View(dat)       # 表格窗口（RStudio）
table(dat$g)    # 分类变量各类别人数
unique(dat$g)   # 有哪几个取值

# 【输出怎么看（str(dat) 读入自检）】
#   'data.frame': 120 obs. of 8 variables  → 共有 120 行（被试）、8 列（变量）
#   $ 变量名 : int / num  → 数值型（可以直接做平均数、t 检验、回归）
#   $ 变量名 : chr        → 字符型（文字；做分组分析前建议转成 factor）
#   $ 变量名 : Factor w/ 3 levels ... → 因子型（带 3 个分组水平，引号里的顺序就是 levels 顺序）
#   如果只有 1 列、或者列名全是乱码（如 X...），说明分隔符或编码不对，换 1.1 的 fileEncoding 重读！


# ---- 2 缺失值 ----
# 2.1 看缺失
sum(is.na(dat$x))                       # 某一列缺失个数
colSums(is.na(dat))                     # 每个变量缺失个数
data.frame(变量 = names(dat), 缺失人数 = colSums(is.na(dat)), row.names = NULL)   # 整理成表；row.names = NULL 不把行名写成一列
mean(is.na(dat$x))                      # 某一列缺失比例
sum(!is.na(dat$x))                      # 某一列有效人数
sum(complete.cases(dat$x1, dat$x2))     # 两个变量成对完整的有效人数（相关、配对检验常用）
tapply(is.na(dat$x), dat$g, sum)        # 按 g 分组看每组 x 的缺失人数

# 2.2 把缺失编码改成 NA（题目会说明 99、999、0 等是缺失）
dat$x[dat$x == 99] <- NA                # 一列

v <- c("x1", "x2", "x3")                # v：要一起处理的变量名向量（多列同时改），下面用 dat[v] 取出这些列
dat[v][dat[v] == 99 & !is.na(dat[v])] <- NA

# 2.3 去掉缺失
na.omit(dat)                                      # 去掉任何一列有 NA 的行
dat[complete.cases(dat), ]                        # 同上
dat[complete.cases(dat[, c("x1", "x2", "x3")]), ] # 只看指定几列都完整才保留（重复测量等常考，老师推荐写法）
dat[!is.na(dat$x), ]                              # 只看 x 这一列：x 有值的行
# 算平均数等统计量时不删行，直接加 na.rm = TRUE：mean(dat$x, na.rm = TRUE)


# ---- 3 筛选行 ----
library(tidyverse)
# 3.1 filter 的常见用法（只显示结果；要保存必须赋值回去：dat <- filter(dat, ...)）
# 单一条件：g 等于 "a"
dat_a <- filter(dat, g == "a")   # dat_a：按 g 筛选出的数据框，只保留 g 等于 a 的行

# 多个条件：& 并且，| 或者
filter(dat, g == "a" & x > 10)
filter(dat, g == "a" | id == 3)

# 数值范围
filter(dat, x >= 10 & x <= 20)
filter(dat, between(x, 10, 20))   # between(x, 左, 右) 等价于 x >= 左 & x <= 右

# 多个离散值：%in%
filter(dat, id %in% c(1, 2, 5))   # %in%：看 id 是否在后面这个向量里，等价于多个 | 条件

# 排除某行：! 取反
filter(dat, !(g == "a"))
filter(dat, !id %in% c(4, 6))

# 去掉 NA
filter(dat, !is.na(x))
filter(dat, !is.na(x) & !is.na(g))

# 3.2 不加载包的写法
dat[!is.na(dat$g) & dat$g == "a", ]     # 逻辑向量筛选：必须加 !is.na(dat$g)，否则 g 为 NA 的行会变成全 NA 的幽灵行
subset(dat, g == "a" & x > 10)          # subset 函数（会自动去掉条件为 NA 的行，比中括号更安全）
which(dat$x >= 10)                      # 满足条件的行号

# 3.3 按位置筛选
dat[1:10, ]                             # 前 10 行
dat[c(2, 5, 8), ]                       # 指定行
slice_head(dat, n = 10)                 # 前 10 行；n = 要取的行数
dat[seq(from = 10, by = 9, length.out = 5), ]   # 从第 10 行开始，每隔 9 行取一行，共 5 行
head(dat, 20)                           # 不足 20 行时只返回实际有的行；dat[1:20, ] 会补出全是 NA 的行

# 3.4 随机抽样
set.seed(123)                           # 固定随机种子，结果可重复
dat[sample(nrow(dat), size = 10), ]     # 抽 10 行（无放回，replace = FALSE）；size = 抽的行数
sample_n(dat, 10)                       # 抽固定个数
sample_frac(dat, 0.2)                   # 抽固定比例


# ---- 4 长格式与宽格式互换 ----
# 长格式（long format）：每个被试每次测量占一行。列：id、time（第几次）、y（分数）
# 宽格式（wide format）：每个被试只占一行，每次测量各占一列。列：id、x1、x2、x3
# 什么时候用哪种：
#   独立样本 t 检验、完全随机方差分析、重复测量方差分析（aov_ez）、ggplot 画图 → 长格式
#   配对样本 t 检验（t.test(x2, x1, paired = TRUE)）、算两次测量的差值、算相关 → 宽格式
library(tidyr)
# 4.1 宽 → 长（pivot_longer）
dat_long <- pivot_longer(dat, cols = c(x1, x2, x3), names_to = "time", values_to = "y")   # dat_long：长格式数据框，每个被试每次测量占一行（id、time、y 三列）
#   cols      要合并成一列的那几列（也可写 x1:x3；cols = !id 表示除 id 以外的所有列）
#   names_to  新列名，原来的列名（x1 x2 x3）变成这一列里的取值
#   values_to 新列名，原来各列里的数值放进这一列
dat_long$time <- factor(dat_long$time)       # time 转成因子，方差分析、画图时需要

# 管道写法
dat_long <- dat %>% pivot_longer(cols = c(x1, x2, x3), names_to = "time", values_to = "y")

# 4.2 长 → 宽（pivot_wider）
dat_wide <- pivot_wider(dat_long, names_from = time, values_from = y)   # dat_wide：宽格式数据框，每个被试一行，每次测量一列
#   names_from  这一列的取值变成新列名
#   values_from 这一列的数值放进新列
dat_wide <- pivot_wider(dat_long, names_from = time, values_from = y, names_prefix = "x")   # 新列名加前缀 x
# 如果数据框里还有别的列（如 g）：
#   它在同一个 id 内各行相同 → 会保留；不同 → 会拆成多行，先 select 掉不要的列


# ---- 5 结果怎么展开显示、保留小数与导出 ----
# 5.1 展开显示与保留更多小数（考试常要求报告三位小数，tibble 或默认打印常会截断）
# 注意：dplyr::summarise() 返回 tibble，默认只显示 3 位有效数字（不是 3 位小数），所以里面写 round(, 3) 也会被藏小数！
# 解决：管道末尾直接接 %>% as.data.frame()（最稳），或在脚本开头加 options(pillar.sigfig = 7)
res <- dat %>%
  group_by(g) %>%
  summarise(平均数 = round(mean(x, na.rm = TRUE), 3),
            标准差 = round(sd(x, na.rm = TRUE), 3),
            .groups = "drop") %>%
  as.data.frame()   # res：转成普通数据框后，round(, 3) 会完整显示三位小数
# group_by(g)：按 g 分组；summarise(名字 = 函数)：每组算一个统计量
options(pillar.sigfig = 7)              # 全局设置：让所有 tibble（summarise、levene_test 等）至少显示 7 位有效数字
print(res, n = Inf)                     # tibble 默认只显示前 10 行，n = Inf 全部显示
print(res, width = Inf)                 # 列太多显示不全时
as.data.frame(res)                      # 转成普通数据框（levene_test 等 tibble 结果转成它就会展开全部小数）
print(as.data.frame(res), row.names = FALSE)   # 不显示行号
print(as.data.frame(res), digits = 6)   # digits = 6 展开更多有效数字（summary(lm/aov)、anova、emmeans 适用；对 tibble 无效；t.test/cor.test 默认已有 7 位，想展开写 digits = 8）
round(as.data.frame(res)[-1], 3)        # 数值列保留 3 位小数（[-1] 去掉第一列文字列）
options(scipen = 999)                   # 不用科学计数法（如 1.94e-10 显示成小数）；恢复：options(scipen = 0)

# 5.2 导出
write.csv(dat, "文件名.csv", row.names = FALSE)                       # 不要行号
write.csv(as.data.frame(res), "表1.csv", row.names = FALSE, fileEncoding = "GBK")   # Windows 下中文不乱码


# ---- 6 选择列、重命名 ----
# 6.1 提取列
dat$x                                   # 一列，得到向量
dat[["x"]]                              # 一列，得到向量
dat[c("id", "x")]                       # 多列，得到数据框
dat[ , c("id", "x")]                    # 多列，得到数据框
dat[ , "x", drop = FALSE]               # 一列但保持数据框
dat[ , 2:4]                             # 按列位置
select(dat, id, x)                      # select 函数
select(dat, id:x)                       # 从 id 到 x 的连续列
select(dat, -x)                         # 去掉 x

# 6.2 重命名
dat_r <- dat                                     # dat_r：dat 的副本，只在副本上改名，原数据不变
names(dat_r)[names(dat_r) == "x"] <- "新名字"    # 改一个变量名；新名字：改后的列名，按题目要求写
names(dat_r) <- c("a1", "a2", "a3", "a4", "a5", "a6")   # 全部改（个数要和列数一样）；a1 到 a6 是六个新列名
colnames(dat)                                    # 查看列名（和 names 作用相同）
rownames(dat) <- NULL                            # 行名恢复成 1 2 3 ...（也可写 rownames(dat_r) <- 1:nrow(dat_r)）
dat_r$rn <- rownames(dat_r)                      # 把行名转成普通列（行名里存了型号/名称时先转列再筛选）
dat_r <- rename(dat, 新名字 = x)                 # rename 函数：新名 = 旧名


# ---- 7 排序 ----
sort(dat$x)                             # 向量从小到大
sort(dat$x, decreasing = TRUE)          # 从大到小
order(dat$x)                            # 排序后各元素在原来的位置
dat[order(dat$x), ]                     # 数据框按 x 从小到大
dat[order(-dat$x), ]                    # 从大到小
dat[order(dat$g, -dat$x), ]             # 先按 g，再按 x 从大到小
arrange(dat, x)                         # arrange：从小到大
arrange(dat, desc(x))                   # 从大到小
arrange(dat, g, desc(x))                # 先按 g，再按 x 从大到小
# 排名（rank）见 03 号文件


# ---- 8 合并数据框 ----
# 8.1 纵向合并（按行拼接，两个数据框列名要一样）
rbind(d1, d2)
bind_rows(d1, d2)

# 8.2 横向合并（按列拼接，两个数据框行数要一样、顺序要对应）
cbind(d1, d3)
bind_cols(d1, d3)

# 8.3 按标识符合并（两个数据框都有 id 列，id 相同的行拼在一起）
merge(d1, d3, by = "id")                # 只保留两边都有的 id
merge(d1, d3, by = "id", all = TRUE)    # 保留所有 id，没有的填 NA
merge(d1, d3, by = "id", all.x = TRUE)  # 保留 d1 的全部 id
left_join(d1, d3, by = "id")            # 同 all.x = TRUE


# ---- 9 数据类型转换 ----
as.numeric(dat$x)                       # 字符型 → 数值型（读入时数字被当成文字时用）
as.character(dat$x)                     # 数值型 → 字符型
as.integer(dat$x)                       # 取整数
as.factor(dat$g)                        # 变成因子（带标签的因子见 03 号文件）
as.logical(c(0, 1, 1))                  # 0 → FALSE，非 0 → TRUE
as.numeric(c(TRUE, FALSE))              # TRUE → 1，FALSE → 0
as.vector(scale(dat$x))                 # 矩阵（一列）→ 向量
as.matrix(dat[c("x1", "x2", "x3")])     # 数据框 → 矩阵（各列类型不同时会全变成字符）
as.data.frame(table(dat$g))             # 频数表 → 数据框
class(dat$x)                            # 查看类型
is.numeric(dat$x)                       # 是不是数值型
is.factor(dat$g)                        # 是不是因子


# ---- 10 管道操作符 ----
# %>% 把上一步的结果当作下一步的第一个参数，不用保存中间结果
dat %>% head()                          # 等价于 head(dat)
dat %>%
  select(id, g, x) %>%                  # 第一步：选列
  filter(x > 5) %>%                     # 第二步：筛选
  mutate(x2 = x * 2) %>%                # 第三步：算新变量；这里的 x2 是由 x 乘 2 得到的新列
  arrange(desc(x2)) %>%                 # 第四步：排序
  head()                                # 第五步：看前 6 行
