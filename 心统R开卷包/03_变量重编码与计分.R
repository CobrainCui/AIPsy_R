# ==============================================================
# 03 变量重编码与计分
# ==============================================================
# 目录
#   1 数字编码 → 带标签的因子（factor：levels 和 labels）
#   2 连续变量分档（cut）
#   3 合并类别、二分重编码
#   4 量表计分（反向题、平均分、缺失规则）
#   5 标准分数（Z 分数、T 分数、按阈值计数）
#   6 等级变量 → 有序因子（ordered）、查看和修改水平
#   7 数值重编码（case_when、ifelse、recode）
#   8 新变量（计算、外部向量、排名）
# 记号：dat=数据框  g h=分类变量（数字编码）  r=等级变量  k=文字类别列  x y=数值变量  x1 x2=两次测量  s1 s2 s3 s4=量表的各题  h2 h3 h4 h5=重编码后新生成的分类列  w w2=二分后的分类列  z=0/1 数值列  y3 y4=分段重编码得到的新列  y_c y_q=分档后的新列  m d=由已有列算出的新列  id2=行号列  rk1 rk2 rk3=排名列  dat_s=筛选后的数据框  s2_r s4_r=反向计分后的题目列  S S1 S2 S3=量表分  z1 zt zc z2=标准分数列  zs=整个数据框标准化后的矩阵
# ==============================================================


# ---- 1 数字编码 → 带标签的因子 ----
# factor(x, levels, labels, ordered)
#   levels  原来变量里实际出现的取值
#   labels  每个取值对应的新名字，顺序必须和 levels 一一对应
dat$g <- factor(dat$g, levels = c(1, 2, 3, 4, 5),   # dat：数据框，这里把 g 这一列换成带标签的因子（levels 写错会把对应值静默变成 NA）
                labels = c("白人", "亚洲裔", "西印度群岛裔", "非洲裔", "其他"))
table(dat$g, useNA = "ifany")           # 检查：各类别人数及是否意外多出 NA
levels(dat$g)                           # 水平名称
nlevels(dat$g)                          # 水平个数
is.factor(dat$g)                        # 是不是因子

# 只有两类时同样写法
dat$h2 <- factor(dat$h, levels = c(1, 2), labels = c("男", "女"))   # h2：由 h 生成的两类因子列，谁是第一类按题目

# 文字类别（读入后是字符型 chr）→ 因子；levels 决定顺序（第一个水平是参照组）
dat$k <- factor(dat$k, levels = c("低", "中", "高"))   # k：文字类别转成的因子列，levels 决定水平顺序

# 因子 → 字符型 / 数值型
as.character(dat$g)
as.numeric(as.character(factor(c("10", "20"))))   # 数字标签的因子转回数字，要先 as.character


# ---- 2 连续变量分档（cut）----
# cut(x, breaks, labels, right)
range(dat$y, na.rm = TRUE)              # 先看取值范围，再定断点
dat$y_c <- cut(dat$y, breaks = c(-Inf, 40, 60, 80, Inf),   # y_c：分档后的新列，每一档一个标签
               labels = c("低于40", "40-59", "60-79", "80及以上"), right = FALSE)
#   breaks  断点；两端用 -Inf、Inf 就不用写最小最大值
#   labels  每一档的名字，个数 = 断点个数 - 1
#   right   FALSE → 左闭右开 [a, b)；默认 TRUE → 左开右闭 (a, b]
table(dat$y_c, useNA = "ifany")         # 核对各档人数（不能只改标签，要核对频数）
# 整数数据要让某一档包含上界（如"6-10 年"包含 10），左闭右开时下一档起点写 11：
#   breaks = c(-Inf, 3, 6, 11, Inf), right = FALSE → [-Inf,3) [3,6) [6,11) [11,Inf)
# 不写 labels：标签自动是区间，如 [40,60)
# 等宽分档：breaks = seq(from = 35, to = 100, by = 5)
# 按四分位数分档：
dat$y_q <- cut(dat$y, breaks = quantile(dat$y, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE),   # y_q：按四分位数分档的新列；probs = 0 到 1 之间的分位点
               include.lowest = TRUE)

# 【输出怎么看（做完 factor 或 cut 后一定要跑 table(..., useNA = "ifany")！）】
#   正常情况：每个中文类别下面都有具体人数，且没有多出意外的 <NA> 列。
#   踩坑信号：如果 <NA> 突然变得很大（甚至全变成 <NA>），99% 是因为 levels 里的拼写/数字和原数据对不上！
#             立刻重新读入数据，先跑 unique(dat$原变量) 看原数据到底长什么样。
#   区间符号：[40,60) 表示「包含 40、不包含 60」（左闭右开）；(40,60] 表示「不包含 40、包含 60」（左开右闭）。


# ---- 3 合并类别、二分重编码 ----
# 3.1 用 factor 合并：labels 里重复的名字会被合并成一类（可以合成任意个类别，不限二分）
dat$h3 <- factor(dat$h, levels = c(1, 2, 3, 4, 5),   # h3：合并后的分类列，labels 里重复的名字合成一类
                 labels = c("甲", "乙", "乙", "乙", "乙"))          # 2、3、4、5 合并成"乙"
dat$h4 <- factor(dat$h, levels = c(1, 2, 3, 4, 5),   # h4：合并成三类的新分类列
                 labels = c("甲", "乙", "乙", "丙", "丙"))          # 合成三类
table(dat$h3)

# 3.2 用 ifelse：条件成立给第一个值，否则给第二个值（NA 会自动得到 NA）
dat$w <- factor(ifelse(dat$h == 1, 1, 2), levels = c(1, 2), labels = c("甲", "非甲"))   # w：把 h 二分后的分类列，h 等于 1 的那一类叫甲
dat$z <- ifelse(dat$x >= 50, 1, 0)      # 直接生成 0 / 1 的数值变量；z：0/1 数值列，1 表示 x 不低于 50

# 3.3 对已经是因子的变量：用文字条件
dat$w2 <- factor(ifelse(dat$g == "亚洲裔", "亚洲裔", "非亚洲裔"))   # w2：对已经是因子的 g 用文字条件二分出的新分类列


# ---- 4 量表计分 ----
# 4.1 反向题：新值 = 最大值 + 最小值 - 原值（1~5 分制就是 6 - 原值；1~7 分制是 8 - 原值）
dat$s2_r <- 6 - dat$s2   # s2_r：第 2 题反向计分后的新列
dat$s4_r <- 6 - dat$s4   # s4_r：第 4 题反向计分后的新列
# 4.2 量表分 = 各题平均（反向题用新变量）；rowMeans 逐行求平均，rowSums 逐行求总分
dat$S <- rowMeans(dat[c("s1", "s2_r", "s3", "s4_r")], na.rm = TRUE)   # 缺失题目不参与平均；S：量表平均分
dat$S1 <- rowMeans(dat[paste0("s", 1:4)], na.rm = TRUE)               # 题目名有规律时的写法；S1：题目名有规律时算出的量表平均分
dat$S2 <- rowSums(dat[c("s1", "s2_r", "s3", "s4_r")], na.rm = TRUE)   # 总分；注意：全题缺失的人会被 rowSums(..., na.rm = TRUE) 静默算成 0！
dat$S2[rowSums(!is.na(dat[c("s1", "s2_r", "s3", "s4_r")])) == 0] <- NA   # 把全题都没答的人还原成 NA（也可直接套下面 4.3 的缺失规则）
# 4.3 缺失规则（题目会规定；放在 4.2 算完之后）
dat$S3 <- rowMeans(dat[c("s1", "s2_r", "s3", "s4_r")], na.rm = FALSE)             # 只要有缺失，量表分就是 NA；S3：有一题缺失就记 NA 的量表分
dat$S[rowSums(is.na(dat[c("s1", "s2_r", "s3", "s4_r")])) > 1] <- NA               # 缺失超过 1 题 → NA；必须用向量化下标，不能写 if (sum(...) > 1)
dat$S[rowMeans(is.na(dat[c("s1", "s2_r", "s3", "s4_r")])) > 0.2] <- NA            # 缺失比例超过 20% → NA（"超过"用 >，不是 >=）；rowMeans(is.na(...)) 是每个人缺失的比例
# 逐题缺失比例（对列）colMeans(is.na(...))；逐人缺失比例（对行）rowMeans(is.na(...))
sum(!is.na(dat$S))                      # 有效人数


# ---- 5 标准分数 ----
dat$z1 <- as.vector(scale(dat$x))       # Z = (x - 平均数) / 标准差；scale 得到矩阵，as.vector 转成向量；z1：Z 分数列
sum(dat$z1 > 1, na.rm = TRUE)           # Z 分数超过某阈值（如 > 1）的人数
dat$zt <- 15 * dat$z1 + 100             # T 分数：平均数 100、标准差 15（按题目的平均数和标准差改）；zt：T 分数列
dat$zc <- as.vector(scale(dat$x, scale = FALSE))   # 只减平均数、不除标准差（中心化）；zc：中心化后的列，scale = FALSE 表示不除标准差
zs <- scale(dat[c("x1", "x2")])         # 整个数据框逐列标准化，得到矩阵；zs：两列各自标准化后的矩阵，用 zs[, 1] 取第一列
dat$z2 <- (dat$x - mean(dat$x, na.rm = TRUE)) / sd(dat$x, na.rm = TRUE)   # 手算；z2：手算的 Z 分数列
# 百分等级、百分位数见 04 号文件；用 Z 找极端值见 07 号文件


# ---- 6 等级变量 → 有序因子 ----
# 变量本身有大小顺序（低 < 中 < 高）时用有序因子
dat$r <- ordered(dat$r, levels = c(1, 2, 3), labels = c("低", "中", "高"))   # r：有序因子列，水平之间有大小顺序
# 等价写法：factor(dat$r, levels = ..., labels = ..., ordered = TRUE)
is.ordered(dat$r)
levels(dat$r)                           # 水平之间用 < 连接表示顺序

# 对已有因子直接改水平名（按现有水平的顺序一次性替换全部）
levels(dat$g) <- c("白", "亚", "西", "非", "他")

# 想把某个水平放第一位当参照组
dat$g <- relevel(dat$g, ref = "亚")   # ref = 要放在第一位当参照组的水平


# ---- 7 数值重编码 ----
library(tidyverse)
# 7.1 case_when：条件 ~ 新值，从上往下判断，满足第一个就停；都不满足得 NA
dat$y3 <- case_when(   # y3：按 y 的取值分段重编码得到的新列（1、2、3 三档）
  dat$y <= 60 ~ 1,
  dat$y <= 80 ~ 2,
  dat$y > 80  ~ 3
)
# 写进 mutate 的形式：dat <- mutate(dat, y3 = case_when(y <= 60 ~ 1, y <= 80 ~ 2, y > 80 ~ 3))
# 要让 NA 保持 NA：第一行加 is.na(dat$y) ~ NA_real_

# 7.2 嵌套 ifelse（类别多时写起来长，优先用 case_when）
dat$y4 <- ifelse(dat$y <= 60, 1, ifelse(dat$y <= 80, 2, 3))   # y4：嵌套 ifelse 得到的三档新列，和 y3 等价

# 7.3 recode：把每个旧值对应成新值
dat$h5 <- dplyr::recode(dat$h, `1` = "一", `2` = "二", `3` = "三", .default = "其他")   # h5：按旧值对应新值得到的分类列；.default = 没列出的取值统一给的值
# 【查冲突】recode 被 car 盖住
# 写 dplyr::recode()

# 7.4 保存结果：dat %>% mutate(...) 只显示不保存；要保存写成 dat <- dat %>% mutate(...)


# ---- 8 新变量 ----
# 8.1 由已有列计算
dat$m <- (dat$x1 + dat$x2) / 2   # m：两次测量的平均数
dat <- mutate(dat, m = (x1 + x2) / 2, d = x2 - x1)   # mutate 写法，可同时算多个；d：第二次减第一次的差值
# 8.2 外部向量加入数据框与重复向量构造
dat$id2 <- 1:nrow(dat)   # id2：行号列，从 1 排到行数
rep(c(1, 2, 3), times = 2)   # times：整串重复（1 2 3 1 2 3）
rep(c(1, 2, 3), each = 2)    # each：每个元素各重复（1 1 2 2 3 3），常用来构造分组向量
# 8.3 排名 rank：默认从小到大；同分默认取平均名次（ties.method = "average"）
dat$rk1 <- rank(-dat$x, ties.method = "average")     # 从大到小排名，同分取平均名次；rk1：从大到小的排名列
dat$rk2 <- rank(-dat$x, ties.method = "min")         # 同分取最小名次（1 2 2 4）；rk2：同分取最小名次的排名列
dat$rk3 <- rank(desc(dat$x))                          # desc 同样表示从大到小；rk3：同分取平均名次的排名列
# 筛选之后再排名，要在筛选后的数据框上做：dat_s <- filter(dat, x > 5); dat_s$rk <- rank(-dat_s$x)
