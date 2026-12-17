# ==============================================================
# 13 两因素方差分析（完全随机：两个因素都是组间因素）
# ==============================================================
# 目录
#   1 数据格式：长格式，每个被试一行，要有被试编号 id
#   2 数据准备：设成因子、加水平标签、加 id
#   3 描述统计（各处理组合的人数、平均数、标准差）
#   4 方差齐性检验（莱文检验，用 g * h）
#   5 完全随机两因素方差分析
#     5.1 aov（Type I 平方和）   5.2 aov_ez（Type III 平方和，推荐）   5.3 两者的区别
#     5.4 不用函数，手算平方和、均方、F（平衡设计）
#   6 效应量：η²p、η²、Cohen's f
#   7 交互作用显著之后：简单效应检验（joint_tests）
#   8 事后检验
#     8.1 简单效应显著后的两两比较（条件于另一个因素）及 Cohen's d
#     8.2 交互作用不显著、主效应显著时的两两比较
#   9 平均数折线图：看交互作用
#   10 统计检验力、样本量规划与多效应量检验力曲线（pwrss 的 power.f.ancova）
#   11 取出数值、报告顺序
#
# 使用提示：每小段代码后面紧跟【输出怎么看】和【报告怎么写】，照着控制台抄数填空即可
# 记号：dat=数据框  y=因变量（数值）  g h=两个组间因素（因子，g 有几个水平写几个）  id=被试编号
# 一个因素 → 11 号文件；同一批人重复测量 → 12 号文件
# 每个被试只属于 g 的一个水平和 h 的一个水平（各处理组合之间相互独立）才用本文件
# ==============================================================


# ---- 1 数据格式 ----
# 长格式（long format）：每个被试一行；一列因变量 y，一列因素 g，一列因素 h，再加一列被试编号 id
# 如果每个处理组合各占一列（宽格式 wide format），先转成长格式，办法见 02 号文件 4
# 数据里已经有表示被试的一列（如 id）就直接用；没有就按下面 2 加一列


# ---- 2 数据准备 ----
# 数字编码 → 带文字标签的因子（levels 是原来的取值，labels 是新名字，一一对应；见 03 号文件 1）
dat$g <- factor(dat$g, levels = c(0, 1), labels = c("男性", "女性"))
dat$h <- factor(dat$h, levels = 1:4, labels = c("无药物", "安慰剂", "顺势疗法", "药物治疗"))
if (!"id" %in% names(dat)) dat$id <- factor(1:nrow(dat))   # 数据里没有叫 id 的列时才加：每个人一个不同的编号；已有被试编号列就跳过（列名不是 id 的，把 aov_ez 里 id = 后面的列名改掉）
# 有缺失值的行先去掉（aov_ez 不接受 y 有缺失）：dat <- dat[!is.na(dat$y) & !is.na(dat$g) & !is.na(dat$h), ]


# ---- 3 描述统计 ----
table(dat$g, dat$h)                                    # 各处理组合的人数（各格人数相等 = 平衡设计）
library(dplyr)
dat %>%
  filter(!is.na(y), !is.na(g), !is.na(h)) %>%          # 先去缺失，避免均值/标准差变 NA 或多出 NA 组
  group_by(g, h) %>%
  summarise(n = n(),                                   # 有效人数
            mean_y = round(mean(y), 3),                # 平均数（保留 3 位小数）
            sd_y = round(sd(y), 3),                    # 标准差（保留 3 位小数）
            .groups = "drop") %>%
  as.data.frame()                                      # 转普通数据框，完整显示三位小数
# 边际平均数（只看一个因素时各水平的平均数，保留 3 位小数；不舍入直接写 FUN = mean）
aggregate(y ~ g, data = dat, FUN = function(v) round(mean(v), 3))
aggregate(y ~ h, data = dat, FUN = function(v) round(mean(v), 3))
aggregate(y ~ g + h, data = dat, FUN = function(v) c(有效人数 = length(v), 平均数 = round(mean(v), 3), 标准差 = round(sd(v), 3)))   # 各处理组合一次算三个，保留 3 位小数

# 【输出怎么看】
#   table(dat$g, dat$h)  每个格子是一个处理组合的人数；如果所有格子人数完全一样，叫「平衡设计」，否则叫「不平衡设计」。
#   summarise(...)       每一行是一个处理组合（如 男性 + 药物治疗），n = 有效人数，mean_y = 平均数，sd_y = 标准差。


# ---- 4 方差齐性检验 ----
# 莱文检验：要求所有处理组合的总体方差相等；g * h 表示两个因素完全交叉形成的所有处理组合
library(rstatix)
as.data.frame(levene_test(dat, y ~ g * h))             # 外面套 as.data.frame() 避免 tibble 截断小数；p > α → 满足方差齐性

# 【输出怎么看（levene_test）】
#   df1       = 分子自由度（= 处理组合总数 a×b - 1）
#   df2       = 分母自由度（= 总有效人数 N - a×b）
#   statistic = 莱文检验的 F 值
#   p         = p 值（p > 0.05 → 满足方差齐性；p ≤ 0.05 → 方差不齐）
#
# 【报告怎么写（描述统计 + 独立性 + 方差齐性）】
#   描述统计：
#     依据 g 与 h 分类，各处理组合的有效人数、平均数与标准差分别为：[逐组合列出或附描述统计表]。
#
#   方差齐性（p > α）：
#     莱文检验结果显示 F([df1], [df2]) = [statistic]，p = [p]；
#     p > α，无法拒绝各处理组合总体方差相等的虚无假设，满足方差齐性，可以继续做两因素方差分析。
#
#   提醒：
#     如果题目问“独立性假设怎么说明”，要展开写：
#     不同被试的观测值相互独立，既包括每个处理组合内部不同被试之间，也包括不同处理组合的被试之间。


# ---- 5 完全随机两因素方差分析 ----
# 三个检验：g 的主效应、h 的主效应、g 与 h 的交互作用（g:h）；三个 F 检验共用同一个误差项（处理内）

# 5.1 aov（R 基础函数，Type I 平方和）：g * h 等价于 g + h + g:h
aov_result <- aov(y ~ g * h, data = dat)               # aov_result：Type I 平方和的方差分析模型，summary() 看三个 F 和 p
summary(aov_result)                                    # g、h、g:h 三行分别是两个主效应和交互作用；Residuals 是处理内

# 5.2 aov_ez（afex 包，Type III 平方和，推荐）
#     id = 被试编号列名；dv = 因变量列名；between = 组间因素的列名（两个因素用 c("g", "h")）；data = 长格式数据
library(afex)
afex_model <- aov_ez(id = "id", dv = "y", data = dat, between = c("g", "h"), type = 3)   # afex_model：Type III 平方和的方差分析结果，summary() 看 F、p、ges
summary(afex_model)                                    # 输出里 ges 是广义 η²（课件的案例里与 η²p 数值相等）
print(anova(afex_model, es = "pes"), digits = 6)       # 直接输出含偏 η²（pes）的方差分析表并展开小数（要求保留三位小数时推荐）

# 5.3 两者的区别：平方和的分解方式不同
#   aov 默认 Type I（顺序平方和）：先 g，再 h（在 g 之后），最后 g:h；后进入的效应会受前面效应平方和的影响
#   aov_ez 用 Type III：每个效应都是在模型已包含其他所有效应的情况下检验，与 SPSS 默认一致，一般推荐
#   各处理组合人数相等（平衡设计）时，两者结果一致；人数不相等时，两个主效应的 F 和 p 可能不同（交互作用的 F、p 基本一致），甚至显著性结论不同
#   要把 aov 的 g 与 h 顺序对调看看是否有变化：summary(aov(y ~ h * g, data = dat))

# 5.4 不用 aov、手算（只适用于平衡设计：各处理组合人数相等）
N <- nrow(dat)                                          # N：总人数
a <- nlevels(dat$g)                                    # g 的水平数
b <- nlevels(dat$h)                                    # h 的水平数
gm <- mean(dat$y)                                      # 总平均数
ssa <- sum(table(dat$g) * (tapply(dat$y, dat$g, mean) - gm)^2)                # SS g 的主效应
ssb <- sum(table(dat$h) * (tapply(dat$y, dat$h, mean) - gm)^2)                # SS h 的主效应
ss_between <- sum(table(dat$g, dat$h) * (tapply(dat$y, list(dat$g, dat$h), mean) - gm)^2)   # SS 处理间（所有处理组合）
ssab <- ss_between - ssa - ssb                         # SS 交互作用 = SS 处理间 - SS g - SS h
ssw <- sum((dat$y - ave(dat$y, dat$g, dat$h))^2)       # SS 处理内（每个人和自己所在处理组合平均数的差）
df_a <- a - 1; df_b <- b - 1; df_ab <- (a - 1) * (b - 1); df_w <- N - a * b   # 自由度
msw <- ssw / df_w                                      # MS 处理内
F_a <- (ssa / df_a) / msw                              # F_a：g 主效应的 F 比值；三个 F 比值的分母都是 MS 处理内
F_b <- (ssb / df_b) / msw                              # F_b：h 主效应的 F 比值
F_ab <- (ssab / df_ab) / msw                           # F_ab：交互作用的 F 比值
round(c(SS_g = ssa, SS_h = ssb, SS_gh = ssab, SS处理内 = ssw, F_g = F_a, F_h = F_b, F_gh = F_ab), 3)
pf(F_ab, df1 = df_ab, df2 = df_w, lower.tail = FALSE)  # 交互作用的 p 值（其他两个同理）
qf(0.95, df1 = df_ab, df2 = df_w)                      # 交互作用的临界值（α = 0.05）

# 【输出怎么看（print(anova(afex_model, es = "pes"), digits = 6)）】
#   表格有 3 行（千万记住：先看第 3 行交互作用，再决定下面往哪走！）：
#     第 1 行 g    = 因素 g 的主效应
#     第 2 行 h    = 因素 h 的主效应
#     第 3 行 g:h  = g 与 h 的交互作用（带冒号 ":" 的就是交互作用！）
#
#   每一列是什么意思：
#     num Df = 分子自由度 df1
#     den Df = 分母自由度 df2（三行的 den Df 一样，都是处理内自由度）
#     MSE    = 均方误差（处理内均方）
#     F      = F 统计量
#     pes    = 偏 η²（η²p；注意两因素里 η²p ≠ η²，这里直接给你偏 η²！）
#     Pr(>F) = p 值（≤ 0.05 显著；看到 e-05 这类写 p < .001）
#
#   看完之后下一步去哪：
#     如果 g:h 交互作用【显著】（p ≤ 0.05） → 去做第 7 节【简单效应检验】+ 第 8.1 节【条件两两比较】，不要直接解释主效应事后！
#     如果 g:h 交互作用【不显著】（p > 0.05）→ 看哪个主效应显著；显著且水平数 > 2 的因素，去做第 8.2 节【主效应事后检验】！


# ---- 6 效应量 ----
library(effectsize)
print(effectsize::eta_squared(afex_model), digits = 3)                 # η²p（偏 η²，默认 partial = TRUE；effectsize 默认只打 2 位，加 digits = 3）
# 【查冲突】eta_squared 被 rstatix 盖住
# 写 effectsize::eta_squared()
print(effectsize::eta_squared(afex_model, partial = FALSE), digits = 3) # η²
print(cohens_f(afex_model), digits = 3)                                # Cohen's f（偏）：小 0.10、中 0.25、大 0.40
print(cohens_f(afex_model, partial = FALSE), digits = 3)               # Cohen's f
print(effectsize::eta_squared(aov_result), digits = 3)                 # aov 的结果同样可以用
# 手算：η²p = F × df分子 / (F × df分子 + df分母)，如交互作用
(F_ab * df_ab) / (F_ab * df_ab + df_w)

# 【输出怎么看（效应量）】
#   表里同样有三行（g、h、g:h）：
#     Eta2 (partial) = 偏 η²（η²p，默认输出；两因素里偏 η² 和总 η² 不相等，报告里必须写清是 η²p 还是 η²！）
#     参考标准：小 ≈ 0.01，中 ≈ 0.06，大 ≈ 0.14
#
# 【报告怎么写（两个主效应 + 交互作用，三个分别写！）】
#   1. g 的主效应：
#     显著时：  g 的主效应显著，F([df1], [df2]) = [F]，p [p]，η²p = [pes]，属于[小/中/大]效应。
#     不显著时：现有样本没有提供充分证据认为 g 的主效应显著，F([df1], [df2]) = [F]，p = [p]，η²p = [pes]。
#
#   2. h 的主效应：
#     显著时：  h 的主效应显著，F([df1], [df2]) = [F]，p [p]，η²p = [pes]，属于[小/中/大]效应。
#     不显著时：现有样本没有提供充分证据认为 h 的主效应显著，F([df1], [df2]) = [F]，p = [p]，η²p = [pes]。
#
#   3. g 与 h 的交互作用：
#     显著时：  g 与 h 的交互作用显著，F([df1], [df2]) = [F]，p [p]，η²p = [pes]，属于[小/中/大]效应。
#     不显著时：现有样本没有提供充分证据认为 g 与 h 之间存在交互作用，F([df1], [df2]) = [F]，p = [p]，η²p = [pes]。
#
#   提醒：
#     两个主效应和交互作用要分开写清楚，不要揉成一句话；
#     先看交互作用：交互作用显著时，重点围绕交互作用和简单效应解释，不要直接对主效应做事后解释。


# ---- 7 简单效应检验（交互作用显著之后）----
# 简单效应：固定一个因素的某个水平，检验另一个因素的效应。一般只需要按研究目的做一个方向
library(emmeans)
print(joint_tests(afex_model, by = "g"), digits = 6)   # 在 g 的每个水平上，分别检验 h 的简单效应（by 填被"固定"的因素；digits = 6 展开小数）
print(joint_tests(afex_model, by = "h"), digits = 6)   # 反方向：在 h 的每个水平上，检验 g 的简单效应
# 输出：model term 是被检验的因素，df1 df2 自由度，F.ratio 是 F 值，p.value 是 p；误差项用整个模型的处理内均方
# 简单效应的效应量 η²p：F × df1 / (F × df1 + df2)，F、df1、df2 取自上面的输出
tests <- as.data.frame(joint_tests(afex_model, by = "g"))   # tests：简单效应检验结果（数据框），用 tests$F.ratio、tests$df1、tests$df2 取数
tests$eta_p2 <- tests$F.ratio * tests$df1 / (tests$F.ratio * tests$df1 + tests$df2)   # eta_p2：新加的一列，简单效应的 η²p
tests

# 【输出怎么看（joint_tests 简单效应表）】
#   每一段小标题（如 g = 男性、g = 女性）代表“把 g 固定在这个水平时，h 的效应显不显著”：
#     model term = 正在检验的因素（h）
#     df1 / df2  = 分子、分母自由度（误差项复用整个模型的处理内均方）
#     F.ratio    = 简单效应的 F 值
#     p.value    = 简单效应的 p 值（≤ 0.05 说明在 g 的这个水平上，h 各组存在显著差异！）
#     eta_p2     = 我们手算加进去的简单效应偏 η²p
#
# 【报告怎么写（简单效应检验）】
#   进一步进行简单效应分析，固定 g 检验 h 的简单效应：
#     在 g 的 [甲] 水平上，h 的简单效应显著，F([df1], [df2]) = [F.ratio]，p [p.value]，η²p = [eta_p2]；
#     在 g 的 [乙] 水平上，现有样本没有提供充分证据认为 h 的简单效应显著，F([df1], [df2]) = [F.ratio]，p = [p.value]。
#
#   提醒：简单效应回答“在哪个水平上显著”，一般按题目/研究目的只做一个方向即可。


# ---- 8 事后检验 ----

# 8.1 简单效应显著、该因素水平数大于 2 时，做两两比较：pairwise ~ 要比较的因素 | 被固定的因素
em <- emmeans(afex_model, pairwise ~ h | g, adjust = "bonferroni")   # em：在 g 的每个水平内 h 各水平两两比较的结果，em$contrasts 取比较表；校正方法 "bonferroni" 邦弗伦尼，可换 "tukey" "scheffe"
em
# 若简单效应只在 g 的某一个水平上显著，可用 at = list(...) 只对该水平做事后两两比较（老师推荐写法）：
em_focus <- emmeans(afex_model, pairwise ~ h | g, at = list(g = "男性"), adjust = "bonferroni")
print(summary(em_focus$contrasts), digits = 6)         # 展开三位小数
# 校正后的 p 直接和 α 比，不用再校正 α；校正是在每个 g 的水平内部分别做的（课件写法）
d_em <- eff_size(emmeans(afex_model, pairwise ~ h | g),   # 两两比较的 Cohen's d
                 sigma = sigma(afex_model$lm),            # sigma 是处理内均方的平方根
                 edf = df.residual(afex_model$lm))        # edf 是处理内自由度
print(summary(d_em), digits = 6)                          # 展开三位小数
# 反方向（g 只有两个水平，不需要事后）：emmeans(afex_model, pairwise ~ g | h)

# 【输出怎么看（简单效应后的两两比较 + eff_size）】
#   先看哪一个小标题（如 g = 男性），只抄简单效应显著的那个水平下面的两两比较：
#     contrast    = 比较哪两个水平（如 药物治疗 - 无药物）
#     estimate    = 均值差（前面减后面）
#     SE / df     = 标准误 / 自由度
#     t.ratio     = t 值
#     p.value     = 校正后的 p 值（直接和 0.05 比，不要再手动除以比较次数！）
#   eff_size 输出表里，effect.size 列 = 对应那两组的 Cohen's d（小 0.2、中 0.5、大 0.8）。
#
# 【报告怎么写（简单效应显著后的两两比较）】
#   显著的两组：
#     在 g 的 [甲] 水平上，经 [邦弗伦尼 / Tukey / 雪费] 事后检验，
#     h 的 [水平1] 与 [水平2] 差异显著，均值差 = [estimate]，t([df]) = [t.ratio]，p [p.value]，
#     Cohen's d = [effect.size]，属于[小/中/大]效应。
#
#   不显著的两组：
#     在 g 的 [甲] 水平上，现有样本没有提供充分证据认为 h 的 [水平1] 与 [水平2] 存在差异，p = [p.value]。


# 8.2 交互作用不显著、某个因素的主效应显著且水平数大于 2 时，才对主效应做事后
emmeans(afex_model, pairwise ~ h, adjust = "tukey")    # Tukey（HSD）
TukeyHSD(aov_result, "h")                              # 用 aov 的结果做 HSD，括号里写要比较的因素（人数不相等时，它和上一行 emmeans 的平均数口径不同，结果可能略有差别，题目指定哪个就用哪个）
# 交互作用显著时，一般不直接对主效应做事后解释，在简单效应的框架下（8.1）解释

# 【报告怎么写（交互作用不显著时主效应的事后检验）】
#   由于 g 与 h 的交互作用不显著，且 h 的主效应显著，经 [Tukey / 邦弗伦尼 / 雪费] 事后检验：
#     h 的 [甲] 水平与 [乙] 水平差异显著，均值差 = [estimate/diff]，p [p]；
#     现有样本没有提供充分证据认为 [甲] 水平与 [丙] 水平存在差异，p = [p]。
#
#   提醒：只有交互作用不显著、且该因素水平数大于 2 时，才对主效应做事后检验（只有 2 个水平直接看哪组均值高就行）。


# ---- 9 平均数折线图：看交互作用 ----
# 思路：横轴是一个因素（一般是研究更关注的因素），每条线是另一个因素的一个水平；线不平行 → 提示有交互作用
library(ggplot2)
emm <- emmeans(afex_model, ~ h * g)                    # emm：8 个处理组合的估计边际平均数
emm <- as.data.frame(emm)                              # 转成数据框（列：h、g、emmean、SE、df、lower.CL、upper.CL）
ggplot(emm, aes(x = h, y = emmean, color = g, group = g)) +
  geom_line(linewidth = 1) +                           # 连线
  geom_point(size = 2.5) +                             # 点
  geom_errorbar(aes(ymin = emmean - SE, ymax = emmean + SE), width = 0.1) +   # 误差棒：平均数 ± 标准误（若题目要 95% CI，改用 ymin = lower.CL, ymax = upper.CL）
  labs(x = "h 的名称", y = "y 的估计边际平均数", color = "g 的名称") +        # color 是图例标题
  scale_y_continuous(limits = c(20, 50)) +             # 纵轴范围按数据改
  theme_classic()

# 【图怎么看】
#   两条（或多条）折线大致平行       → 通常提示没有交互作用
#   两条折线明显不平行（甚至交叉）   → 直观提示存在交互作用（h 的效果随 g 的不同而改变）
#   图注记得写清误差棒是「± SE（标准误）」还是「95% CI」。


# ---- 10 统计检验力与样本量规划（平衡设计）----

# 10.1 单次检验力与样本量规划
# power.f.ancova：factor.levels = c(g 的水平数, h 的水平数)；eta.squared 以 η²p 输入；alpha 显著性水平
# target.effect：要检验的效应："A" 第一个因素（factor.levels 的第一个）的主效应，"B" 第二个因素的主效应，"A:B" 交互作用
# 给 n.total（总人数）→ 求检验力；给 power（目标检验力）→ 求需要的总人数（输出里有 "<<" 的行是结果）
library(pwrss)
power.f.ancova(eta.squared = 0.14, factor.levels = c(2, 4), target.effect = "A:B", n.total = 120, alpha = 0.05)   # 交互作用的检验力（8 个组合共 120 人）
power.f.ancova(eta.squared = 0.14, factor.levels = c(2, 4), target.effect = "A", n.total = 120, alpha = 0.05)     # 第一个因素（2 个水平）的主效应
power.f.ancova(eta.squared = 0.14, factor.levels = c(2, 4), target.effect = "B", n.total = 120, alpha = 0.05)     # 第二个因素（4 个水平）的主效应
power.f.ancova(eta.squared = 0.14, factor.levels = c(2, 4), target.effect = "A:B", power = 0.80, alpha = 0.05)    # 样本量规划：交互作用
power.f.ancova(eta.squared = 0.14, factor.levels = c(2, 4), target.effect = "A", power = 0.80, alpha = 0.05)      # 样本量规划：第一个因素的主效应
# 总人数除以处理组合数 = 每个组合的人数，向上取整；两个主效应和交互作用各规划一次，取三个结果的最大值作为最小样本量
# 各处理组合人数不相等（不平衡设计）要用更复杂的 power.f.ancova.keppel

# 10.2 多效应量检验力随总样本量变化的对比曲线（按题目改 factor.levels、target.effect 和 eta.squared）
library(tidyr)
n_seq <- seq(30, 600, by = 10)                         # n_seq：总样本量取值范围（步长可改 1 或 10）
p_dat <- data.frame(                                   # p_dat：不同 η²p 在各总样本量下的检验力（verbose = FALSE 不刷屏）
  n = n_seq,
  e1 = sapply(n_seq, function(k) power.f.ancova(eta.squared = 0.02, factor.levels = c(2, 3), target.effect = "A:B", n.total = k, alpha = 0.05, verbose = FALSE)$power),
  e2 = sapply(n_seq, function(k) power.f.ancova(eta.squared = 0.06, factor.levels = c(2, 3), target.effect = "A:B", n.total = k, alpha = 0.05, verbose = FALSE)$power),
  e3 = sapply(n_seq, function(k) power.f.ancova(eta.squared = 0.10, factor.levels = c(2, 3), target.effect = "A:B", n.total = k, alpha = 0.05, verbose = FALSE)$power)
)
p_long <- pivot_longer(p_dat, cols = c(e1, e2, e3), names_to = "eff", values_to = "power")   # p_long：转长格式画多条曲线
p_long$eff <- factor(p_long$eff, levels = c("e1", "e2", "e3"), labels = c("0.02", "0.06", "0.10"))
ggplot(p_long, aes(x = n, y = power, color = eff)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0.80, linetype = "dashed") + # 目标检验力 0.80 参考线
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
  labs(x = "总样本量", y = "统计检验力", color = "η²p") +
  theme_classic()

# 【输出怎么看（power.f.ancova）】
#   找控制台里带箭头「<<」的那一行：
#     求检验力 → 看 power = ...
#     求样本量 → 看 n.total = ...（总人数！除以处理组合数 a×b 再向上取整，才是每个组合的人数）
#
# 【报告怎么写（两因素检验力与样本量规划）】
#   在 [a] × [b] 完全随机两因素设计下，设定 α = [α]、目标检验力 [0.80]、预计偏 η²p = [值]，
#   分别对 g 的主效应、h 的主效应和交互作用进行样本量规划，结果依次为 [n_A]、[n_B]、[n_AB] 人；
#   取三者最大值，共需最小总样本量 [总人数] 人（平均每个处理组合 [ceiling(总人数 / (a*b))] 人）。


# ---- 11 取出数值、报告顺序 ----
aov_tab <- anova(afex_model)                           # aov_tab：方差分析表（数据框），用 aov_tab["g:h", "F"] 这类写法取数
aov_tab                                                # 行名是 g、h、g:h；列：num Df、den Df、MSE、F、ges、Pr(>F)
aov_tab["g:h", "F"]                                    # 交互作用的 F 值
aov_tab["g:h", "Pr(>F)"]                               # 交互作用的 p 值（很小时显示成 e-10，用 format(x, scientific = FALSE) 展开）
# 报告总顺序速查：
#   1. 描述统计（各处理组合人数、平均数、标准差）
#   2. 独立性说明 + 莱文方差齐性检验
#   3. 两因素方差分析：分别写 g 主效应、h 主效应、g:h 交互作用的 F(df1, df2)、p、η²p
#   4. 交互作用显著   → 简单效应检验（joint_tests）→ 显著且水平数 > 2 的因素做条件两两比较（含 p 和 Cohen's d）
#      交互作用不显著 → 只对显著且水平数 > 2 的主效应做事后两两比较
