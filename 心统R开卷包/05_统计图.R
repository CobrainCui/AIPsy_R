# ==============================================================
# 05 统计图
# ==============================================================
# 目录
#   1 ggplot 的基本写法
#   2 条形图
#     2.1 两个分类变量：并排百分比条形图（柱顶标 %）   2.2 分面条形图（同刻度对比）
#     2.3 分类变量频数与比例条形图   2.4 已经汇总好的平均数（geom_col）
#   3 箱线图、小提琴图
#   4 直方图（连续变量的频数分布）
#   5 保存图形
#   6 图的修饰：标题、坐标轴、主题、参考线、标注、中文字体
#   7 折线图（平均数随时间变化）
#   8 散点图
#   9 饼图（圆形图）
#
# 使用提示：每类图后面紧跟【图怎么看】和【图题与报告怎么写】，照着核对与填空即可
# 记号：dat=数据框  y x=数值变量  g h=分类变量（因子）  x1 x2 x3=宽格式的三次测量
#       p=画好的图形对象（9 里 pie_dat 的 p 是比例列）  means=各组平均数汇总表
#       tab=g 与 h 的列联表  plot_dat=并排条形图用的长格式数据框  pct=百分比那一列
#       dat_long=转成长格式后的数据框  time=长格式里第几次测量这一列  score=长格式里的分数列
#       line_dat=折线图用的两列数据框  t v=line_dat 的横轴列与纵轴列
#       pie_dat=饼图用的比例数据框  lab=饼图上的百分比标签
# 概率分布的图见 06 号文件；Q-Q 图见 07 号文件；带置信区间的图见 09 号文件
# ==============================================================


# ---- 1 ggplot 的基本写法 ----
library(ggplot2)
# ggplot(数据框, aes(x = 横轴变量, y = 纵轴变量)) + 几何对象（geom_*）+ labs(...) + theme(...)
# 写在 aes() 里面的是"映射"：颜色随变量取值变化，自动生成图例，如 aes(color = g)
# 写在 aes() 外面的是"设定"：所有点同一个颜色，没有图例，如 geom_point(color = "blue")
p <- ggplot(dat, aes(x = x, y = y)) + geom_point()   # p：画好的图形对象；直接写 p 就显示，循环或函数里要 print(p)
print(p)                                      # 在循环或函数里画图时要 print()；保存图形见 5

# 【输出怎么看】
#   图会出现在 RStudio 右下角的 Plots 面板里（点击 Zoom 可以放大看）。
#   如果控制台出现红字提示 Removed X rows containing missing values...：
#     不是报错！只是提示有 X 行数据含 NA，画图时已自动跳过这些缺失行。


# ---- 2 条形图 ----

# 2.1 两个分类变量：并排百分比条形图（每个 g 类别下，h 的各类别并排；纵轴用 h 内的百分比，柱顶标数值）
tab <- table(dat$g, dat$h)                                            # tab：g 与 h 的列联表，行是 g、列是 h
plot_dat <- as.data.frame(100 * prop.table(tab, margin = 2))            # 按列求百分比后转成长格式；plot_dat：画并排条形图用的长格式数据框
names(plot_dat) <- c("g", "h", "pct")                                   # 三列：g 类别、h 类别、百分比；pct：百分比那一列
ggplot(plot_dat, aes(x = g, y = pct, fill = h)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.7) +       # position_dodge 并排；两个 width 相等时不留空也不重叠；width = 柱子宽度
  geom_text(aes(label = paste0(round(pct, 1), "%")),                    # 柱顶标百分比（保留 1 位小数）
            position = position_dodge(width = 0.7), vjust = -0.3, size = 3.5) +
  scale_fill_manual(values = c("#426B8B", "#C78059")) +                 # 自己指定颜色（个数 = h 的类别数）
  scale_y_continuous(labels = function(v) paste0(v, "%"),               # 纵轴刻度显示成百分比；v：纵轴刻度的数值
                     expand = expansion(mult = c(0, 0.15))) +           # 顶部留 15% 空隙，防止柱顶标签被截断
  labs(x = "g 类别", y = "h 内百分比", fill = "h") +
  theme_classic()
# 想按行求百分比就把 margin 改成 1；想画频数就把 100 * prop.table(...) 改成 tab

# 2.2 分面条形图（按 h 分成左右并排的小图，共享纵轴刻度方便比较）
ggplot(dat[!is.na(dat$g) & !is.na(dat$h), ], aes(x = g)) +
  geom_bar(fill = "steelblue", color = "black") +
  facet_wrap(~ h, ncol = 2, scales = "fixed") +                         # ncol = 列数；scales = "fixed" 各小图纵轴刻度统一
  labs(x = "g 类别", y = "频数") +
  theme_classic()

# 2.3 分类变量各类别的频数与比例条形图
barplot(table(dat$g), xlab = "类别", ylab = "频数", col = "gray80")     # 基础绘图：table 的结果直接画；col = 柱子颜色
ggplot(dat, aes(x = g)) + geom_bar() +                                  # ggplot：自动计数，不用先 table
  labs(x = "类别", y = "频数")                                            # labs：x 是横轴标题，y 是纵轴标题
ggplot(dat[!is.na(dat$g), ], aes(x = g, y = after_stat(count / sum(count)))) +   # 纵轴改成各组占总数的比例（小数）
  geom_bar(fill = "steelblue", color = "black") +
  scale_y_continuous(labels = function(v) paste0(round(v * 100, 1), "%")) +      # 如要显示小数比例，去掉这一行即可
  labs(x = "类别", y = "比例") +
  theme_classic()

# 2.4 已经汇总好的数据（如各组平均数）：用 geom_col，柱子高度 = y 的取值
means <- aggregate(y ~ g, data = dat, FUN = mean)                       # 先汇总出各组平均数；means：各组平均数表，柱高取它的 y 列
ggplot(means, aes(x = g, y = y)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(y, 1)), vjust = -0.5) +                   # 在柱子上标数值（保留 1 位小数）；label = 柱上显示的数值，vjust = 文字相对柱顶的位置
  labs(x = "组别", y = "平均数")
# geom_bar(stat = "identity") 和 geom_col() 效果一样

# 【图怎么看（交图前自检）】
#   1. 横轴、纵轴标题是否都改成了题目对应的中文变量名（不要留着 "g"、"y"）。
#   2. 纵轴是什么就写什么：频数写“频数”，平均数写“平均数”，百分比写“[h] 内百分比”。
#   3. 柱顶标了数字时，看顶上的字有没有被图框裁掉（被裁就调大 expand = expansion(mult = c(0, 0.15))）。
#   4. 区分条形图和直方图：条形图画分类变量（柱子之间有空隙），直方图画连续变量（柱子相连）。
#
# 【报告怎么写（图题与图注）】
#   图题与坐标轴说明：
#     图 [编号] 呈现了 y 在 g 各组上的分布；
#     横轴为 [g 的名称]，纵轴为 [频数 / 平均数 / h 内百分比]。
#
#   图注：
#     注：图 [编号] 为 [条形图/折线图]，柱高为 [平均数/百分比]，
#     误差棒为 [标准误 / 标准差 / 95% 置信区间]，各组有效人数 n = [有效人数]。
#     （柱上标了数值时补充：柱上数字为 [平均数/百分比]，保留 [一] 位小数。）
#
#   提醒：
#     1. 图注和正文数据必须一致；图里不要乱写“显著”结论，统计检验结论写在正文。
#     2. 有颜色映射时（fill / color），记得在 labs() 里写图例标题。
#     3. 如果画了误差棒（见 09 号文件），必须写清是标准误、标准差还是 95% CI，三者不能混。


# ---- 3 箱线图、小提琴图 ----
ggplot(dat, aes(x = g, y = y)) + geom_boxplot(width = 0.6) +            # 按 g 分组（考试高频）
  labs(x = "g", y = "y") +
  theme_classic()
ggplot(dat[!is.na(dat$y) & !is.na(dat$g), ], aes(x = g, y = y, fill = g)) +   # 先去缺失并按组配色
  geom_boxplot(width = 0.5) +
  labs(x = "g", y = "y", fill = "g") +
  theme_classic()
ggplot(dat, aes(x = "", y = y)) + geom_boxplot(width = 0.4) +           # 整体分布
  labs(x = NULL, y = "y")
# 箱体：Q1 到 Q3（中间 50%），粗线 = 中位数；须线延伸到 Q1 - 1.5×IQR、Q3 + 1.5×IQR 以内的最值；之外的点是极端值
ggplot(dat, aes(x = g, y = y)) +                                        # 小提琴图（密度曲线）
  geom_violin() + geom_boxplot(width = 0.15)
boxplot(y ~ g, data = dat)                                              # 基础绘图的箱线图
# 极端值是哪几个、每组有几个：见 07 号文件

# 【图怎么看】
#   箱体下沿     = Q1（第一四分位数，25% 位置）
#   箱内粗横线   = 中位数（Q2，50% 位置；注意不是平均数！）
#   箱体上沿     = Q3（第三四分位数，75% 位置）
#   箱体高度     = IQR（四分位距 = Q3 - Q1），箱子越短说明中间 50% 数据越集中
#   上下须线     = 延伸到 Q1 - 1.5×IQR 和 Q3 + 1.5×IQR 范围内的实际最值
#   须线外的圆点 = 极端值（离群点）；具体有几个、数值是多少用 07 号文件算，不要只靠肉眼数（重合点会遮挡）
#
# 【报告怎么写】
#   箱体为第一到第三四分位数，粗线为中位数，
#   须线之外的点为极端值，共 [极端值个数] 个（具体数值与边界见 07 号文件）。
#
#   提醒：
#     箱线图反映的是四分位距（中位数与离散度），不能只凭箱线图去比较点估计的有效性（有效性要比标准误）。


# ---- 4 直方图 ----
hist(dat$y, xlab = "y", ylab = "频数", main = "")                       # 基础绘图；main = "" 去掉标题；xlab、ylab 是横轴、纵轴名字
hist(dat$y, breaks = seq(0, 100, by = 10), right = FALSE, main = "")    # 自己指定组距；right = FALSE 左闭右开；breaks = 各组的断点
ggplot(dat, aes(x = y)) +
  geom_histogram(binwidth = 5, boundary = 35, closed = "left", fill = "gray80", color = "white") +
  labs(x = "y", y = "频数")
#   binwidth 组距；boundary 一个组的边界位置（让各组从它开始排）；closed = "left" 左闭右开
#   不指定 binwidth 时默认分 30 组
#   区间要和频数表一致：cut(..., right = FALSE) 对应 closed = "left"，hist(..., right = FALSE)
#   直方图（geom_histogram，柱子相连）和分类条形图（geom_col / geom_bar，柱子有空隙）不是一回事
ggplot(dat, aes(x = y)) +                                               # 纵轴改成概率密度
  geom_histogram(aes(y = after_stat(density)), binwidth = 5, fill = "gray80", color = "white")

# 【图怎么看】
#   钟形且左右对称      → 分布接近正态
#   尾巴往右边拉得很长  → 右偏（正偏态），高分端有极少数很高的人
#   尾巴往左边拉得很长  → 左偏（负偏态），低分端有极少数很低的人
#   纵轴是频数（count） → 柱高 = 这个分数段里的人数
#   纵轴是密度（density）→ 柱子总面积 = 1，方便叠加理论正态曲线（见 06 号文件）


# ---- 5 保存图形 ----
p <- ggplot(dat, aes(x = g, y = y)) + geom_boxplot()                     # p：要保存的图形对象
ggsave("图1.png", plot = p, width = 6, height = 6, dpi = 300)           # ggplot：文件名、图形对象、宽高（英寸）、分辨率；plot = 要保存的图形对象
png("图2.png", width = 1800, height = 1800, res = 300)                  # 基础绘图：先打开图形设备，画图，再关闭；width、height 是像素，res = 分辨率
hist(dat$y, main = "")
dev.off()                                                              # dev.off()：关闭图形设备，文件才真正写完

# 【输出怎么看】
#   ggsave(...)         运行后控制台无报错（有时提示 Saving 6 x 6 in image），图片会存到当前工作目录（getwd() 可查看路径）
#   dev.off()           控制台输出 null device / 1 表示画板已正常关闭，图片文件已写入磁盘
#
# 【报告怎么写】
#   图按题目要求命名并编号，保存为 [文件名]，正文里写“见图 [编号]”。
#   分辨率 [300] dpi，宽 [6] 英寸、高 [6] 英寸。
#
#   提醒：
#     题目指定了文件名、尺寸和格式就按题目；本包里的“图1.png”只是占位名；
#     用 png() / pdf() 保存基础绘图后一定要运行 dev.off()，否则图片是空的打不开。


# ---- 6 图的修饰 ----
p <- ggplot(dat, aes(x = g, y = y)) + geom_boxplot()                     # p：箱线图对象，下面各行在 p 上叠加修饰
p + labs(x = "横轴标题", y = "纵轴标题", title = "图的标题")             # 标题
p + theme_classic()                                                     # 主题：theme_classic 简洁白底；theme_bw 带框
p + theme(axis.title = element_text(size = 14), axis.text = element_text(size = 12))   # 轴标题、刻度字号；axis.title = 轴标题，axis.text = 刻度文字
p + theme(legend.position = "top")                                      # 图例位置："top" "bottom" "none"
p + scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 10))    # 纵轴范围和刻度；limits = 纵轴范围，breaks = 刻度位置
p + scale_y_continuous(expand = c(0, 0))                                # 柱子底部紧贴横轴；expand = c(0, 0) 去掉轴两端留白
p + scale_x_discrete(labels = c("甲", "乙", "丙"))                      # 改横轴类别的显示文字
p + geom_hline(yintercept = 60, linetype = "dashed", color = "red")     # 水平参考线；竖直线用 geom_vline(xintercept = )
p + annotate("text", x = 2, y = 90, label = "标注文字")                 # 在指定位置加文字；x、y = 标注位置，label = 文字内容
p + annotate("point", x = 2, y = 60, size = 3)                          # 在指定位置加点
p + theme_classic(base_family = "SimSun")                               # 中文显示成方框时指定中文字体；base_family = 字体名

# 【报告怎么写（图上标了显著性标记时）】
#   显著时：
#     依据 g 分组，y 的平均数在两组之间差异显著，
#     t([df]) = [t]，p [p]，95% CI [下限, 上限]（见图 [编号]）。
#
#   不显著时：
#     现有样本没有提供充分证据认为两组 y 的平均数存在差异，
#     t([df]) = [t]，p = [p]（见图 [编号]）。
#
#   提醒：
#     图上标了 * / ** / *** 时，图注和正文要写清来自哪个统计检验；
#     p 小于 0.001 一律写 p < .001，不要写 p = .000；
#     报告顺序：描述统计 → 前提检验 → 主检验 → 效应量 → 事后检验。


# ---- 7 折线图 ----
# 同一批人多次测量：折线图画各时间点的平均数。ggplot 需要长格式：
#   长格式 = 每次测量一行（列：id、time、y）；宽格式 = 每人一行（列：id、x1 x2 x3）
library(tidyr)
dat_long <- pivot_longer(dat, cols = c(x1, x2, x3), names_to = "time", values_to = "score")   # dat_long：长格式数据框，每个被试每次测量占一行（id、time、score 三列）
ggplot(dat_long, aes(x = time, y = score, group = 1)) +   # group = 1：把各时间点当成同一组，连成一条线
  stat_summary(geom = "line", fun = "mean", linewidth = 1.2) +          # 各时间点平均数连线；fun = 汇总函数，linewidth = 线宽
  stat_summary(geom = "point", fun = "mean", size = 4) +                # 各时间点的平均数点；size = 点的大小
  labs(x = "测量时间", y = "平均数")
# 带 95% 置信区间的误差棒见 09 号文件
# 已经有"横轴、纵轴"两列数据时：
line_dat <- data.frame(t = 1:5, v = c(3, 5, 4, 6, 8))                   # line_dat：折线图用的两列数据框，t 是横轴、v 是纵轴
ggplot(line_dat, aes(x = t, y = v)) + geom_line() + geom_point(size = 3)

# 【图怎么看】
#   横轴从左到右是时间/条件顺序；每个圆点 = 该时间点的平均数，连线展示上升、下降还是先升后降的趋势。
#   如果漏写 group = 1，折线可能连不起来（只剩孤零零的点）。


# ---- 8 散点图 ----
ggplot(dat, aes(x = x, y = y)) + geom_point()
ggplot(dat, aes(x = x, y = y, color = g)) + geom_point() +              # 颜色映射到 g，自动出图例
  scale_color_manual(values = c("gray30", "orange", "steelblue"))       # 自己指定颜色（个数 = g 的类别数）

# 【图怎么看】
#   每个点代表一个被试的 (x, y) 两个分数：
#     左下到右上倾斜 → 正相关（x 越大，y 越大）
#     左上到右下倾斜 → 负相关（x 越大，y 越小）
#     散成一团无方向 → 基本无线性相关
#     整体弯成弧形   → 非线性关系，直接做皮尔逊相关或一元线性回归会失真


# ---- 9 饼图（圆形图）----
# 思路：先画一根单列的堆叠条形，再用 coord_polar 卷成圆
pie_dat <- as.data.frame(prop.table(table(dat$g)))                      # 各类别比例；pie_dat：饼图用的比例数据框
names(pie_dat) <- c("g", "p")                                           # p：各类别比例这一列（不是 1 里的图形对象）
pie_dat$lab <- sprintf("%.1f%%", 100 * pie_dat$p)                       # 标签：百分比，保留 1 位小数；lab：饼图上显示的百分比标签
ggplot(pie_dat, aes(x = "", y = p, fill = g)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +                                           # theta = "y"：按纵轴方向卷成圆
  geom_text(aes(label = lab), position = position_stack(vjust = 0.5)) +   # vjust = 0.5：标签落在每一段的中间
  labs(fill = "类别") +
  theme_void()                                                          # 去掉坐标轴和灰色背景

# 【图怎么看】
#   扇形面积与标签百分比对应各类别占总体的比例，全部加起来 = 100%。
