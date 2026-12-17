# ==============================================================
# 15 一元线性回归
# ==============================================================
# 目录
#   1 数据格式、数据准备与初步探索
#   2 建立一元线性回归模型与摘要解读
#   3 提取回归系数、置信区间与标准化回归系数
#   4 拟合值、残差与方差分析表
#   5 不用 lm，手算回归系数、方差分析与估计标准误
#   6 残差诊断图与残差正态性检验
#   7 残差独立性检验（Durbin-Watson 检验）
#   8 回归预测：点估计、平均值置信区间、个体值预测区间
#   9 散点图加回归拟合直线
#   10 统计检验力、样本量规划与检验力曲线
#   11 取出数值、报告顺序
#   12 报告写法（填空模板）
# 记号：dat=数据框  x=自变量（预测变量，连续数值）  y=因变量（结果变量，连续数值）  fit=回归模型对象  s=模型摘要对象  new_dat=待预测的新自变量数据框  x0=给定自变量取值
# 回归区分自变量 x 和因变量 y（单向预测），按理论定角色
# |β| 参考：0.1 小、0.3 中、0.5 大
# Cohen's f² 参考：0.02 小、0.15 中、0.35 大
# 对应 R²：0.02 小、0.13 中、0.26 大
# ==============================================================


# ---- 1 数据格式、数据准备与初步探索 ----
# 长格式：每个被试一行；x 一列，y 一列
# 若有 95/99/999 等无效编码先剔除（见 02 号文件 3）
dat <- dat[!is.na(dat$x) & !is.na(dat$y), ]        # dat：去掉自变量 x 或因变量 y 有缺失的行
summary(dat[, c("x", "y")])                        # 描述性统计：最小值、四分位数、中位数、平均数、最大值
cor(dat$x, dat$y, use = "complete.obs")            # 初步看皮尔逊相关 r 的方向和强度（加 use 防止遇到 NA 返回 NA；检验见 14 号文件 2）


# ---- 2 建立一元线性回归模型与摘要解读 ----
# lm(y ~ x, data = dat)：波浪线左为因变量 y，右为自变量 x
fit <- lm(y ~ x, data = dat)                       # fit：一元线性回归模型对象（最小二乘法 OLS）
s <- summary(fit)                                  # s：模型摘要对象（残差、系数表、R²、整体 F 检验）
print(s, digits = 6)                               # digits = 6 展开更多有效数字，方便按要求保留三位小数
# Residuals：残差五数概括，初看分布是否对称
# Coefficients：Estimate=a/b，SE=标准误
#   t value=t 统计量，Pr(>|t|)=双侧 p 值
# Residual SE：估计标准误 SE_YX，df=n-2
# Multiple R-squared：决定系数 R² = r²
# Adjusted R-squared：调整 R²（多元回归再看）
# F-statistic：整体 F(1,n-2)，一元 F=t²


# ---- 3 提取回归系数、置信区间与标准化回归系数 ----
# 3.1 非标准化回归系数及其置信区间
round(coef(fit), 4)                                # 非标准化回归系数：(Intercept)=截距 a，x=斜率 b
round(confint(fit), 4)                             # 非标准化回归系数的 95% 置信区间（不含 0 支持显著）
round(confint(fit, level = 0.99), 4)               # level = 置信水平（默认 0.95，改 0.99 得 99% CI）
# 截距 a：x = 0 时 y 均数估计值（x = 0 有意义才解释）
# 斜率 b：x 每增 1 单位，y 平均变化 b 个单位

# 3.2 标准化回归系数 β 及 95% 置信区间（一元中 β = r）
library(effectsize)
std_b <- standardize_parameters(fit)               # std_b：标准化回归系数 β 及其 95% 置信区间
print(std_b, digits = 6)
# 也可对 x 和 y 分别做 Z 标准化后再回归（截距必为 0）
fit_z <- lm(scale(y) ~ scale(x), data = dat)       # fit_z：标准化变量的回归模型，斜率即 β
coef(fit_z)


# ---- 4 拟合值、残差与方差分析表 ----
y_hat <- fitted(fit)                               # y_hat：样本各观测的因变量拟合值（预测值 ŷ）
res_e <- residuals(fit)                            # res_e：样本各观测的残差（e = y - ŷ）
y_hat[1:3]                                         # 查看前 3 个观测的拟合值
res_e[1:3]                                         # 查看前 3 个观测的残差
anova(fit)                                         # 回归方差分析表：SS回归、SS残差、df、MS、F、p


# ---- 5 不用 lm，手算回归系数、方差分析与估计标准误 ----
n <- nrow(dat)                                     # n：有效样本量
ss_x <- sum((dat$x - mean(dat$x))^2)               # ss_x：自变量 x 的离均差平方和 SS_X
ss_y <- sum((dat$y - mean(dat$y))^2)               # ss_y：因变量总平方和 SS_总
sp <- sum((dat$x - mean(dat$x)) * (dat$y - mean(dat$y)))   # sp：x 与 y 的离均差乘积和 SP
b_hat <- sp / ss_x                                 # b_hat：斜率 b = SP / SS_X（也等于 r * sd(y) / sd(x)）
a_hat <- mean(dat$y) - b_hat * mean(dat$x)         # a_hat：截距 a = mean(y) - b * mean(x)
y_pred <- a_hat + b_hat * dat$x                    # y_pred：手算预测值 ŷ
ss_reg <- sum((y_pred - mean(dat$y))^2)            # ss_reg：回归平方和 SS_回归 = b² * SS_X
ss_res <- sum((dat$y - y_pred)^2)                  # ss_res：残差平方和 SS_残差 = SS_总 - SS_回归
r2_hat <- ss_reg / ss_y                            # r2_hat：决定系数 R² = SS_回归 / SS_总
df_reg <- 1                                        # df_reg：回归自由度（一元回归固定为 1）
df_res <- n - 2                                    # df_res：残差自由度 = n - 2
ms_reg <- ss_reg / df_reg                          # ms_reg：回归均方 MS_回归
ms_res <- ss_res / df_res                          # ms_res：残差均方 MS_残差
F_val <- ms_reg / ms_res                           # F_val：整体有效性 F = MS_回归 / MS_残差
p_F <- pf(F_val, df1 = df_reg, df2 = df_res, lower.tail = FALSE)   # p_F：整体 F 检验 p 值
F_crit <- qf(0.95, df1 = df_reg, df2 = df_res)     # F_crit：α = 0.05 时 F 分布临界值
se_yx <- sqrt(ms_res)                              # se_yx：回归方程估计标准误 SE_YX = sqrt(SS_残差 / df_残差)
se_b <- se_yx / sqrt(ss_x)                         # se_b：回归系数 b 的估计标准误 SE_b
t_b <- b_hat / se_b                                # t_b：斜率 t 检验统计量（满足 t_b^2 == F_val）
p_t <- pt(abs(t_b), df = df_res, lower.tail = FALSE) * 2   # p_t：斜率双侧检验 p 值
t_crit <- qt(0.975, df = df_res)                   # t_crit：α = 0.05 双侧 t 临界值（df = n - 2）
round(c(a = a_hat, b = b_hat, R2 = r2_hat, SE_YX = se_yx, SE_b = se_b, t = t_b, F = F_val), 4)
round(c(F_crit = F_crit, p_F = p_F, t_crit = t_crit, p_t = p_t), 4)


# ---- 6 残差诊断图与残差正态性检验 ----
# 6.1 四张残差诊断图（2 行 2 列合并显示）
old_par <- par(mfrow = c(2, 2))                    # old_par：保存原画布参数，同时把绘图区设为 2 行 2 列
plot(fit)                                          # 四张诊断图：线性、正态性、方差齐性、异常值
par(old_par)                                       # 恢复 1 行 1 列画布，避免影响后续画图
# 图1 残差-拟合图：查线性；点绕 0 散、红线近平
# 图2 正态 Q-Q 图：查残差正态；点贴参考直线
# 图3 尺度-位置图：查方差齐性；红线近平、无喇叭形
# 图4 残差-杠杆值图：查强影响异常值（平均杠杆 2/n）

# 6.2 残差夏皮罗-威尔克正态性检验（见 07 号 1.1）
shapiro.test(residuals(fit))                       # p > α 无法拒绝残差正态性的虚无假设（结合 Q-Q 图判断）

# 6.3 排查可疑个案与敏感性检验（图 4 标出高杠杆/大残差个案时）
lev <- hatvalues(fit)                              # lev：各观测杠杆值（取值 0–1，一元平均 2/n）
head(order(lev, decreasing = TRUE), 3)             # 杠杆值最大的前 3 个行号，核对是否录入错误
fit_sub <- lm(y ~ x, data = dat[-c(1, 2), ])       # fit_sub：删去可疑行后重拟合（行号按图 4 标号改），看结论是否稳健
summary(fit_sub)


# ---- 7 残差独立性检验（Durbin-Watson 检验）----
library(car)
# 【查冲突】car 会盖住 dplyr::recode
# 重编码写 dplyr::recode()（见 01、03）
set.seed(123)                                      # durbinWatsonTest 的 p 值用随机自助抽样算，设种子避免每次跑 p 值轻微浮动
dw <- durbinWatsonTest(fit)                        # dw：一阶自相关与 D-W 检验结果（H0：残差无一阶自相关）
dw
# D-W 取值 0–4，接近 2 表示残差无自相关
# 经验 1.5–2.5 可接受，严格标准 1.8–2.2
# p > α 且 DW 接近 2：残差独立性基本满足


# ---- 8 回归预测：点估计、平均值置信区间、个体值预测区间 ----
# newdata 里自变量列名必须与模型中的 x 完全一致
new_dat <- data.frame(x = c(mean(dat$x) - sd(dat$x), mean(dat$x), mean(dat$x) + sd(dat$x)))   # new_dat：待预测的新自变量数据框（数值按题目改）
predict(fit, newdata = new_dat)                    # 点预测值 ŷ0
pred_ci <- predict(fit, newdata = new_dat, interval = "confidence", level = 0.95)   # pred_ci：平均值的 95% 置信区间（较窄，估计该 x 水平下的平均 y）
pred_ci
pred_pi <- predict(fit, newdata = new_dat, interval = "prediction", level = 0.95)   # pred_pi：个体值的 95% 预测区间（更宽，预测某个具体个体的 y）
pred_pi
# confidence：平均值置信区间（较窄）
# prediction：个体值预测区间（较宽）
# level = 置信水平（默认 0.95）；x 离均值越远，区间越宽

# 8.1 手算单个 x0 的两个区间（df = n - 2）
x0 <- mean(dat$x)                                  # x0：给定的自变量取值（按题目改）
y0 <- a_hat + b_hat * x0                           # y0：x0 对应的点预测值 ŷ0
se_mean <- se_yx * sqrt(1 / n + (x0 - mean(dat$x))^2 / ss_x)         # se_mean：平均值预测的标准误
se_ind  <- se_yx * sqrt(1 + 1 / n + (x0 - mean(dat$x))^2 / ss_x)     # se_ind：个体值预测的标准误
c(fit = y0, lwr = y0 - t_crit * se_mean, upr = y0 + t_crit * se_mean) # 平均值 95% 置信区间
c(fit = y0, lwr = y0 - t_crit * se_ind,  upr = y0 + t_crit * se_ind)  # 个体值 95% 预测区间


# ---- 9 散点图加回归拟合直线 ----
library(ggplot2)
p_reg <- ggplot(dat, aes(x = x, y = y)) +          # p_reg：散点图叠加回归直线与 95% 置信带
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, level = 0.95) +   # method = "lm" 线性拟合；se = TRUE 画平均值 95% 置信带
  labs(title = "x 对 y 的一元线性回归", x = "x", y = "y") +
  theme_bw()
p_reg

# 同时叠加个体值 95% 预测区间虚线（阴影为平均值置信区间，虚线为个体值预测区间）
pi_df <- cbind(dat, as.data.frame(predict(fit, newdata = dat, interval = "prediction")))   # pi_df：原数据拼上个体值 95% 预测区间上下限
ggplot(pi_df, aes(x = x, y = y)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, level = 0.95) +
  geom_line(aes(y = lwr), linetype = "dashed") +   # 个体值预测区间下限
  geom_line(aes(y = upr), linetype = "dashed") +   # 个体值预测区间上限
  labs(x = "x", y = "y") +
  theme_bw()


# ---- 10 统计检验力与样本量规划 ----
# 10.1 单次检验力与样本量规划
# pwr.f2.test：u = 分子自由度（一元回归 = 1）
#   v = 分母自由度（n - u - 1 = n - 2）
#   f2 = Cohen's f² = R² / (1 - R²)
#   sig.level = 显著性水平，power = 目标检验力
library(pwr)
R2 <- 0.13                                         # R2：预期决定系数（小 0.02、中 0.13、大 0.26）
f2 <- R2 / (1 - R2)                                # f2：换算得到的 Cohen's f²（小 0.02、中 0.15、大 0.35）
pw_n <- pwr.f2.test(u = 1, f2 = f2, power = 0.80, sig.level = 0.05)   # pw_n：给目标检验力求所需分母自由度 v
pw_n
ceiling(pw_n$v + 1 + 1)                            # 总样本量 n = v + u + 1，向上取整（R² = 0.13 时得 55）
# 已知样本量 n 求检验力：代入 v = n - 2（省略 power）
n_obs <- nrow(dat)                                 # n_obs：现有有效样本量
pwr.f2.test(u = 1, v = n_obs - 2, f2 = f2, sig.level = 0.05)

# 10.2 检验力随样本量变化的曲线（注意 v = n - 2，标出达到 0.80 的最小样本量）
n_seq <- 20:200                                    # n_seq：样本量取值范围（按题目改）
power_val <- pwr.f2.test(u = 1, v = n_seq - 2, f2 = f2, sig.level = 0.05)$power   # power_val：各样本量对应的检验力
power_dat <- data.frame(n = n_seq, power = power_val)   # power_dat：画检验力曲线用的数据框
n_80 <- power_dat$n[power_dat$power >= 0.80][1]    # n_80：第一次达到 0.80 的样本量
p_80 <- power_dat$power[power_dat$n == n_80]       # p_80：n_80 对应的检验力
ggplot(power_dat, aes(x = n, y = power)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0.80, linetype = "dashed") +   # 目标检验力参考线
  annotate("point", x = n_80, y = p_80, size = 3.5) +
  annotate("text", x = n_80, y = p_80 + 0.04, label = paste0("n = ", n_80)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
  labs(x = "样本量", y = "统计检验力") +
  theme_classic()


# ---- 11 取出数值、报告顺序 ----
coef(fit)[1]                                       # 截距 a
coef(fit)[2]                                       # 非标准化斜率 b
s$coefficients["x", "Std. Error"]                  # 斜率标准误 SE_b
s$coefficients["x", "t value"]                     # 斜率 t 值
s$coefficients["x", "Pr(>|t|)"]                    # 斜率双侧 p 值
confint(fit)["x", ]                                # 斜率 95% 置信区间
s$r.squared                                        # 决定系数 R²
s$adj.r.squared                                    # 调整 R²
s$sigma                                            # 残差标准误（估计标准误 SE_YX）
s$fstatistic                                       # 整体 F 值、numdf（1）、dendf（n - 2）
pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE)   # 整体 F 检验 p 值
# 报告顺序：描述与相关 → 模型诊断 → 整体 F 与 R²
# 再报非标准化 b（SE、t、p、95% CI）
# 可选报标准化 β（95% CI）与回归方程


# ---- 12 报告写法（填空模板）----
# 【报告：一元线性回归】
#   以 y 为因变量、x 为自变量进行一元线性回归分析。结果显示，x 能显著[正向/负向]预测 y，
#   F(1, [df_残差]) = [F]，p [p]，R² = [R²]，表明 x 可以解释 y 总变异的 [R²百分比]%。
#   非标准化回归系数为 b = [b]（SE = [SE]），t([df_残差]) = [t]，p [p]，95% CI [[下限], [上限]]，
#   说明 x 每增加 1 个单位，y 平均[增加/减少] [|b|] 个单位。
#   选报标准化系数与方程：标准化回归系数 β = [β]，95% CI [[下限], [上限]]，属于[小/中/大]效应；
#   回归方程为 ŷ = [a] + [b]x。
#   不显著：现有样本没有提供充分证据认为 x 能显著预测 y，F(1, [df_残差]) = [F]，p = [p]，R² = [R²]，b = [b]，t([df_残差]) = [t]，p = [p]。
# 提醒：至少报自变量因变量名称、整体 F 检验、R²、b 及其显著性检验，建议补 b 的 95% CI；一元中 df_残差 = n - 2、β = r、F = t²；p 小于 .001 写 p < .001。
# 【报告：回归模型诊断】
#   残差诊断图显示，残差-拟合图中散点大致随机分布在 0 两侧且平滑曲线平缓，线性关系基本合理；
#   正态 Q-Q 图中散点基本贴合参考直线（夏皮罗-威尔克检验 W = [W]，p = [p]），残差近似正态；
#   尺度-位置图中平滑曲线平缓、无明显喇叭形，基本满足方差齐性；
#   Durbin-Watson 检验 DW = [DW]，p = [p]（p > α 且 DW 接近 2），残差无显著一阶自相关，满足独立性假设。
# 提醒：若残差-杠杆值图标出高影响个案，需核对录入并删后重拟合做敏感性检查；若结论明显改变，要在报告中说明。
# 【报告：回归预测与区间估计】
#   当 x = [x0] 时，y 的点预测值为 [fit]；该水平下 y 平均值的 95% 置信区间为 [[lwr], [upr]]，
#   具体个体 y 值的 95% 预测区间为 [[lwr], [upr]]。
# 提醒：关心某 x 水平下的平均水平用平均值置信区间（confidence，较窄）；预测具体某个个体用个体值预测区间（prediction，较宽）。
# 【报告：一元线性回归样本量规划】
#   本研究采用 R 程序包 pwr 中的 pwr.f2.test 函数进行一元线性回归的样本量规划。
#   依据 Cohen（1988）对效应量的界定，将[小/中/大]效应量设定为 R² = [R²]，对应 Cohen's f² = R² / (1 - R²) = [f²]。
#   在显著性水平 α = [α]、目标统计检验力为 [power]、预测变量数为 1 的条件下，
#   当有效样本量不少于 [n] 名时，统计检验力即可达到 [power]。
# 提醒：pwr.f2.test 返回分母自由度 v，总样本量必须用 ceiling(v + u + 1)（一元为 v + 2）向上取整。
