# ==============================================================
# 01 安装与加载包
# ==============================================================
# 目录
#   1 安装（1.1 简洁版一行全装 / 1.2 考前断网保险版与自检）
#   2 加载（需要哪个包就复制哪一行到自己脚本的最前面）
#   3 包与函数对照（搜函数名，看在哪个包里）
#   4 同名函数冲突（谁盖住谁、怎么查）
# 记号：本文件不碰数据，只装包和加载包
# dat / y / x / g / h / id 的含义见 02–15 号文件各自的记号行
# ==============================================================


# ---- 1 安装（联网时运行一次，二选一）----
# 1.1 简洁版：一行全装（断网前先跑这一条）
install.packages(c(
  "tidyverse", "DescTools", "psych", "effectsize", "pwr",
  "rstatix", "emmeans", "afex", "pwrss", "Hmisc",
  "readxl", "haven", "polycor", "car", "vartest",
  "lme4", "carData", "ISLR2", "pbkrtest", "multcomp"
))

# 1.2 考前断网保险版：国内镜像 + 只补装缺失包 + 断网前逐个自检
options(repos = c(CRAN = "https://mirrors.tuna.tsinghua.edu.cn/CRAN/"))   # 国内清华镜像，不弹窗、下载快
# 若清华镜像慢或报错，可换成中科大镜像：options(repos = c(CRAN = "https://mirrors.ustc.edu.cn/CRAN/"))

pkgs <- c(
  "tidyverse", "DescTools", "psych", "effectsize", "pwr",
  "rstatix", "emmeans", "afex", "pwrss", "Hmisc",
  "readxl", "haven", "polycor", "car", "vartest",
  "lme4", "carData", "ISLR2", "pbkrtest", "multcomp"
)
# 只安装缺失或依赖不全的包（已装好的跳过，省时间）
need <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(need) > 0) install.packages(need)

# 断网前自检：逐个验证包及其底层依赖都能正常加载（比 installed.packages() 更可靠）
still_missing <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(still_missing) == 0) {
  cat("全部", length(pkgs), "个包已就绪，可以放心断网！\n")
} else {
  cat("以下包未装好，请联网重装：", paste(still_missing, collapse = ", "), "\n")
}


# ---- 2 加载 ----
library(tidyverse)   # 含 dplyr、tidyr、ggplot2
library(DescTools)
library(psych)
library(effectsize)
library(pwr)
library(rstatix)
library(emmeans)
library(afex)
library(pwrss)
library(readxl)
library(haven)
library(polycor)     # 14 号文件二列相关用
library(car)         # 15 号文件 Durbin-Watson 残差独立性检验用
# 以下包按需使用，不必默认 library()（避免额外函数名冲突，特别是 Hmisc 会盖住 dplyr::summarize）：
# library(vartest)   # 11 号文件哈特莱方差齐性检验用
# Hmisc / pbkrtest / multcomp 装好即可，供画图和方差分析后台调用
# lme4 / carData / ISLR2 装好即可，用 data("数据集名", package = "包名") 按需载入


# ---- 3 包与函数对照 ----
# tidyverse   %>%  filter  select  mutate  arrange  group_by  summarise  case_when
#             pivot_longer  pivot_wider  bind_rows  left_join  ggplot  geom_*
# DescTools   ZTest（Z检验）  ScheffeTest（雪费检验）  Mode（众数）
#             FisherZ（Fisher Z 变换）  KendallW（肯德尔和谐系数）
# psych       describe（偏度、峰度、标准误）  fisherz（Fisher Z 变换）  corr.test（相关矩阵）
# effectsize  cohens_d  eta_squared  cohens_f  standardize_parameters（标准化回归系数）
# pwr         pwr.t.test  pwr.t2n.test  pwr.anova.test  pwr.r.test  pwr.f2.test
# rstatix     levene_test（莱文检验）
# emmeans     emmeans  eff_size  joint_tests（简单效应、事后检验、两两比较的效应量）
# afex        aov_ez（重复测量/两因素方差分析）  nice  anova
# pwrss       power.f.mixed.anova（重复测量检验力）  power.f.ancova（两因素方差分析检验力）
# Hmisc       mean_cl_normal（09 号文件置信区间误差棒后台调用，装好即可，不用 library）
# readxl      read_excel        haven  read_sav
# polycor     polyserial（二列相关）
# car         durbinWatsonTest（残差独立性 Durbin-Watson 检验）  leveneTest  vif
# vartest     hartley.test（11 号文件哈特莱方差齐性检验）
# pbkrtest / multcomp  afex 与 emmeans 计算自由度/多重比较的后台辅助包（装好即可）
# lme4 / carData / ISLR2  教材与练习常用自带数据包（按题目用 data("数据集名", package = "包名") 载入）


# ---- 4 同名函数冲突 ----
# 同一个函数名在几个包里都有时，后加载的包会盖住先加载的。按上面 2 的顺序加载后，下面这些会变：
# 【查冲突】cohens_d 被 rstatix 盖住
# 写 effectsize::cohens_d()
# 【查冲突】eta_squared 被 rstatix 盖住
# 写 effectsize::eta_squared()
# 【查冲突】omega_squared 被 rstatix 盖住
# 写 effectsize::omega_squared()
# 【查冲突】phi 被 effectsize 盖住
# 课件的 Φ 不用 phi()，手算
# 【查冲突】power.t.test 被 pwrss 盖住
# 统一写 pwr::pwr.t.test()
# 【查冲突】recode 被 car 盖住
# 写 dplyr::recode()
# rstatix 版 cohens_d 输出的是成对比较表、没有置信区间，res$Cohens_d 取不到；effectsize::cohens_d(y ~ g) 要求 g 恰好两个水平
# rstatix 版 eta_squared / omega_squared 没有 95% 置信区间，列名也不一样
# effectsize 的 phi(x, y, adjust, ci, alternative) 和课件的 Φ 不是一回事；课件的 Φ = sqrt(卡方 / 总人数)（见 14 号文件）
# pwrss 版 power.t.test 的参数和 stats 版不同，直接写会算错
# car 版 recode 的语法与 dplyr 版不同，加载 car 后重编码写 dplyr::recode()（见 03 号文件）
# 其余同名函数（select / filter / mutate / group_by / desc、describe、alpha）实测结果一致，照常写
# 报奇怪错时，先查是不是被别的包盖住了：
# conflicts(detail = TRUE)                 # 列出当前所有被盖住的函数
# find("cohens_d")                         # 这个名字现在在哪些包里，排第一个的就是正在用的
# environmentName(environment(cohens_d))   # 它来自哪个包
