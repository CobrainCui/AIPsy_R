# ==============================================================
# 01 安装与加载包
# ==============================================================
# 目录
#   1 安装（联网时运行一次）
#   2 加载（需要哪个包就复制哪一行到自己脚本的最前面）
#   3 包与函数对照（搜函数名，看在哪个包里）
#   4 同名函数冲突（谁盖住谁、怎么查）
# 记号：本文件不碰数据，只装包和加载包
# dat / y / x / g / h / id 的含义见 02–15 号文件各自的记号行
# ==============================================================


# ---- 1 安装 ----
# 断网后装不了包，进考场前（还能联网时）先把这一行跑一次
install.packages(c("tidyverse", "DescTools", "psych", "effectsize", "pwr",
                   "rstatix", "emmeans", "afex", "pwrss", "Hmisc", "readxl", "haven",
                   "polycor", "car"))
# 教材/练习里偶尔用到的自带数据包（按题目需要再装，用 data("数据集名", package = "包名") 载入）：lme4、carData、ISLR2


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


# ---- 3 包与函数对照 ----
# tidyverse   %>%  filter  select  mutate  arrange  group_by  summarise  case_when
#             pivot_longer  pivot_wider  bind_rows  left_join  ggplot  geom_*
# DescTools   ZTest（Z检验）  ScheffeTest（雪费检验）  Mode（众数）
#             FisherZ（Fisher Z 变换）  KendallW（肯德尔和谐系数）
# psych       describe（偏度、峰度、标准误）  fisherz（Fisher Z 变换）
# effectsize  cohens_d  eta_squared  cohens_f  standardize_parameters（标准化回归系数）
# pwr         pwr.t.test  pwr.t2n.test  pwr.anova.test  pwr.r.test  pwr.f2.test
# rstatix     levene_test（莱文检验）
# emmeans     emmeans  eff_size（事后检验、两两比较的效应量）
# afex        aov_ez（重复测量方差分析）  nice  anova
# pwrss       power.f.mixed.anova（重复测量检验力）  power.f.ancova（两因素方差分析检验力）
# Hmisc       mean_cl_normal（画图时用，不用 library，装了就行）
# readxl      read_excel        haven  read_sav
# polycor     polyserial（二列相关）
# car         durbinWatsonTest（残差独立性 Durbin-Watson 检验）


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
