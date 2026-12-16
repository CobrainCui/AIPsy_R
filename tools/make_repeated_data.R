# 生成「重复测量」练习数据：宽格式，id + 三个时间点的抑郁得分。纯随机生成，不来自任何真实研究。
set.seed(20261124)
n <- 100
subj <- rnorm(n, 0, 7)                       # 被试自身的稳定差异（使三次测量相关）
bdi1 <- round(32 + subj + rnorm(n, 0, 4))
bdi2 <- round(31 + subj + rnorm(n, 0, 4))
bdi3 <- round(30 + subj + rnorm(n, 0, 4))
write.csv(data.frame(id = 1:n, bdi1, bdi2, bdi3), file.path("..", "data-synthetic", "practice_repeated.csv"), row.names = FALSE)
cat("已生成 practice_repeated.csv\n")
