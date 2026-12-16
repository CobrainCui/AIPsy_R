set.seed(13)
cnt <- c(12,13,10,15,14,11,10,15)          # 男1-4药、女1-4药 各格人数（和课件案例同样的不平衡人数）
cells <- expand.grid(g = c(0, 1), h = 1:4)
cells <- cells[order(cells$h, cells$g), ]
dat <- do.call(rbind, lapply(seq_len(8), function(i) data.frame(g = cells$g[i], h = cells$h[i], n = cnt[c(1,2,3,4,5,6,7,8)[i]])))
mu <- c(37, 46, 31, 38, 34, 37, 29, 25)
dat <- data.frame(g = rep(dat$g, dat$n), h = rep(dat$h, dat$n), y = round(rnorm(sum(dat$n), rep(mu, dat$n), 6), 1))
