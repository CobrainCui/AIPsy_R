# 逐条运行一个 .R 文件里的每条顶层语句，报告哪些报错（用夹具数据，不联网、不读真实文件）
args <- commandArgs(TRUE)
file <- args[1]; fixture <- args[2]
setwd(tempdir())
suppressMessages(source(fixture, encoding = "UTF-8"))
skip <- c("install.packages", "read.csv(\"文件名", "read_excel(", "read_sav(", "setwd(", "View(")

exprs <- parse(file = file, encoding = "UTF-8", keep.source = TRUE)
refs <- attr(exprs, "srcref")
bad <- 0; n <- 0
pdf(NULL)
library <- function(package, ...) {
  p <- as.character(substitute(package))
  if (p == "tidyverse") for (q in c("dplyr", "tidyr", "ggplot2", "readr", "tibble", "stringr", "forcats", "purrr")) suppressMessages(base::library(q, character.only = TRUE))
  else suppressMessages(base::library(p, character.only = TRUE))
}
for (i in seq_along(exprs)) {
  txt <- paste(as.character(refs[[i]]), collapse = "\n")
  if (any(sapply(skip, grepl, txt, fixed = TRUE))) next
  n <- n + 1
  r <- tryCatch({ capture.output(suppressMessages(suppressWarnings({ .vv <- withVisible(eval(exprs[[i]], globalenv())); if (.vv$visible) print(.vv$value) }))); NULL },
                error = function(e) conditionMessage(e))
  if (!is.null(r)) { bad <- bad + 1; cat("✗ 第", refs[[i]][1], "行：", substr(gsub("\n", " ", txt), 1, 90), "\n    ", r, "\n") }
}
cat(sprintf("%s：运行 %d 条语句，报错 %d 条\n", basename(file), n, bad))
quit(status = if (bad) 1 else 0)
