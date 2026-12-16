#!/bin/bash
# 单个文件试跑：RF=文件名 FX=夹具名 bash tests/go.sh [显示末尾行数]
cd "$(dirname "$0")"
export R_LIBS_USER="$HOME/AppData/Local/R/win-library/4.5"
"C:/Program Files/R/R-4.5.3/bin/Rscript.exe" --vanilla -e 'commandArgs <- function(trailingOnly=FALSE) c(file.path(getwd(), "../src", Sys.getenv("RF")), file.path(getwd(), "fixtures", Sys.getenv("FX"))); source("run_file.R", encoding="UTF-8")' 2>&1 | grep -v "invalid UTF\|^Warning" | tail -${1:-40}
