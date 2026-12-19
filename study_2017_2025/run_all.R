# 1. 檢查執行環境
if (!requireNamespace("ggplot2", quietly = TRUE)) stop("請先安裝 ggplot2")
stopifnot(file.exists("data/MRT_Analysis_Ready_2017_2025.csv"))

# 2. 依序執行六份分析
run_script <- function(path) {
  root <- getwd()
  on.exit(setwd(root))
  message(path)
  source(path, local = new.env(parent = globalenv()), encoding = "UTF-8")
}
scripts <- sort(list.files("R", pattern = "^0[1-6]_.*[.]R$", full.names = TRUE))
stopifnot(length(scripts) == 6)
for (path in scripts) run_script(path)
