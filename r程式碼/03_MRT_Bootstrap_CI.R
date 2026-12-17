#03_MRT_Bootstrap_CI.R
input <- file.choose()
mrt <- read.csv(input, fileEncoding = "UTF-8-BOM")
mrt$date <- as.Date(mrt$date)
# 計算兩種日別的雨日差值，再算「放假日差值減辦公日差值」
get_gaps <- function(data) {
  avg <- with(data, tapply(ridership, list(holiday, rain_day), mean))
  
  workday <- avg["0", "1"] - avg["0", "0"]
  holiday <- avg["1", "1"] - avg["1", "0"]
  
  c(
    Workday = workday,
    Holiday = holiday,
    Holiday_minus_Workday = holiday - workday
  )
}

# 確保抽到的每個區塊都依日期連續排列
mrt <- mrt[order(mrt$date), ]
n <- nrow(mrt)
block_size <- 7L
blocks_needed <- ceiling(n / block_size)

set.seed(2025)

boot <- replicate(3000, {
  starts <- sample.int(n - block_size + 1L, blocks_needed, replace = TRUE)
  index <- as.vector(outer(0:(block_size - 1L), starts, "+"))
  get_gaps(mrt[index[seq_len(n)], ])
})

ci <- t(apply(boot, 1, quantile, probs = c(0.025, 0.975)))

result <- data.frame(
  comparison = rownames(ci),
  estimate = round(get_gaps(mrt)),
  lower_95 = round(ci[, 1]),
  upper_95 = round(ci[, 2]),
  row.names = NULL
)

print(result, row.names = FALSE)

output <- file.path(dirname(input), "MRT_Bootstrap_CI.csv")
write.csv(result, output, row.names = FALSE)

