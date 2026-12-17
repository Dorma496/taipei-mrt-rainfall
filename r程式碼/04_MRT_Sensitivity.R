#04_MRT_Sensitivity.R
input <- file.choose()
mrt <- read.csv(input, fileEncoding = "UTF-8-BOM")
mrt$date <- as.Date(mrt$date)
mrt <- mrt[order(mrt$date), ]

# 放假日的「有雨減無雨」，再減掉辦公日的「有雨減無雨」
gap_difference <- function(data) {
  avg <- with(data, tapply(ridership, list(holiday, rain_day), mean))
  workday_gap <- avg["0", "1"] - avg["0", "0"]
  holiday_gap <- avg["1", "1"] - avg["1", "0"]
  holiday_gap - workday_gap
}

# 沿用第三步的設定，每次抽取連續 7 天，重複 3,000 次
analyze <- function(data, scenario) {
  n <- nrow(data)
  block_size <- 7L
  blocks_needed <- ceiling(n / block_size)
  set.seed(2025)
  
  boot <- replicate(3000, {
    starts <- sample.int(n - block_size + 1L, blocks_needed, replace = TRUE)
    index <- as.vector(outer(0:(block_size - 1L), starts, "+"))
    gap_difference(data[index[seq_len(n)], ])
  })
  
  ci <- quantile(boot, c(0.025, 0.975), names = FALSE)
  data.frame(
    scenario = scenario,
    days = n,
    estimate = round(gap_difference(data)),
    lower_95 = round(ci[1]),
    upper_95 = round(ci[2])
  )
}

recent <- subset(mrt, date >= as.Date("2023-01-01"))
rain_1mm <- transform(mrt, rain_day = as.integer(rain_mm >= 1))

result <- rbind(
  analyze(mrt, "2021-2025, rain > 0 mm"),
  analyze(recent, "2023-2025, rain > 0 mm"),
  analyze(rain_1mm, "2021-2025, rain >= 1 mm")
)

print(result, row.names = FALSE)
write.csv(
  result,
  file.path(dirname(input), "MRT_Sensitivity.csv"),
  row.names = FALSE
)

