# 05_MRT_Adjusted_Analysis.R
# 選擇 Taipei_MRT_Daily_2021_2025.csv

input <- file.choose()
mrt <- read.csv(input, fileEncoding = "UTF-8-BOM")
mrt$date <- as.Date(mrt$date)
mrt <- mrt[order(mrt$date), ]

expected_dates <- seq(
  as.Date("2021-01-01"), as.Date("2025-12-31"), by = "day"
)

stopifnot(
  nrow(mrt) == 1826,
  !anyNA(mrt[, c("date", "ridership", "rain_mm", "holiday")]),
  !anyDuplicated(mrt$date),
  all(mrt$date == expected_dates),
  all(mrt$ridership > 0),
  all(mrt$rain_mm >= 0),
  all(mrt$holiday %in% c(0, 1))
)

# 年月固定效果：2021-01、2021-02 等各自為一組
mrt$year_month <- factor(format(mrt$date, "%Y-%m"))

# 星期固定效果：1 為星期一，7 為星期日
mrt$weekday <- factor(format(mrt$date, "%u"), levels = as.character(1:7))

# Newey–West 共變異數矩陣，使用 Bartlett 權重
newey_west <- function(model, lag = 7L) {
  x <- model.matrix(model)
  score <- x * as.numeric(residuals(model))
  n <- nrow(x)
  
  meat <- crossprod(score)
  
  for (k in seq_len(min(lag, n - 1L))) {
    current <- score[(k + 1L):n, , drop = FALSE]
    previous <- score[seq_len(n - k), , drop = FALSE]
    cross_lag <- crossprod(current, previous)
    
    weight <- 1 - k / (lag + 1L)
    meat <- meat + weight * (cross_lag + t(cross_lag))
  }
  
  bread <- solve(crossprod(x))
  bread %*% meat %*% bread
}

analyze <- function(data, scenario) {
  model <- lm(
    ridership ~ wet * holiday + year_month + weekday,
    data = data
  )
  
  beta <- coef(model)
  stopifnot(!anyNA(beta))
  
  variance <- newey_west(model, lag = 7L)
  
  contrasts <- matrix(
    0, nrow = 3, ncol = length(beta),
    dimnames = list(
      c("Workday", "Holiday", "Holiday_minus_Workday"),
      names(beta)
    )
  )
  
  # 辦公日的有雨減無雨
  contrasts["Workday", "wet"] <- 1
  
  # 放假日的有雨減無雨
  contrasts["Holiday", c("wet", "wet:holiday")] <- 1
  
  # 放假日雨日差值減辦公日雨日差值
  contrasts["Holiday_minus_Workday", "wet:holiday"] <- 1
  
  estimate <- as.vector(contrasts %*% beta)
  se <- sqrt(diag(contrasts %*% variance %*% t(contrasts)))
  margin <- qnorm(0.975) * se
  
  data.frame(
    scenario = scenario,
    days = nobs(model),
    comparison = rownames(contrasts),
    estimate = round(estimate),
    lower_95 = round(estimate - margin),
    upper_95 = round(estimate + margin),
    row.names = NULL
  )
}

main <- transform(mrt, wet = as.integer(rain_mm > 0))
recent <- subset(main, date >= as.Date("2023-01-01"))
rain_1mm <- transform(mrt, wet = as.integer(rain_mm >= 1))

result <- rbind(
  analyze(main, "2021-2025, rain > 0 mm"),
  analyze(recent, "2023-2025, rain > 0 mm"),
  analyze(rain_1mm, "2021-2025, rain >= 1 mm")
)

print(result, row.names = FALSE)

output <- file.path(dirname(input), "MRT_Adjusted_Results.csv")
write.csv(result, output, row.names = FALSE)
cat("Table saved to:", output, "\n")