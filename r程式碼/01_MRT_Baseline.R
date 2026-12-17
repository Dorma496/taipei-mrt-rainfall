# Run this entire script in RStudio. Select the merged daily CSV.
input <- file.choose()
mrt <- read.csv(input, fileEncoding = "UTF-8-BOM")
mrt$date <- as.Date(mrt$date)

expected_dates <- seq(as.Date("2021-01-01"), as.Date("2025-12-31"), by = "day")
stopifnot(
  nrow(mrt) == length(expected_dates),
  !anyNA(mrt),
  !anyDuplicated(mrt$date),
  all(sort(mrt$date) == expected_dates),
  all(mrt$ridership > 0),
  all(mrt$rain_mm >= 0),
  all(mrt$rain_day == as.integer(mrt$rain_mm > 0)),
  all(mrt$holiday %in% 0:1)
)
cat("Data check passed: ", nrow(mrt), " days.\n", sep = "")

baseline <- tapply(mrt$ridership, mrt$rain_day, mean)
means <- with(mrt, tapply(ridership, list(holiday, rain_day), mean))
counts <- with(mrt, table(holiday, rain_day))
summary <- data.frame(
  day_type = c("workday", "holiday"),
  dry_n = as.integer(counts[, "0"]),
  wet_n = as.integer(counts[, "1"]),
  dry_mean = as.numeric(means[, "0"]),
  wet_mean = as.numeric(means[, "1"])
)
summary$wet_minus_dry <- summary$wet_mean - summary$dry_mean

print(summary, row.names = FALSE, digits = 9)
cat("Overall wet minus dry: ", round(baseline["1"] - baseline["0"]), "\n", sep = "")
cat("Holiday gap minus workday gap: ", round(diff(summary$wet_minus_dry)), "\n", sep = "")

output <- file.path(dirname(input), "MRT_Baseline_Summary.csv")
write.csv(summary, output, row.names = FALSE)
cat("Table saved to: ", output, "\n", sep = "")

