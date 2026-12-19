# 1. 讀取資料

library(ggplot2)

setwd("data")
d <- read.csv("MRT_Analysis_Ready_2017_2025.csv",
              fileEncoding = "UTF-8-BOM")
d$Date <- as.Date(d$Date)
d <- d[order(d$Date), ]

expected <- seq(as.Date("2017-01-01"), as.Date("2025-12-31"), by = "day")
stopifnot(nrow(d) == 3287, !anyNA(d), all(d$Date == expected),
          anyDuplicated(d$Date) == 0, all(d$Passengers > 0),
          all(d$RainDay %in% 0:1), all(d$RainGE1 %in% 0:1),
          all(d$DayType %in% c("Workday", "Holiday")))

out <- file.path(getwd(), "R_Results", "02_Rain_Day")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# 2. 研究期間與降雨定義

periods <- list(
  All = d,
  "2017-2019" = d[d$Year <= 2019, ],
  "2020-2022" = d[d$Year %in% 2020:2022, ],
  "2023-2025" = d[d$Year >= 2023, ],
  Exclude2020to2022 = d[d$Year < 2020 | d$Year > 2022, ]
)

rain_vars <- c("RainDay", "RainGE1")
day_types <- c("AllDays", "Workday", "Holiday")
B <- 2000
set.seed(123)

# 3. 月份區塊 Bootstrap

ci <- function(x) {
  unname(quantile(x, c(0.025, 0.975)))
}

analyse <- function(x, period, rain_var) {
  months <- sort(unique(x$YearMonth))
  w <- matrix(0, nrow = B, ncol = length(months))

  for (j in split(seq_along(months), substr(months, 1, 4))) {
    w[, j] <- t(rmultinom(B, length(j), rep(1, length(j))))
  }

  cell <- function(z, rain) {
    n <- vapply(months, function(m)
      sum(z$YearMonth == m & z[[rain_var]] == rain), numeric(1))
    s <- vapply(months, function(m)
      sum(z$Passengers[z$YearMonth == m & z[[rain_var]] == rain]), numeric(1))
    stopifnot(sum(n) > 0, all(w %*% n > 0))
    list(n = sum(n), mean = sum(s) / sum(n),
         boot = drop(w %*% s) / drop(w %*% n))
  }

  rows <- list()
  diffs <- list()

  for (type in day_types) {
    z <- if (type == "AllDays") x else x[x$DayType == type, ]
    a <- cell(z, 0)
    b <- cell(z, 1)
    change <- b$mean - a$mean
    diffs[[type]] <- b$boot - a$boot
    bounds <- ci(diffs[[type]])

    rows[[type]] <- data.frame(
      Period = period, RainDefinition = rain_var, DayType = type,
      ReferenceDays = a$n, RainDays = b$n,
      ReferenceMean = a$mean, RainMean = b$mean,
      Difference = change, ChangePercent = 100 * change / a$mean,
      Lower95 = bounds[1], Upper95 = bounds[2]
    )
  }

  result <- do.call(rbind, rows)
  gap <- rows[["Holiday"]]$Difference - rows[["Workday"]]$Difference
  bounds <- ci(diffs[["Holiday"]] - diffs[["Workday"]])

  list(comparison = result, gap = data.frame(
    Period = period, RainDefinition = rain_var,
    HolidayMinusWorkday = gap,
    Lower95 = bounds[1], Upper95 = bounds[2]
  ))
}

# 4. 降雨與捷運日運量比較

results <- list()

for (period in names(periods)) {
  for (rain_var in rain_vars) {
    results[[paste(period, rain_var)]] <-
      analyse(periods[[period]], period, rain_var)
  }
}

comparison <- do.call(rbind, lapply(results, function(x) x$comparison))
gap <- do.call(rbind, lapply(results, function(x) x$gap))
rownames(comparison) <- NULL
rownames(gap) <- NULL

write.csv(comparison, file.path(out, "Rain_Day_Comparison.csv"), row.names = FALSE)
write.csv(gap, file.path(out, "Holiday_Workday_Rain_Gap.csv"), row.names = FALSE)

print(comparison[comparison$Period == "All", ], digits = 4, row.names = FALSE)
print(gap, digits = 4, row.names = FALSE)

# 5. 圖表外觀

font <- if (.Platform$OS.type == "windows") "Microsoft JhengHei" else "sans"

theme_set(
  theme_minimal(base_size = 14, base_family = font) +
    theme(
      text = element_text(colour = "midnightblue"),
      plot.title = element_text(size = 20, face = "bold", colour = "navy"),
      plot.subtitle = element_text(size = 12, colour = "steelblue4"),
      plot.caption = element_text(size = 10, hjust = 0, colour = "steelblue4"),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.background = element_rect(fill = "aliceblue", colour = NA),
      legend.position = "top",
      strip.text = element_text(face = "bold")
    )
)

wan <- function(x) format(round(x / 10000, 1), trim = TRUE)
cap <- "資料來源：臺北捷運公司、中央氣象署、政府辦公日曆"

save_plot <- function(p, name, height = 6) {
  filename <- file.path(out, name)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(filename, p, device = ragg::agg_png,
           width = 11, height = height, dpi = 300, bg = "aliceblue")
  } else if (capabilities("cairo")) {
    ggsave(filename, p, device = grDevices::png, type = "cairo",
           width = 11, height = height, dpi = 300, bg = "aliceblue")
  } else {
    if (.Platform$OS.type == "windows") {
      grDevices::windowsFonts(zh = grDevices::windowsFont(font))
      p <- p + theme(text = element_text(family = "zh"))
    }
    ggsave(filename, p, device = "png",
           width = 11, height = height, dpi = 300, bg = "aliceblue")
  }
}

period_labels <- c("全部九年", "2017–2019", "2020–2022",
                   "2023–2025", "排除2020–2022")
rain_labels <- c("雨天含雨跡", "雨量至少1 mm")

plot_data <- comparison[comparison$DayType != "AllDays", ]
plot_data$DayType <- factor(plot_data$DayType,
                             levels = c("Workday", "Holiday"),
                             labels = c("工作日", "假日"))
plot_data$Period <- factor(plot_data$Period, levels = names(periods),
                            labels = period_labels)
plot_data$RainDefinition <- factor(plot_data$RainDefinition,
                                    levels = rain_vars, labels = rain_labels)

# 6. 雨天與無雨天平均日運量

a <- comparison[comparison$Period == "All" &
                comparison$RainDefinition == "RainDay" &
                comparison$DayType != "AllDays", ]

bars <- rbind(
  data.frame(DayType = a$DayType, Weather = "無雨", Mean = a$ReferenceMean),
  data.frame(DayType = a$DayType, Weather = "雨天", Mean = a$RainMean)
)
bars$DayType <- factor(bars$DayType, c("Workday", "Holiday"),
                       c("工作日", "假日"))
bars$Weather <- factor(bars$Weather, c("無雨", "雨天"))

p1 <- ggplot(bars, aes(DayType, Mean, fill = Weather)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = wan(Mean)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, colour = "midnightblue", size = 5) +
  scale_fill_manual(values = c("無雨" = "lightskyblue", "雨天" = "steelblue4")) +
  scale_y_continuous(labels = wan, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "雨天與無雨天的平均捷運日運量",
       subtitle = "2017–2025年；雨天包含雨跡",
       x = NULL, y = "平均日運量（萬人次）", fill = NULL, caption = cap)

print(p1)
save_plot(p1, "01_rain_vs_dry_mean.png")

# 7. 不同時段及降雨門檻的運量差異

pos <- position_dodge(width = 0.5)

p2 <- ggplot(plot_data,
             aes(Period, Difference, colour = DayType, group = DayType)) +
  geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95, ymax = Upper95), width = 0.15,
                position = pos, linewidth = 0.8) +
  geom_point(position = pos, size = 3) +
  facet_wrap(~ RainDefinition, ncol = 1) +
  scale_colour_manual(values = c("工作日" = "navy", "假日" = "skyblue3")) +
  scale_y_continuous(labels = wan) +
  labs(title = "不同研究時段的降雨運量差異",
       subtitle = "雨天組減參照組；區間為年度內月份區塊 Bootstrap 95% 信賴區間",
       x = NULL, y = "平均日運量差（萬人次）", colour = NULL,
       caption = paste0(cap, "；第二種定義的參照組為雨量未滿1 mm"))

print(p2)
save_plot(p2, "02_rain_difference_by_period.png", height = 8)

# 8. 假日與工作日的降雨差異

gap$Period <- factor(gap$Period, levels = names(periods), labels = period_labels)
gap$RainDefinition <- factor(gap$RainDefinition,
                             levels = rain_vars, labels = rain_labels)

p3 <- ggplot(gap, aes(Period, HolidayMinusWorkday)) +
  geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95, ymax = Upper95),
                width = 0.15, colour = "steelblue4", linewidth = 0.8) +
  geom_point(colour = "navy", size = 3) +
  facet_wrap(~ RainDefinition, ncol = 1) +
  scale_y_continuous(labels = wan) +
  labs(title = "假日的雨天運量降幅是否較大？",
       subtitle = "假日雨天差值減工作日雨天差值；負值代表假日降幅較大",
       x = NULL, y = "兩種日型的差值之差（萬人次）",
       caption = paste0(cap, "；月份區塊 Bootstrap 95% 信賴區間"))

print(p3)
save_plot(p3, "03_holiday_workday_rain_gap.png", height = 8)

# 9. 儲存執行資訊

capture.output(sessionInfo(), file = file.path(out, "R_sessionInfo.txt"))
cat("輸出位置：", out, "\n")
