# 1. 讀取資料

library(ggplot2)

setwd("data")

file <- "MRT_Analysis_Ready_2017_2025.csv"
d <- read.csv(file, fileEncoding = "UTF-8-BOM")
d$Date <- as.Date(d$Date)

d <- d[order(d$Date), ]
rownames(d) <- NULL

expected <- seq(as.Date("2017-01-01"),
                as.Date("2025-12-31"), by = "day")

stopifnot(
  nrow(d) == 3287,
  !anyNA(d$Date),
  all(d$Date == expected),
  anyDuplicated(d$Date) == 0,
  sum(is.na(d)) == 0,
  all(d$Passengers > 0)
)

d$DayType <- factor(d$DayType,
                    levels = c("Workday", "Holiday"))

d$RainGroup <- factor(d$RainGroup,
                      levels = c("NoRain", "Trace", "Light",
                                 "Moderate", "Higher"))

d$MonthDate <- as.Date(paste0(d$YearMonth, "-01"))

stopifnot(!anyNA(d))

out <- file.path(getwd(), "R_Results", "01_EDA")
dir.create(out, recursive = TRUE, showWarnings = FALSE)


# 2. 敘述統計

describe <- function(x) {
  c(Days = length(x),
    Mean = mean(x),
    SD = sd(x),
    Median = median(x),
    Min = min(x),
    Max = max(x))
}

summary_by <- function(keys) {
  a <- aggregate(d["Passengers"], d[keys], describe)
  values <- as.data.frame(a$Passengers)
  names(values) <- c("Days", "Mean", "SD", "Median", "Min", "Max")
  cbind(a[keys], values)
}

yearly <- summary_by("Year")
monthly <- summary_by("MonthDate")
year_day <- summary_by(c("Year", "DayType"))
rain_day <- summary_by(c("RainGroup", "DayType"))
rain_counts <- summary_by("RainGroup")

write.csv(yearly, file.path(out, "Annual_Descriptive.csv"),
          row.names = FALSE)
write.csv(monthly, file.path(out, "Monthly_Descriptive.csv"),
          row.names = FALSE)
write.csv(year_day, file.path(out, "Annual_DayType_Descriptive.csv"),
          row.names = FALSE)
write.csv(rain_day, file.path(out, "RainGroup_DayType_Descriptive.csv"),
          row.names = FALSE)
write.csv(rain_counts, file.path(out, "RainGroup_Descriptive.csv"),
          row.names = FALSE)

print(yearly)
print(table(d$RainGroup, d$DayType))

cat("平均日運量：", round(mean(d$Passengers)), "人次\n")


# 3. 圖表外觀

font <- if (.Platform$OS.type == "windows") {
  "Microsoft JhengHei"
} else {
  "sans"
}

theme_set(
  theme_minimal(base_size = 14, base_family = font) +
    theme(
      text = element_text(colour = "midnightblue"),
      plot.title = element_text(size = 20, face = "bold",
                                colour = "navy"),
      plot.subtitle = element_text(size = 12, colour = "steelblue4"),
      plot.caption = element_text(size = 10, hjust = 0,
                                  colour = "steelblue4"),
      axis.text = element_text(colour = "midnightblue"),
      panel.grid.major = element_line(colour = "lightblue",
                                      linewidth = 0.3),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = "aliceblue", colour = NA),
      legend.position = "top"
    )
)

cap <- "資料來源：臺北捷運公司、中央氣象署、政府辦公日曆"

count_label <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

wan_label <- function(x) {
  count_label(round(x / 10000))
}

save_plot <- function(p, name) {
  filename <- file.path(out, name)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(filename, p, device = ragg::agg_png,
           width = 11, height = 6, dpi = 300, bg = "aliceblue")
  } else if (capabilities("cairo")) {
    ggsave(filename, p, device = grDevices::png, type = "cairo",
           width = 11, height = 6, dpi = 300, bg = "aliceblue")
  } else {
    if (.Platform$OS.type == "windows") {
      grDevices::windowsFonts(zh = grDevices::windowsFont(font))
      p <- p + theme(text = element_text(family = "zh"))
    }
    ggsave(filename, p, device = "png",
           width = 11, height = 6, dpi = 300, bg = "aliceblue")
  }
}


# 4. 九年月均日運量趨勢

p1 <- ggplot(monthly, aes(x = MonthDate, y = Mean)) +
  annotate("rect",
           xmin = as.Date("2020-01-01"),
           xmax = as.Date("2023-01-01"),
           ymin = -Inf, ymax = Inf,
           fill = "lightblue", alpha = 0.35) +
  geom_line(colour = "steelblue4", linewidth = 1) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = wan_label) +
  labs(
    title = "九年臺北捷運運量趨勢",
    subtitle = "淺藍色區域為2020–2022年分析期間",
    x = "年份", y = "平均日運量（萬人次）",
    caption = cap
  )

print(p1)
save_plot(p1, "01_monthly_ridership_trend.png")


# 5. 工作日與假日年度運量比較

p2 <- ggplot(year_day,
             aes(x = Year, y = Mean, colour = DayType)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(
    values = c(Workday = "navy", Holiday = "skyblue3"),
    breaks = c("Workday", "Holiday"),
    labels = c("工作日", "假日")
  ) +
  scale_x_continuous(breaks = 2017:2025) +
  scale_y_continuous(labels = wan_label) +
  labs(
    title = "工作日與假日的年度運量比較",
    x = "年份", y = "平均日運量（萬人次）",
    colour = NULL, caption = cap
  )

print(p2)
save_plot(p2, "02_annual_workday_holiday.png")


# 6. 五種降雨程度的樣本數

p3 <- ggplot(rain_counts,
             aes(x = RainGroup, y = Days, fill = RainGroup)) +
  geom_col(width = 0.7, colour = "steelblue4") +
  geom_text(aes(label = count_label(Days)),
            vjust = -0.5, size = 4.5, colour = "midnightblue") +
  scale_x_discrete(
    labels = c(NoRain = "無雨", Trace = "雨跡", Light = "小雨",
               Moderate = "中雨", Higher = "較強降雨")
  ) +
  scale_fill_manual(
    values = c(NoRain = "lightblue", Trace = "lightskyblue",
               Light = "skyblue3", Moderate = "steelblue",
               Higher = "navy"),
    guide = "none"
  ) +
  scale_y_continuous(
    labels = count_label,
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "五種降雨程度的觀測日數",
    subtitle = "小雨：0＜雨量＜10 mm；中雨：10–未滿30 mm；較強降雨：≥30 mm",
    x = "研究用降雨分組", y = "日數",
    caption = cap
  )

print(p3)
save_plot(p3, "03_rain_group_counts.png")


# 7. 降雨量分布

positive <- d[d$RainMM_LowerBound > 0, ]

p4 <- ggplot(positive, aes(x = RainMM_LowerBound)) +
  geom_histogram(binwidth = 5, boundary = 0,
                 fill = "skyblue3", colour = "aliceblue") +
  geom_vline(xintercept = c(10, 30),
             linetype = "dashed",
             colour = "navy", linewidth = 0.8) +
  scale_x_continuous(breaks = seq(0, 260, by = 20)) +
  scale_y_continuous(labels = count_label) +
  labs(
    title = "每日降雨量分布",
    subtitle = "虛線表示10 mm及30 mm分組門檻；不包含無雨與雨跡",
    x = "每日累積雨量（mm）", y = "日數",
    caption = cap
  )

print(p4)
save_plot(p4, "04_positive_rainfall_histogram.png")


# 8. 儲存執行資訊

capture.output(sessionInfo(),
               file = file.path(out, "R_sessionInfo.txt"))
cat("輸出位置：", out, "\n")
