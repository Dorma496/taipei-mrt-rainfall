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
          all(d$RainHours >= 0 & d$RainHours <= 24),
          all(d$RainMM_LowerBound >= 0))

out <- file.path(getwd(), "R_Results", "03_Rain_Amount_Duration")
dir.create(out, recursive = TRUE, showWarnings = FALSE)


# 2. 降雨程度與降雨時數分組

rain_levels <- c("NoRain", "Trace", "Light", "Moderate", "Higher")
hour_levels <- c("Short", "Medium", "Long", "VeryLong")

stopifnot(all(d$RainGroup %in% rain_levels),
          all(d$DayType %in% c("Workday", "Holiday")))

d$DurationGroup <- as.character(cut(
  d$RainHours, breaks = c(0, 3, 6, 12, Inf),
  right = FALSE, labels = hour_levels
))

d$DurationGroup[d$RainMM_LowerBound == 0] <- "NotMeasured"

stopifnot(!anyNA(d$DurationGroup))

positive <- d[d$RainMM_LowerBound > 0, ]

cat("有測得正雨量的天數：", nrow(positive), "\n")
cat("正雨量但記錄降雨時數為0的天數：",
    sum(positive$RainHours == 0), "\n")

periods <- list(
  All = d,
  Exclude2020to2022 = d[!d$Year %in% 2020:2022, ]
)


# 3. 月份區塊 Bootstrap

B <- 2000
set.seed(123)

analyse_groups <- function(x, variable, groups, period) {

  months <- sort(unique(x$YearMonth))
  w <- matrix(0, B, length(months))

  for (j in split(seq_along(months), substr(months, 1, 4))) {
    w[, j] <- t(rmultinom(B, length(j), rep(1, length(j))))
  }

  rows <- list()

  for (type in c("Workday", "Holiday")) {

    z <- x[x$DayType == type, ]

    cell <- function(g) {

      n <- vapply(months, function(m)
        sum(z$YearMonth == m & z[[variable]] == g), numeric(1))

      s <- vapply(months, function(m)
        sum(z$Passengers[z$YearMonth == m & z[[variable]] == g]),
        numeric(1))

      stopifnot(sum(n) > 0, all(w %*% n > 0))

      list(n = sum(n), mean = sum(s) / sum(n),
           boot = drop(w %*% s) / drop(w %*% n))
    }

    ref <- cell(groups[1])

    for (g in groups) {

      a <- cell(g)
      bounds <- quantile(a$boot - ref$boot, c(0.025, 0.975))

      rows[[paste(type, g)]] <- data.frame(
        Period = period, DayType = type, Group = g,
        Days = a$n, Mean = a$mean,
        Reference = groups[1], ReferenceMean = ref$mean,
        Difference = a$mean - ref$mean,
        ChangePercent = 100 * (a$mean - ref$mean) / ref$mean,
        Lower95 = unname(bounds[1]), Upper95 = unname(bounds[2])
      )
    }
  }

  do.call(rbind, rows)
}


# 4. 降雨程度與持續時數分析

amount <- do.call(rbind, lapply(names(periods), function(p)
  analyse_groups(periods[[p]], "RainGroup", rain_levels, p)))

duration <- do.call(rbind, lapply(names(periods), function(p)
  analyse_groups(periods[[p]], "DurationGroup", hour_levels, p)))

rownames(amount) <- NULL
rownames(duration) <- NULL

association <- as.data.frame(table(
  RainGroup = factor(positive$RainGroup, levels = rain_levels[3:5]),
  DurationGroup = factor(positive$DurationGroup, levels = hour_levels)
))

names(association)[3] <- "Days"

association$Percent <- 100 * association$Days /
  ave(association$Days, association$RainGroup, FUN = sum)

rho <- cor(positive$RainMM_LowerBound,
           positive$RainHours, method = "spearman")

write.csv(amount, file.path(out, "Rain_Amount_Comparison.csv"),
          row.names = FALSE)

write.csv(duration, file.path(out, "Rain_Duration_Comparison.csv"),
          row.names = FALSE)

write.csv(association, file.path(out, "Rain_Amount_Duration_Table.csv"),
          row.names = FALSE)

write.csv(data.frame(Days = nrow(positive), Spearman = rho,
                     ZeroRecordedHours = sum(positive$RainHours == 0)),
          file.path(out, "Rain_Amount_Duration_Correlation.csv"),
          row.names = FALSE)

print(amount, digits = 5, row.names = FALSE)
print(duration, digits = 5, row.names = FALSE)
cat("雨量與時數 Spearman 相關係數：", round(rho, 3), "\n")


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

rain_labels <- c("無雨", "雨跡", "小雨", "中雨", "較強降雨")
hour_labels <- c("未滿3小時", "3–未滿6小時", "6–未滿12小時", "12–24小時")

prepare_plot <- function(x, groups, labels) {
  x$Group <- factor(x$Group, levels = groups, labels = labels)
  x$DayType <- factor(x$DayType, c("Workday", "Holiday"), c("工作日", "假日"))
  x$Period <- factor(x$Period, levels = names(periods),
                      labels = c("全部九年", "排除2020–2022"))
  x
}

amount_plot <- prepare_plot(amount, rain_levels, rain_labels)
duration_plot <- prepare_plot(duration, hour_levels, hour_labels)


# 6. 降雨程度與捷運運量

pos <- position_dodge(width = 0.5)

p1 <- ggplot(amount_plot, aes(Group, Difference, colour = DayType)) +
  geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95, ymax = Upper95),
                position = pos, width = 0.15, linewidth = 0.8) +
  geom_point(position = pos, size = 3) +
  facet_wrap(~ Period, ncol = 1) +
  scale_colour_manual(values = c("工作日" = "navy", "假日" = "skyblue3")) +
  scale_y_continuous(labels = wan) +
  labs(
    title = "不同降雨程度的捷運日運量差異",
    subtitle = "以同一期間、相同日型的無雨日為基準",
    x = NULL, y = "平均日運量差（萬人次）", colour = NULL,
    caption = paste0(cap, "；95% 月份區塊 Bootstrap 信賴區間\n",
                     "小雨：正雨量未滿10 mm；中雨：10至未滿30 mm；較強降雨：30 mm以上")
  )

print(p1)
save_plot(p1, "01_rain_amount_difference.png", height = 8)


# 7. 降雨持續時間與捷運運量

p2 <- ggplot(duration_plot, aes(Group, Difference, colour = DayType)) +
  geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95, ymax = Upper95),
                position = pos, width = 0.15, linewidth = 0.8) +
  geom_point(position = pos, size = 3) +
  facet_wrap(~ Period, ncol = 1) +
  scale_colour_manual(values = c("工作日" = "navy", "假日" = "skyblue3")) +
  scale_y_continuous(labels = wan) +
  labs(
    title = "雨下得越久，捷運運量越少嗎？",
    subtitle = "限有測得正雨量的日子；以同一期間、相同日型的未滿3小時組為基準",
    x = "記錄降雨時數", y = "平均日運量差（萬人次）", colour = NULL,
    caption = paste0(cap, "；95% 月份區塊 Bootstrap 信賴區間")
  )

print(p2)
save_plot(p2, "02_rain_duration_difference.png", height = 8)


# 8. 降雨量與持續時間的關係

association$RainGroup <- factor(
  association$RainGroup, levels = rain_levels[3:5], labels = rain_labels[3:5]
)

association$DurationGroup <- factor(
  association$DurationGroup, levels = hour_levels, labels = hour_labels
)

association$Label <- sprintf("%.1f%%\n(%d天)", association$Percent, association$Days)

p3 <- ggplot(association, aes(DurationGroup, RainGroup, fill = Percent)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = Label), colour = "midnightblue", size = 5) +
  scale_fill_gradient(low = "aliceblue", high = "steelblue4",
                      limits = c(0, 100), name = "比例（%）") +
  labs(
    title = "降雨程度與降雨時數的關係",
    subtitle = paste0("各降雨程度內的時數分布；Spearman 相關係數 = ", round(rho, 3)),
    x = "記錄降雨時數", y = "降雨程度", caption = cap
  )

print(p3)
save_plot(p3, "03_rain_amount_duration_heatmap.png")


# 9. 儲存執行資訊

capture.output(sessionInfo(), file = file.path(out, "R_sessionInfo.txt"))
cat("輸出位置：", out, "\n")
