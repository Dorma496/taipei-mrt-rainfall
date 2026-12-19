# 1. 讀取資料

library(ggplot2)

setwd("data")
d <- read.csv("MRT_Analysis_Ready_2017_2025.csv",
              fileEncoding = "UTF-8-BOM")
d$Date <- as.Date(d$Date)
d <- d[order(d$Date), ]

expected <- seq(as.Date("2017-01-01"), as.Date("2025-12-31"), by = "day")

stopifnot(nrow(d) == 3287, !anyNA(d),
          all(d$Date == expected), anyDuplicated(d$Date) == 0,
          all(d$Passengers > 0), all(d$RainDay %in% 0:1),
          all(d$RainGE1 %in% 0:1),
          all(d$DayType %in% c("Workday", "Holiday")))

out <- file.path(getwd(), "R_Results", "04_Seasonal")
dir.create(out, recursive = TRUE, showWarnings = FALSE)


# 2. 四季與降雨日數統計

seasons <- c("Spring", "Summer", "Autumn", "Winter")
season_labels <- c("春季", "夏季", "秋季", "冬季")
rain_vars <- c("RainDay", "RainGE1")
rain_labels <- c("雨天含雨跡", "雨量至少1 mm")
day_types <- c("Workday", "Holiday")

stopifnot(all(d$Season %in% seasons))

periods <- list(
  All = d,
  Exclude2020to2022 = d[!d$Year %in% 2020:2022, ]
)

freq <- do.call(rbind, lapply(seasons, function(s) {
  z <- d[d$Season == s, ]
  n <- vapply(rain_vars, function(v) sum(z[[v]] == 1), numeric(1))
  data.frame(Season = s, RainDefinition = rain_vars,
             TotalDays = nrow(z), RainDays = unname(n),
             Percent = 100 * unname(n) / nrow(z))
}))

write.csv(freq, file.path(out, "Seasonal_Rain_Frequency.csv"),
          row.names = FALSE)
print(freq, row.names = FALSE)


# 3. 季節內月份區塊 Bootstrap

B <- 2000
set.seed(123)

analyse <- function(x, period) {

  m <- unique(x[, c("YearMonth", "Year", "Season")])
  m <- m[order(m$YearMonth), ]
  months <- m$YearMonth
  stopifnot(!anyDuplicated(months))

  w <- matrix(0, B, length(months))

  for (j in split(seq_along(months), interaction(m$Year, m$Season))) {
    w[, j] <- t(rmultinom(B, length(j), rep(1, length(j))))
  }

  rows <- list()
  contrasts <- list()

  for (v in rain_vars) {
    for (type in day_types) {

      observed <- list()
      boot <- list()

      for (s in seasons) {

        z <- x[x$Season == s & x$DayType == type, ]

        cell <- function(rain) {

          n <- vapply(months, function(k)
            sum(z$YearMonth == k & z[[v]] == rain), numeric(1))

          a <- vapply(months, function(k)
            sum(z$Passengers[z$YearMonth == k & z[[v]] == rain]),
            numeric(1))

          stopifnot(sum(n) > 0, all(w %*% n > 0))

          list(n = sum(n), mean = sum(a) / sum(n),
               boot = drop(w %*% a) / drop(w %*% n))
        }

        ref <- cell(0)
        wet <- cell(1)

        observed[[s]] <- wet$mean - ref$mean
        boot[[s]] <- wet$boot - ref$boot

        bounds <- unname(quantile(boot[[s]], c(0.025, 0.975)))

        rows[[paste(v, type, s)]] <- data.frame(
          Period = period, RainDefinition = v,
          DayType = type, Season = s,
          ReferenceDays = ref$n, RainDays = wet$n,
          ReferenceMean = ref$mean, RainMean = wet$mean,
          Difference = observed[[s]],
          ChangePercent = 100 * observed[[s]] / ref$mean,
          Lower95 = bounds[1], Upper95 = bounds[2]
        )
      }

      for (s in seasons[-1]) {

        bounds <- unname(quantile(
          boot[[s]] - boot[["Spring"]], c(0.025, 0.975)
        ))

        contrasts[[paste(v, type, s)]] <- data.frame(
          Period = period, RainDefinition = v,
          DayType = type, Season = s,
          Contrast = observed[[s]] - observed[["Spring"]],
          Lower95 = bounds[1], Upper95 = bounds[2]
        )
      }
    }
  }

  list(comparison = do.call(rbind, rows),
       contrast = do.call(rbind, contrasts))
}


# 4. 各季節運量差異

results <- lapply(names(periods), function(p) analyse(periods[[p]], p))

comparison <- do.call(rbind, lapply(results, function(x) x$comparison))
contrasts <- do.call(rbind, lapply(results, function(x) x$contrast))

rownames(comparison) <- NULL
rownames(contrasts) <- NULL

write.csv(comparison, file.path(out, "Seasonal_Rain_Comparison.csv"),
          row.names = FALSE)
write.csv(contrasts, file.path(out, "Seasonal_Rain_Contrast.csv"),
          row.names = FALSE)

print(comparison, digits = 5, row.names = FALSE)
print(contrasts, digits = 5, row.names = FALSE)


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

prepare_plot <- function(x) {
  x$Season <- factor(x$Season, levels = seasons, labels = season_labels)
  x$RainDefinition <- factor(x$RainDefinition,
                              levels = rain_vars, labels = rain_labels)
  x$DayType <- factor(x$DayType, levels = day_types,
                       labels = c("工作日", "假日"))
  x$Period <- factor(x$Period, levels = names(periods),
                      labels = c("全部九年", "排除2020–2022"))
  x
}

comparison_plot <- prepare_plot(comparison)
contrast_plot <- prepare_plot(contrasts)
freq$Season <- factor(freq$Season, levels = seasons, labels = season_labels)
freq$RainDefinition <- factor(freq$RainDefinition,
                              levels = rain_vars, labels = rain_labels)


# 6. 四季的降雨日比例

p1 <- ggplot(freq, aes(Season, Percent, fill = RainDefinition)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", Percent)),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 4.5, colour = "midnightblue") +
  scale_fill_manual(values = c("雨天含雨跡" = "lightskyblue",
                                "雨量至少1 mm" = "steelblue4")) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                      expand = expansion(mult = c(0, 0.1))) +
  labs(title = "臺北四季的降雨日比例",
       subtitle = "2017–2025年；分母為各季節實際觀測天數，兩種降雨定義並非互斥",
       x = NULL, y = "降雨日比例", fill = NULL, caption = cap)

print(p1)
save_plot(p1, "01_seasonal_rain_frequency.png")


# 7. 四季雨天運量差異

pos <- position_dodge(width = 0.5)

p2 <- ggplot(comparison_plot, aes(Season, Difference, colour = DayType)) +
  geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95, ymax = Upper95),
                width = 0.15, position = pos, linewidth = 0.8) +
  geom_point(position = pos, size = 3) +
  facet_grid(RainDefinition ~ Period) +
  scale_colour_manual(values = c("工作日" = "navy", "假日" = "skyblue3")) +
  scale_y_continuous(labels = wan) +
  labs(title = "不同季節的降雨與捷運運量",
       subtitle = "雨天組減相同季節、相同日型的參照組",
       x = NULL, y = "平均日運量差（萬人次）", colour = NULL,
       caption = paste0(cap, "；季節內月份區塊 Bootstrap 95% 信賴區間\n",
                        "雨量至少1 mm組的參照日為雨量未滿1 mm"))

print(p2)
save_plot(p2, "02_seasonal_rain_difference.png", height = 8)


# 8. 各季節與春季的降雨差值比較

g <- contrast_plot[contrast_plot$RainDefinition == "雨量至少1 mm", ]

p3 <- ggplot(g, aes(Season, Contrast, colour = DayType)) +
  geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95, ymax = Upper95),
                width = 0.15, position = pos, linewidth = 0.8) +
  geom_point(position = pos, size = 3) +
  facet_wrap(~ Period, ncol = 1) +
  scale_colour_manual(values = c("工作日" = "navy", "假日" = "skyblue3")) +
  scale_y_continuous(labels = wan) +
  labs(title = "各季節的降雨運量差值是否不同？",
       subtitle = "各季節的雨天差值減春季雨天差值；雨量門檻為1 mm",
       x = NULL, y = "相較春季的差值之差（萬人次）", colour = NULL,
       caption = paste0(cap, "；季節內月份區塊 Bootstrap 95% 信賴區間"))

print(p3)
save_plot(p3, "03_seasonal_contrast.png", height = 8)


# 9. 儲存執行資訊

capture.output(sessionInfo(), file = file.path(out, "R_sessionInfo.txt"))
cat("輸出位置：", out, "\n")
