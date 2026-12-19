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
          all(d$RainHours >= 0 & d$RainHours <= 24),
          all(d$RainMM_LowerBound >= 0))


# 2. 迴歸變數與研究期間

rain_levels <- c("NoRain", "Trace", "Light", "Moderate", "Higher")
hour_levels <- c("Short", "Medium", "Long", "VeryLong")

d$DayType <- factor(d$DayType, levels = c("Workday", "Holiday"))
d$RainGroup <- factor(d$RainGroup, levels = rain_levels)
d$MonthFE <- factor(d$YearMonth)
d$WeekdayFE <- factor(d$WeekdayNumber)
d$TempC <- d$TempMeanC - mean(d$TempMeanC)
d$LogRain <- log1p(d$RainMM_LowerBound)

d$DurationGroup <- cut(d$RainHours,
                       breaks = c(0, 3, 6, 12, Inf),
                       right = FALSE, labels = hour_levels)

stopifnot(!anyNA(d))

periods <- list(
  All = d,
  Exclude2020to2022 = d[!d$Year %in% 2020:2022, ],
  CleanFlags = d[d$CoreFlagReview == 0, ]
)

out <- file.path(getwd(), "R_Results", "05_Regression")
dir.create(out, recursive = TRUE, showWarnings = FALSE)


# 3. 月份叢集穩健標準誤

vcov_month <- function(fit, month) {

  X <- model.matrix(fit)
  u <- residuals(fit)

  n <- nrow(X)
  p <- ncol(X)

  stopifnot(n == length(month), fit$rank == p, n > p)

  S <- rowsum(X * as.numeric(u), group = month, reorder = FALSE)

  G <- nrow(S)
  stopifnot(G > 1)

  bread <- chol2inv(chol(crossprod(X)))

  V <- (G / (G - 1)) * ((n - 1) / (n - p)) *
    bread %*% crossprod(S) %*% bread

  dimnames(V) <- list(colnames(X), colnames(X))

  list(V = V, df = G - 1, clusters = G)
}


# 4. 多元迴歸與對比估計

run_model <- function(x, variable, ref, groups, period, extra = "") {

  x <- droplevels(x)

  f <- as.formula(paste(
    "log(Passengers) ~", variable, "* DayType +",
    "MonthFE + WeekdayFE + TempC + I(TempC^2)", extra
  ))

  fit <- lm(f, data = x, na.action = na.fail)
  robust <- vcov_month(fit, x$YearMonth)

  rows <- list()

  for (g in groups) {

    z <- x[rep(1, 4), ]

    z$DayType <- factor(
      c("Workday", "Workday", "Holiday", "Holiday"),
      levels = levels(x$DayType)
    )

    values <- c(ref, g, ref, g)

    z[[variable]] <- if (is.factor(x[[variable]])) {
      factor(values, levels = levels(x[[variable]]))
    } else {
      as.numeric(values)
    }

    M <- model.matrix(
      delete.response(terms(fit)),
      data = z, contrasts.arg = fit$contrasts, xlev = fit$xlevels
    )

    M <- M[, names(coef(fit)), drop = FALSE]

    a <- M[2, ] - M[1, ]
    b <- M[4, ] - M[3, ]

    L <- rbind(Workday = a, Holiday = b, Interaction = b - a)

    for (type in rownames(L)) {

      k <- L[type, ]
      est <- sum(k * coef(fit))
      se <- sqrt(drop(t(k) %*% robust$V %*% k))
      critical <- qt(0.975, df = robust$df)

      rows[[paste(g, type)]] <- data.frame(
        Model = variable, Period = period, Group = g,
        Reference = ref, DayType = type,
        LogRatio = est, RobustSE = se,
        Percent = 100 * expm1(est),
        Lower95 = 100 * expm1(est - critical * se),
        Upper95 = 100 * expm1(est + critical * se),
        PValue = 2 * pt(abs(est / se), df = robust$df, lower.tail = FALSE)
      )
    }
  }

  info <- data.frame(
    Model = variable, Period = period,
    Days = nobs(fit), MonthClusters = robust$clusters,
    Parameters = fit$rank,
    R2 = summary(fit)$r.squared,
    AdjustedR2 = summary(fit)$adj.r.squared
  )

  list(effects = do.call(rbind, rows), info = info, fit = fit)
}


# 5. 降雨、雨量分組與降雨時數模型

models <- list()

for (p in names(periods)) {

  x <- periods[[p]]

  for (v in c("RainGE1", "RainDay")) {
    models[[paste(v, p, sep = "_")]] <- run_model(x, v, 0, 1, p)
  }

  if (p != "CleanFlags") {

    models[[paste("RainGroup", p, sep = "_")]] <-
      run_model(x, "RainGroup", "NoRain", rain_levels[-1], p)

    positive <- x[x$RainMM_LowerBound > 0, ]

    models[[paste("DurationGroup", p, sep = "_")]] <-
      run_model(positive, "DurationGroup", "Short", hour_levels[-1], p,
                extra = "+ LogRain * DayType")
  }
}

effects <- do.call(rbind, lapply(models, function(x) x$effects))
info <- do.call(rbind, lapply(models, function(x) x$info))

rownames(effects) <- NULL
rownames(info) <- NULL

write.csv(effects, file.path(out, "Adjusted_Rain_Effects.csv"),
          row.names = FALSE)
write.csv(info, file.path(out, "Regression_Model_Summary.csv"),
          row.names = FALSE)

print(effects[effects$Model == "RainGE1", ], digits = 5, row.names = FALSE)
print(info, digits = 5, row.names = FALSE)

main_fit <- models[["RainGE1_All"]]$fit
ac <- acf(residuals(main_fit), lag.max = 30, plot = FALSE)

write.csv(data.frame(Lag = as.numeric(ac$lag), ACF = as.numeric(ac$acf)),
          file.path(out, "Regression_Residual_ACF.csv"), row.names = FALSE)


# 6. 圖表外觀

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

pct <- function(x) paste0(round(x, 1), "%")
cap <- paste0("資料來源：臺北捷運公司、中央氣象署、政府辦公日曆\n",
              "控制年月、星期與日型及氣溫；月份叢集穩健95%信賴區間")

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

plot_data <- effects[effects$DayType != "Interaction", ]
plot_data$DayType <- factor(plot_data$DayType,
                             c("Workday", "Holiday"), c("工作日", "假日"))

period_labels <- c("全部九年", "排除2020–2022", "排除待核對旗標")
plot_data$Period <- factor(plot_data$Period, names(periods), period_labels)
pos <- position_dodge(width = 0.5)

base_plot <- function(x, axis, title, subtitle, ylab, caption = cap) {
  ggplot(x, aes(x = .data[[axis]], y = Percent, colour = DayType)) +
    geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
    geom_errorbar(aes(ymin = Lower95, ymax = Upper95),
                  width = 0.15, position = pos, linewidth = 0.8) +
    geom_point(position = pos, size = 3) +
    scale_colour_manual(values = c("工作日" = "navy", "假日" = "skyblue3")) +
    scale_y_continuous(labels = pct) +
    labs(title = title, subtitle = subtitle, x = NULL,
         y = ylab, colour = NULL, caption = caption)
}


# 7. 控制其他變數後的降雨運量差異

binary <- plot_data[plot_data$Model %in% c("RainGE1", "RainDay"), ]
binary$Model <- factor(binary$Model, c("RainGE1", "RainDay"),
                        c("雨量至少1 mm", "雨天含雨跡"))

p1 <- base_plot(
  binary, "Period",
  "控制其他變數後，降雨與捷運運量的關係",
  "雨天組相對參照組的調整後幾何平均運量變化",
  "調整後運量變化",
  caption = paste0(cap, "；雨量至少1 mm的參照組為未滿1 mm；雨天含雨跡的參照組為無雨日")
) + facet_wrap(~ Model, ncol = 1)

print(p1)
save_plot(p1, "01_adjusted_rain_effect.png", height = 8)


# 8. 假日與工作日的降雨交互作用

gap <- effects[effects$DayType == "Interaction" &
                 effects$Model %in% c("RainGE1", "RainDay"), ]

gap$Period <- factor(gap$Period, names(periods), period_labels)
gap$Model <- factor(gap$Model, c("RainGE1", "RainDay"),
                     c("雨量至少1 mm", "雨天含雨跡"))

p2 <- ggplot(gap, aes(Period, Percent, colour = Model)) +
  geom_hline(yintercept = 0, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95, ymax = Upper95),
                position = pos, width = 0.15, linewidth = 0.8) +
  geom_point(position = pos, size = 3) +
  scale_colour_manual(values = c("雨量至少1 mm" = "navy",
                                 "雨天含雨跡" = "skyblue3")) +
  scale_y_continuous(labels = pct) +
  labs(title = "調整後的假日與工作日降雨差異",
       subtitle = "假日雨天運量比除以工作日雨天運量比，再減1",
       x = NULL, y = "運量比的相對差異", colour = NULL,
       caption = paste0(cap, "；雨量至少1 mm的參照組為未滿1 mm；雨天含雨跡的參照組為無雨日"))

print(p2)
save_plot(p2, "02_adjusted_rain_interaction.png")


# 9. 調整後的降雨程度與運量

amount <- plot_data[plot_data$Model == "RainGroup", ]
amount$Group <- factor(amount$Group, rain_levels[-1],
                        c("雨跡", "小雨", "中雨", "較強降雨"))

p3 <- base_plot(
  amount, "Group",
  "控制其他變數後的降雨程度與運量",
  "以相同日型的無雨日為基準",
  "調整後運量變化"
) + facet_wrap(~ Period, ncol = 1)

print(p3)
save_plot(p3, "03_adjusted_rain_amount.png", height = 8)


# 10. 調整後的降雨時數與運量

duration <- plot_data[plot_data$Model == "DurationGroup", ]
duration$Group <- factor(duration$Group, hour_levels[-1],
                          c("3–未滿6小時", "6–未滿12小時", "12–24小時"))

p4 <- base_plot(
  duration, "Group",
  "控制雨量後，降雨時數與捷運運量的關係",
  "限有測得正雨量的日子；以相同日型的未滿3小時組為基準",
  "調整後運量變化",
  caption = paste0(cap, "；另控制日累積雨量及其與日型的交互作用")
) + facet_wrap(~ Period, ncol = 1)

print(p4)
save_plot(p4, "04_adjusted_rain_duration.png", height = 8)


# 11. 儲存執行資訊

capture.output(sessionInfo(), file = file.path(out, "R_sessionInfo.txt"))
cat("輸出位置：", out, "\n")
