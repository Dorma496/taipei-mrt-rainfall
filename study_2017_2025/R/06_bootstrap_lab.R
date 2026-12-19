# 1. 讀取及檢查資料

library(ggplot2)

data_dir <- "data"

d <- read.csv(file.path(data_dir, "MRT_Analysis_Ready_2017_2025.csv"),
              fileEncoding = "UTF-8-BOM")
d$Date <- as.Date(d$Date)
d <- d[order(d$Date), ]

expected <- seq(as.Date("2017-01-01"), as.Date("2025-12-31"), by = "day")
stopifnot(nrow(d) == 3287, !anyNA(d), all(d$Date == expected),
          anyDuplicated(d$Date) == 0, all(d$Passengers > 0),
          all(d$RainDay %in% 0:1), all(d$RainGE1 %in% 0:1),
          all(d$DayType %in% c("Workday", "Holiday")))

out <- file.path(data_dir, "R_Results", "06_Bootstrap_Lab")
dir.create(out, recursive = TRUE, showWarnings = FALSE)


# 2. 建立月份區塊統計資料

months <- sort(unique(d$YearMonth))
types <- c("Workday", "Holiday")
rain_vars <- c("RainDay", "RainGE1")

rows <- list()

for (m in months) {
  for (type in types) {
    for (v in rain_vars) {
      z <- d[d$YearMonth == m & d$DayType == type, ]
      ref <- z[z[[v]] == 0, ]
      wet <- z[z[[v]] == 1, ]
      rows[[paste(m, type, v)]] <- data.frame(
        YearMonth = m, DayType = type, RainDefinition = v,
        ReferenceDays = nrow(ref), ReferenceTotal = sum(ref$Passengers),
        RainDays = nrow(wet), RainTotal = sum(wet$Passengers)
      )
    }
  }
}

blocks <- do.call(rbind, rows)
rownames(blocks) <- NULL

stopifnot(length(months) == 108, nrow(blocks) == 432,
          sum(blocks$ReferenceDays + blocks$RainDays) == 6574,
          sum(blocks$ReferenceTotal + blocks$RainTotal) == 2 * sum(d$Passengers))

write.csv(blocks, file.path(out, "Bootstrap_Monthly_Blocks.csv"), row.names = FALSE)


# 3. 原始差值核對

periods <- list(All = 2017:2025, "2017-2019" = 2017:2019,
                "2020-2022" = 2020:2022, "2023-2025" = 2023:2025,
                Exclude2020to2022 = c(2017:2019, 2023:2025))

select_blocks <- function(period, type, rain_var) {
  z <- blocks[as.integer(substr(blocks$YearMonth, 1, 4)) %in% periods[[period]] &
                blocks$RainDefinition == rain_var, ]
  if (type != "AllDays") z <- z[z$DayType == type, ]
  aggregate(z[, c("ReferenceDays", "ReferenceTotal", "RainDays", "RainTotal")],
            list(YearMonth = z$YearMonth), sum)
}

observed <- function(z) {
  ref <- sum(z$ReferenceTotal) / sum(z$ReferenceDays)
  wet <- sum(z$RainTotal) / sum(z$RainDays)
  c(ReferenceDays = sum(z$ReferenceDays), RainDays = sum(z$RainDays),
    ReferenceMean = ref, RainMean = wet, Difference = wet - ref)
}

check <- list()
for (p in names(periods)) {
  for (type in c("AllDays", types)) {
    for (v in rain_vars) {
      check[[paste(p, type, v)]] <- data.frame(
        Period = p, DayType = type, RainDefinition = v,
        as.list(observed(select_blocks(p, type, v)))
      )
    }
  }
}

check <- do.call(rbind, check)
rownames(check) <- NULL
write.csv(check, file.path(out, "Bootstrap_Observed_Check.csv"), row.names = FALSE)

r02 <- file.path(data_dir, "R_Results", "02_Rain_Day", "Rain_Day_Comparison.csv")
if (file.exists(r02)) {
  old <- read.csv(r02)
  q <- merge(check, old, by = c("Period", "DayType", "RainDefinition"))
  stopifnot(nrow(q) == 30,
            all(q$ReferenceDays.x == q$ReferenceDays.y),
            all(q$RainDays.x == q$RainDays.y),
            max(abs(q$Difference.x - q$Difference.y)) < 0.01)
  cat("30種設定的原始差值與 R 02 核對通過\n")
}


# 4. 隨機重抽樣示範

period <- "All"
type <- "Holiday"
rain_var <- "RainGE1"
B <- 100000
seed <- 123
set.seed(seed)

z <- select_blocks(period, type, rain_var)
w <- matrix(0, nrow = B, ncol = nrow(z))

for (j in split(seq_len(nrow(z)), substr(z$YearMonth, 1, 4))) {
  w[, j] <- t(rmultinom(B, length(j), rep(1, length(j))))
}

stopifnot(all(w %*% z$ReferenceDays > 0),
          all(w %*% z$RainDays > 0))

boot <- drop(w %*% z$RainTotal) / drop(w %*% z$RainDays) -
  drop(w %*% z$ReferenceTotal) / drop(w %*% z$ReferenceDays)

point <- unname(observed(z)["Difference"])
bounds <- unname(quantile(boot, c(0.025, 0.975)))

draws <- data.frame(Replicate = seq_len(B), Difference = boot)

summary <- data.frame(
  Period = period, DayType = type, RainDefinition = rain_var,
  Seed = seed, Replicates = B, Observed = point,
  BootstrapMean = mean(boot), Lower95 = bounds[1], Upper95 = bounds[2]
)

write.csv(draws, file.path(out, "Bootstrap_Demo_Distribution.csv"), row.names = FALSE)
write.csv(summary, file.path(out, "Bootstrap_Demo_Summary.csv"), row.names = FALSE)

print(summary, row.names = FALSE)


# 5. Bootstrap 抽樣分布

font <- if (.Platform$OS.type == "windows") "Microsoft JhengHei" else "sans"

p <- ggplot(draws, aes(Difference / 10000)) +
  geom_histogram(bins = 35, fill = "steelblue", colour = "aliceblue") +
  geom_vline(xintercept = point / 10000, colour = "navy", linewidth = 1) +
  geom_vline(xintercept = bounds / 10000, colour = "gray35",
             linetype = "dashed", linewidth = 0.9) +
  geom_vline(xintercept = 0, colour = "gray60", linetype = "dotted") +
  labs(
    title = "Bootstrap 隨機重抽樣的運量差值分布",
    subtitle = "全部九年・假日・日雨量至少1 mm；年度內月份區塊重抽樣100,000次",
    x = "雨天組減參照組（萬人次）", y = "重抽樣次數",
    caption = "深藍實線為原始差值；灰色虛線為95%信賴區間端點"
  ) +
  theme_minimal(base_size = 14, base_family = font) +
  theme(plot.title = element_text(colour = "navy", face = "bold", size = 20),
        plot.background = element_rect(fill = "aliceblue", colour = NA),
        panel.grid.minor = element_blank())

print(p)

if (requireNamespace("ragg", quietly = TRUE)) {
  ggsave(file.path(out, "01_bootstrap_distribution.png"), p,
         device = ragg::agg_png, width = 11, height = 6, dpi = 300, bg = "aliceblue")
} else if (capabilities("cairo")) {
  ggsave(file.path(out, "01_bootstrap_distribution.png"), p,
         device = grDevices::png, type = "cairo", width = 11, height = 6,
         dpi = 300, bg = "aliceblue")
} else {
  if (.Platform$OS.type == "windows") {
    grDevices::windowsFonts(zh = grDevices::windowsFont(font))
    p <- p + theme(text = element_text(family = "zh"))
  }
  ggsave(file.path(out, "01_bootstrap_distribution.png"), p,
         width = 11, height = 6, dpi = 300, bg = "aliceblue")
}

# 6. 比較不同重抽樣次數

convergence <- do.call(rbind, lapply(c(100, 500, 2000, 5000, 10000, 50000, 100000), function(n) {
  b <- boot[seq_len(n)]
  ci <- unname(quantile(b, c(0.025, 0.975)))
  data.frame(Replicates = n, BootstrapMean = mean(b),
             Lower95 = ci[1], Upper95 = ci[2])
}))

write.csv(convergence, file.path(out, "Bootstrap_Convergence.csv"), row.names = FALSE)
print(convergence, row.names = FALSE)

p2 <- ggplot(convergence, aes(factor(Replicates), BootstrapMean / 10000)) +
  geom_hline(yintercept = point / 10000, colour = "gray40", linetype = "dashed") +
  geom_errorbar(aes(ymin = Lower95 / 10000, ymax = Upper95 / 10000),
                width = 0.15, colour = "steelblue", linewidth = 1) +
  geom_point(colour = "navy", size = 3) +
  labs(title = "不同重抽樣次數的 Bootstrap 估計",
       subtitle = "同一組隨機序列取前100至100,000次，共七種重抽樣次數",
       x = "重抽樣次數", y = "平均日運量差（萬人次）",
       caption = "虛線：原始差值；區間：Bootstrap 95%信賴區間") +
  theme_minimal(base_size = 14, base_family = font) +
  theme(plot.title = element_text(colour = "navy", face = "bold"),
        plot.background = element_rect(fill = "aliceblue", colour = NA),
        panel.grid.minor = element_blank())

print(p2)
if (requireNamespace("ragg", quietly = TRUE)) {
  ggsave(file.path(out, "02_bootstrap_convergence.png"), p2,
         device = ragg::agg_png, width = 10, height = 6, dpi = 300)
} else if (capabilities("cairo")) {
  ggsave(file.path(out, "02_bootstrap_convergence.png"), p2,
         device = grDevices::png, type = "cairo", width = 10, height = 6, dpi = 300)
} else {
  if (.Platform$OS.type == "windows") {
    grDevices::windowsFonts(zh = grDevices::windowsFont(font))
    p2 <- p2 + theme(text = element_text(family = "zh"))
  }
  ggsave(file.path(out, "02_bootstrap_convergence.png"), p2,
         width = 10, height = 6, dpi = 300)
}

capture.output(sessionInfo(), file = file.path(out, "R_sessionInfo.txt"))
cat("輸出位置：", out, "\n")
