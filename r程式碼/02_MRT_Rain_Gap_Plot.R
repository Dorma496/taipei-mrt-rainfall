#02_MRT_Rain_Gap_Plot.R
# 把人次換成萬人次
gap <- summary$wet_minus_dry / 10000

# 將圖存到資料夾
plot_file <- file.path(dirname(input), "MRT_Rain_Gap.png")

png(plot_file, width = 1500, height = 1000, res = 160)

bars <- barplot(
  gap,
  names.arg = c("Workday", "Holiday"),
  col = c("#3569A8", "#7A96B7"),
  ylim = c(-7.5, 0.5),
  ylab = "Wet-day minus dry-day ridership (10,000 trips)",
  main = "Taipei MRT daily ridership by rainfall, 2021–2025",
  las = 1
)

abline(h = 0, col = "gray40")
text(bars, gap - 0.2, labels = sprintf("%.2f", gap), pos = 1)

dev.off()
cat("圖檔已存到：", plot_file, "\n")
