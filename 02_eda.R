library(data.table)
library(ggplot2)
library(patchwork)
library(lubridate)
library(forecast)
library(tseries)

OUT <- "/Users/brian/Desktop/2026_Spring/TSA/Final Project/figures"
dir.create(OUT, showWarnings = FALSE)

theme_set(
  theme_classic(base_size = 9) +
    theme(
      axis.line   = element_line(linewidth = 0.4),
      axis.ticks  = element_line(linewidth = 0.4),
      legend.title = element_text(size = 8),
      legend.text  = element_text(size = 8),
      strip.text   = element_text(size = 8, face = "bold"),
      plot.title   = element_text(size = 10, face = "bold"),
      panel.grid.major = element_line(colour = "grey92", linewidth = 0.3),
      panel.grid.minor = element_blank()
    )
)

save_fig <- function(p, name, w = 8, h = 5) {
  ggsave(file.path(OUT, paste0(name, ".png")), p,
         width = w, height = h, dpi = 300)
  cat("Saved:", name, ".png\n")
}

# ── Load ──────────────────────────────────────────────────────────────────────
dt <- as.data.frame(
  readRDS("/Users/brian/Desktop/2026_Spring/TSA/Final Project/daily_series.rds")
)
dt$date      <- as.Date(dt$date)
dt$daily_kwh <- as.numeric(dt$daily_kwh)

# ts object: frequency = 7 (weekly seasonality)
y <- ts(dt$daily_kwh, start = c(2011, 1), frequency = 7)

cat("=== Summary Statistics (§5.2) ===\n")
stats <- data.frame(
  Statistic = c("Mean", "Std Dev", "Min", "Q1", "Median", "Q3", "Max"),
  Value     = round(c(
    mean(dt$daily_kwh), sd(dt$daily_kwh),
    quantile(dt$daily_kwh, c(0, .25, .5, .75, 1))
  ), 2)
)
print(stats)
write.csv(stats, file.path(OUT, "summary_stats.csv"), row.names = FALSE)

# ── Fig 1: Full time series ───────────────────────────────────────────────────
p1 <- ggplot(dt, aes(x = date, y = daily_kwh)) +
  geom_line(colour = "#2166AC", linewidth = 0.35, alpha = 0.85) +
  geom_smooth(method = "loess", span = 0.15, se = FALSE,
              colour = "#D6604D", linewidth = 0.8) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(
    title = "MT_320 Daily Electricity Consumption (2011–2014)",
    x     = NULL,
    y     = "Daily Consumption (kWh)",
    caption = "Red: LOESS trend"
  )
save_fig(p1, "fig1_timeseries", w = 10, h = 4)

# ── Fig 2: Monthly boxplot (annual seasonality) ───────────────────────────────
dt$month <- factor(month(dt$date, label = TRUE, abbr = TRUE),
                   levels = month.abb)

p2 <- ggplot(dt, aes(x = month, y = daily_kwh, fill = month)) +
  geom_boxplot(outlier.size = 0.6, linewidth = 0.35, show.legend = FALSE) +
  scale_fill_manual(values = colorRampPalette(c("#D1E5F0","#2166AC"))(12)) +
  labs(
    title = "Monthly Distribution of Daily Consumption",
    x     = "Month",
    y     = "Daily Consumption (kWh)"
  )
save_fig(p2, "fig2_monthly_boxplot", w = 8, h = 4.5)

# ── Fig 3: Day-of-week boxplot (weekly seasonality) ───────────────────────────
dt$dow <- factor(wday(dt$date, label = TRUE, abbr = TRUE),
                 levels = c("Mon","Tue","Wed","Thu","Fri","Sat","Sun"))

p3 <- ggplot(dt, aes(x = dow, y = daily_kwh, fill = dow)) +
  geom_boxplot(outlier.size = 0.6, linewidth = 0.35, show.legend = FALSE) +
  scale_fill_manual(values = c(
    rep("#4393C3", 5),   # weekdays
    rep("#D6604D", 2)    # weekends
  )) +
  labs(
    title   = "Day-of-Week Distribution of Daily Consumption",
    subtitle = "Blue = weekdays  |  Red = weekends",
    x = "Day of Week",
    y = "Daily Consumption (kWh)"
  )
save_fig(p3, "fig3_dow_boxplot", w = 7, h = 4.5)

# ── Fig 4: STL decomposition ──────────────────────────────────────────────────
stl_fit <- stl(y, s.window = "periodic", robust = TRUE)

stl_df <- data.frame(
  date     = dt$date,
  Observed = as.numeric(stl_fit$time.series[, "seasonal"] +
                        stl_fit$time.series[, "trend"]    +
                        stl_fit$time.series[, "remainder"]),
  Trend    = as.numeric(stl_fit$time.series[, "trend"]),
  Seasonal = as.numeric(stl_fit$time.series[, "seasonal"]),
  Remainder= as.numeric(stl_fit$time.series[, "remainder"])
)

make_comp <- function(df, col, colour, title) {
  ggplot(df, aes(x = date, y = .data[[col]])) +
    geom_line(colour = colour, linewidth = 0.35) +
    labs(title = title, x = NULL, y = NULL) +
    theme(plot.title = element_text(size = 8, face = "plain"))
}

p4 <- make_comp(stl_df, "Observed",  "#2166AC", "Observed")  /
      make_comp(stl_df, "Trend",     "#1A9641", "Trend")     /
      make_comp(stl_df, "Seasonal",  "#F46D43", "Seasonal (weekly)") /
      make_comp(stl_df, "Remainder", "#999999", "Remainder") +
  plot_annotation(title = "STL Decomposition of Daily Consumption",
                  theme = theme(plot.title = element_text(size = 10, face = "bold")))
save_fig(p4, "fig4_stl_decomp", w = 10, h = 8)

# ── Fig 5: Rolling mean & variance (stationarity visual) ─────────────────────
window <- 30
dt$roll_mean <- frollmean(dt$daily_kwh, n = window, align = "right")
dt$roll_sd   <- frollapply(dt$daily_kwh, n = window, FUN = sd, align = "right")

p5a <- ggplot(dt, aes(x = date)) +
  geom_line(aes(y = daily_kwh), colour = "#AABFD4", linewidth = 0.3) +
  geom_line(aes(y = roll_mean), colour = "#2166AC", linewidth = 0.7) +
  labs(title = paste0("30-Day Rolling Mean"),
       x = NULL, y = "kWh")

p5b <- ggplot(dt[!is.na(dt$roll_sd), ], aes(x = date, y = roll_sd)) +
  geom_line(colour = "#D6604D", linewidth = 0.5) +
  labs(title = "30-Day Rolling Std Dev",
       x = NULL, y = "Std Dev (kWh)")

p5 <- p5a / p5b +
  plot_annotation(title = "Rolling Statistics (Stationarity Check §6.1)",
                  theme = theme(plot.title = element_text(size = 10, face = "bold")))
save_fig(p5, "fig5_rolling_stats", w = 10, h = 6)

# ── Fig 6: ACF & PACF ────────────────────────────────────────────────────────
png(file.path(OUT, "fig6_acf_pacf.png"), width = 10, height = 5,
    units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1), family = "sans")
acf(dt$daily_kwh,  lag.max = 60, main = "ACF — Daily kWh",  col = "#2166AC")
pacf(dt$daily_kwh, lag.max = 60, main = "PACF — Daily kWh", col = "#D6604D")
dev.off()
cat("Saved: fig6_acf_pacf.png\n")

# ── Stationarity tests ────────────────────────────────────────────────────────
cat("\n=== Stationarity Tests (§6.1) ===\n")
adf  <- adf.test(dt$daily_kwh,  alternative = "stationary")
kpss_l <- kpss.test(dt$daily_kwh, null = "Level")
kpss_t <- kpss.test(dt$daily_kwh, null = "Trend")
cat(sprintf("ADF  : statistic = %.4f, p-value = %.4f\n", adf$statistic, adf$p.value))
cat(sprintf("KPSS (level): statistic = %.4f, p-value = %.4f\n", kpss_l$statistic, kpss_l$p.value))
cat(sprintf("KPSS (trend): statistic = %.4f, p-value = %.4f\n", kpss_t$statistic, kpss_t$p.value))

cat("\nAll EDA outputs saved to:", OUT, "\n")
