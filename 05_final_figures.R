library(data.table)
library(ggplot2)
library(patchwork)
library(forecast)
library(tseries)

OUT <- "/Users/brian/Desktop/2026_Spring/TSA/Final Project/figures"
dir.create(OUT, showWarnings = FALSE)

theme_set(
  theme_classic(base_size = 9) +
    theme(
      axis.line        = element_line(linewidth = 0.4),
      axis.ticks       = element_line(linewidth = 0.4),
      panel.grid.major = element_line(colour = "grey92", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      plot.title       = element_text(size = 10, face = "bold"),
      plot.subtitle    = element_text(size = 8, colour = "grey40")
    )
)

# ── Data ──────────────────────────────────────────────────────────────────────
dt <- as.data.frame(readRDS(
  "/Users/brian/Desktop/2026_Spring/TSA/Final Project/daily_series.rds"))
dt$date      <- as.Date(dt$date)
dt$daily_kwh <- as.numeric(dt$daily_kwh)

TRAIN_END <- as.Date("2014-09-30")
train <- dt[dt$date <= TRAIN_END, ]
test  <- dt[dt$date >  TRAIN_END, ]
y_train <- ts(train$daily_kwh, start = c(2011, 1), frequency = 7)
y_test  <- test$daily_kwh
y_full  <- ts(dt$daily_kwh,   start = c(2011, 1), frequency = 7)

FINAL_MODEL <- "ARIMA(0,1,3)(1,0,1)[7]"
cat("Fitting final model:", FINAL_MODEL, "\n")

fit_train <- Arima(y_train, order = c(0,1,3),
                   seasonal = list(order = c(1,0,1), period = 7),
                   method = "ML")
fit_full  <- Arima(y_full,  model = fit_train)  # same orders, full data

# ── §7 Coefficient table ──────────────────────────────────────────────────────
coef_df <- data.frame(
  Parameter = names(coef(fit_train)),
  Estimate  = round(coef(fit_train), 4),
  SE        = round(sqrt(diag(fit_train$var.coef)), 4)
)
coef_df$t_stat <- round(coef_df$Estimate / coef_df$SE, 3)
cat("\n=== §7 Coefficient Table ===\n"); print(coef_df)
write.csv(coef_df,
  "/Users/brian/Desktop/2026_Spring/TSA/Final Project/coef_table.csv",
  row.names = FALSE)

# ── §8.1 Residual time plot ───────────────────────────────────────────────────
resid_vals <- as.numeric(residuals(fit_train))
resid_df   <- data.frame(date = train$date[seq_along(resid_vals)],
                         resid = resid_vals)

p_r1 <- ggplot(resid_df, aes(x = date, y = resid)) +
  geom_line(colour = "#4393C3", linewidth = 0.28) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = paste("Residual Plot —", FINAL_MODEL),
       x = NULL, y = "Residual (kWh)")

# §8.3 Histogram + Q-Q
p_r2 <- ggplot(resid_df, aes(x = resid)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40,
                 fill = "#4393C3", colour = "white", linewidth = 0.2) +
  stat_function(fun = dnorm,
                args = list(mean = mean(resid_vals), sd = sd(resid_vals)),
                colour = "#D6604D", linewidth = 0.7) +
  labs(title = "Residual Histogram", x = "Residual (kWh)", y = "Density")

p_r3 <- ggplot(resid_df, aes(sample = resid)) +
  stat_qq(colour = "#4393C3", size = 0.4, alpha = 0.5) +
  stat_qq_line(colour = "#D6604D", linewidth = 0.7) +
  labs(title = "Normal Q-Q Plot", x = "Theoretical Quantile",
       y = "Sample Quantile")

diag_fig <- p_r1 / (p_r2 | p_r3) +
  plot_annotation(
    title    = paste("§8 Residual Diagnostics:", FINAL_MODEL),
    theme    = theme(plot.title = element_text(size = 10, face = "bold"))
  )
ggsave(file.path(OUT, "final_fig_residuals.png"),
       diag_fig, width = 10, height = 7, dpi = 300)
cat("Saved: final_fig_residuals.png\n")

# §8.2 ACF of residuals
png(file.path(OUT, "final_fig_acf_resid.png"),
    width = 10, height = 4.5, units = "in", res = 300)
par(mfrow = c(1,2), mar = c(4,4,3,1))
acf(resid_vals,  lag.max = 56, col = "#2166AC",
    main = paste("ACF of Residuals —", FINAL_MODEL))
pacf(resid_vals, lag.max = 56, col = "#D6604D",
    main = "PACF of Residuals")
dev.off()
cat("Saved: final_fig_acf_resid.png\n")

# Ljung-Box & Shapiro
cat("\n=== §8.2 Ljung-Box ===\n")
lb_results <- lapply(c(7,14,21), function(lag) {
  lb <- Box.test(resid_vals, lag = lag, type = "Ljung-Box",
                 fitdf = sum(fit_train$arma[1:4]))
  cat(sprintf("  lag=%2d: Q=%.3f, df=%d, p=%.4f  %s\n",
              lag, lb$statistic, lb$parameter,
              lb$p.value, ifelse(lb$p.value > 0.05, "OK", "FAIL")))
})
sw <- shapiro.test(sample(resid_vals, 500))
cat(sprintf("  Shapiro-Wilk: W=%.4f, p=%.4f  %s\n",
            sw$statistic, sw$p.value,
            ifelse(sw$p.value > 0.05, "Normal", "Non-normal")))

# ── §9 Test-set forecast ──────────────────────────────────────────────────────
fc_test <- forecast(fit_train, h = length(y_test))
pred    <- as.numeric(fc_test$mean)
rmse    <- sqrt(mean((y_test - pred)^2))
mae     <- mean(abs(y_test - pred))
mape    <- mean(abs((y_test - pred) / y_test)) * 100
cat(sprintf("\nTest set: RMSE=%.2f  MAE=%.2f  MAPE=%.2f%%\n", rmse, mae, mape))

test_df <- data.frame(
  date   = test$date,
  actual = y_test,
  pred   = pred,
  lo95   = as.numeric(fc_test$lower[,2]),
  hi95   = as.numeric(fc_test$upper[,2]),
  lo80   = as.numeric(fc_test$lower[,1]),
  hi80   = as.numeric(fc_test$upper[,1])
)

p_test <- ggplot() +
  geom_ribbon(data = test_df,
              aes(x = date, ymin = lo95, ymax = hi95),
              fill = "#92C5DE", alpha = 0.4) +
  geom_ribbon(data = test_df,
              aes(x = date, ymin = lo80, ymax = hi80),
              fill = "#4393C3", alpha = 0.4) +
  geom_line(data = test_df, aes(x = date, y = actual),
            colour = "#2166AC", linewidth = 0.5) +
  geom_line(data = test_df, aes(x = date, y = pred),
            colour = "#D6604D", linewidth = 0.6, linetype = "dashed") +
  labs(
    title    = paste("Test-Set Forecast:", FINAL_MODEL),
    subtitle = sprintf("RMSE=%.1f  MAE=%.1f  MAPE=%.1f%%  |  Blue=80%% PI  Light=95%% PI",
                       rmse, mae, mape),
    x = NULL, y = "Daily Consumption (kWh)"
  )
ggsave(file.path(OUT, "final_fig_test_forecast.png"),
       p_test, width = 10, height = 4.5, dpi = 300)
cat("Saved: final_fig_test_forecast.png\n")

# ── §9 30-day ahead forecast (full model) ────────────────────────────────────
fc_future <- forecast(fit_full, h = 30)
fc_df <- data.frame(
  date = seq(max(dt$date) + 1, by = "day", length.out = 30),
  mean = as.numeric(fc_future$mean),
  lo80 = as.numeric(fc_future$lower[,1]),
  hi80 = as.numeric(fc_future$upper[,1]),
  lo95 = as.numeric(fc_future$lower[,2]),
  hi95 = as.numeric(fc_future$upper[,2])
)

hist_tail <- tail(dt, 90)
p_fc <- ggplot() +
  geom_line(data = hist_tail,
            aes(x = date, y = daily_kwh),
            colour = "#2166AC", linewidth = 0.4) +
  geom_ribbon(data = fc_df,
              aes(x = date, ymin = lo95, ymax = hi95),
              fill = "#92C5DE", alpha = 0.35) +
  geom_ribbon(data = fc_df,
              aes(x = date, ymin = lo80, ymax = hi80),
              fill = "#4393C3", alpha = 0.45) +
  geom_line(data = fc_df,
            aes(x = date, y = mean),
            colour = "#D6604D", linewidth = 0.75) +
  geom_vline(xintercept = as.numeric(max(dt$date)),
             linetype = "dashed", colour = "grey40") +
  labs(
    title    = paste("§9 30-Day Forecast —", FINAL_MODEL),
    subtitle = "Historical (blue) + Point forecast (red) + 80%/95% prediction intervals",
    x = NULL, y = "Daily Consumption (kWh)"
  )
ggsave(file.path(OUT, "final_fig_forecast30.png"),
       p_fc, width = 10, height = 4.5, dpi = 300)
cat("Saved: final_fig_forecast30.png\n")

# Save final model
saveRDS(fit_full,
  "/Users/brian/Desktop/2026_Spring/TSA/Final Project/final_model.rds")
cat("\nDone. Final model saved.\n")
