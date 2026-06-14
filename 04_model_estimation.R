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
      plot.title       = element_text(size = 10, face = "bold")
    )
)

# ── Load ──────────────────────────────────────────────────────────────────────
dt <- as.data.frame(
  readRDS("/Users/brian/Desktop/2026_Spring/TSA/Final Project/daily_series.rds")
)
dt$date      <- as.Date(dt$date)
dt$daily_kwh <- as.numeric(dt$daily_kwh)

# train: 2011-01-01 ~ 2014-09-30  (80%)
# test:  2014-10-01 ~ 2014-12-31  (92 days for forecast evaluation)
TRAIN_END <- as.Date("2014-09-30")
train <- dt[dt$date <= TRAIN_END, ]
test  <- dt[dt$date >  TRAIN_END, ]
cat("Train:", nrow(train), "days  |  Test:", nrow(test), "days\n")

y_train <- ts(train$daily_kwh, start = c(2011, 1), frequency = 7)
y_test  <- test$daily_kwh
h       <- nrow(test)

# ═══════════════════════════════════════════════════════════════════════════════
# §7  Fit candidate models
# ═══════════════════════════════════════════════════════════════════════════════
fit_sarima <- function(y, order, seasonal) {
  tryCatch(
    Arima(y, order = order, seasonal = seasonal, method = "ML"),
    error = function(e) NULL
  )
}

models <- list(
  # Path A: d=1, D=0 ──────────────────────────────────────────────────────────
  "ARIMA(0,1,3)(2,0,0)[7]" = fit_sarima(y_train, c(0,1,3), list(order=c(2,0,0), period=7)),
  "ARIMA(0,1,3)(1,0,1)[7]" = fit_sarima(y_train, c(0,1,3), list(order=c(1,0,1), period=7)),
  "ARIMA(1,1,2)(2,0,0)[7]" = fit_sarima(y_train, c(1,1,2), list(order=c(2,0,0), period=7)),
  "ARIMA(1,1,1)(2,0,0)[7]" = fit_sarima(y_train, c(1,1,1), list(order=c(2,0,0), period=7)),
  "ARIMA(0,1,2)(2,0,0)[7]" = fit_sarima(y_train, c(0,1,2), list(order=c(2,0,0), period=7)),
  # Path B: d=0, D=1 ──────────────────────────────────────────────────────────
  "ARIMA(0,0,3)(2,1,0)[7]" = fit_sarima(y_train, c(0,0,3), list(order=c(2,1,0), period=7)),
  "ARIMA(1,0,1)(1,1,1)[7]" = fit_sarima(y_train, c(1,0,1), list(order=c(1,1,1), period=7)),
  "ARIMA(0,0,3)(1,1,1)[7]" = fit_sarima(y_train, c(0,0,3), list(order=c(1,1,1), period=7)),
  "ARIMA(1,0,2)(1,1,1)[7]" = fit_sarima(y_train, c(1,0,2), list(order=c(1,1,1), period=7))
)

# Remove failed fits
models <- Filter(Negate(is.null), models)
cat("Successfully fitted:", length(models), "models\n")

# ── Forecast accuracy on test set ─────────────────────────────────────────────
eval_model <- function(fit, h_steps, actual) {
  fc   <- forecast(fit, h = h_steps)
  pred <- as.numeric(fc$mean)
  rmse <- sqrt(mean((actual - pred)^2))
  mae  <- mean(abs(actual - pred))
  mape <- mean(abs((actual - pred) / actual)) * 100
  list(fc=fc, pred=pred, rmse=rmse, mae=mae, mape=mape)
}

results <- lapply(models, eval_model, h_steps = h, actual = y_test)

# ── Comparison table (§10) ────────────────────────────────────────────────────
comp <- do.call(rbind, lapply(names(models), function(nm) {
  fit <- models[[nm]]
  res <- results[[nm]]
  data.frame(
    Model  = nm,
    AICc   = round(fit$aicc, 2),
    BIC    = round(fit$bic,  2),
    RMSE   = round(res$rmse, 2),
    MAE    = round(res$mae,  2),
    MAPE   = round(res$mape, 2),
    Params = length(fit$coef),
    stringsAsFactors = FALSE
  )
}))

comp <- comp[order(comp$AICc), ]
rownames(comp) <- NULL

cat("\n=== §10 Model Comparison Table ===\n")
print(comp)
write.csv(comp,
  "/Users/brian/Desktop/2026_Spring/TSA/Final Project/model_comparison.csv",
  row.names = FALSE)

# ── Best model ────────────────────────────────────────────────────────────────
best_name <- comp$Model[1]
best_fit  <- models[[best_name]]
best_res  <- results[[best_name]]
cat("\nBest model (lowest AICc):", best_name, "\n")
print(summary(best_fit))

saveRDS(best_fit,
  "/Users/brian/Desktop/2026_Spring/TSA/Final Project/best_model_fit.rds")

# ═══════════════════════════════════════════════════════════════════════════════
# §8  Residual Diagnostics (best model)
# ═══════════════════════════════════════════════════════════════════════════════
resid_vals <- as.numeric(residuals(best_fit))
resid_df   <- data.frame(
  idx   = seq_along(resid_vals),
  date  = train$date[seq_along(resid_vals)],
  resid = resid_vals
)

## §8.1  Residual time plot
p_r1 <- ggplot(resid_df, aes(x = date, y = resid)) +
  geom_line(colour = "#4393C3", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  labs(title = paste("§8.1 Residual Plot —", best_name),
       x = NULL, y = "Residual (kWh)")

## §8.3  Histogram + Q-Q
p_r2 <- ggplot(resid_df, aes(x = resid)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 40, fill = "#4393C3", colour = "white", linewidth = 0.2) +
  stat_function(fun = dnorm,
                args = list(mean = mean(resid_vals), sd = sd(resid_vals)),
                colour = "#D6604D", linewidth = 0.7) +
  labs(title = "§8.3 Residual Histogram", x = "Residual", y = "Density")

p_r3 <- ggplot(resid_df, aes(sample = resid)) +
  stat_qq(colour = "#4393C3", size = 0.5, alpha = 0.6) +
  stat_qq_line(colour = "#D6604D", linewidth = 0.7) +
  labs(title = "§8.3 Normal Q-Q Plot", x = "Theoretical", y = "Sample")

diag_fig <- p_r1 / (p_r2 | p_r3) +
  plot_annotation(
    title = paste("Residual Diagnostics:", best_name),
    theme = theme(plot.title = element_text(size = 10, face = "bold"))
  )
ggsave(file.path(OUT, "fig9_residual_diagnostics.png"),
       diag_fig, width = 10, height = 7, dpi = 300)
cat("Saved: fig9_residual_diagnostics.png\n")

## §8.2  ACF of residuals
png(file.path(OUT, "fig10_acf_residuals.png"),
    width = 10, height = 4.5, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
acf(resid_vals,  lag.max = 56, main = paste("ACF of Residuals —", best_name),
    col = "#2166AC")
pacf(resid_vals, lag.max = 56, main = "PACF of Residuals",
    col = "#D6604D")
dev.off()
cat("Saved: fig10_acf_residuals.png\n")

## Ljung-Box test (white noise check)
cat("\n=== §8.2 Ljung-Box Test (residuals) ===\n")
for (lag in c(7, 14, 21)) {
  lb <- Box.test(resid_vals, lag = lag, type = "Ljung-Box",
                 fitdf = sum(best_fit$arma[1:4]))
  cat(sprintf("  lag=%2d : Q=%.3f, p=%.4f  %s\n",
              lag, lb$statistic, lb$p.value,
              ifelse(lb$p.value > 0.05, "OK (white noise)", "FAIL")))
}

## Shapiro-Wilk normality (on 500-sample subset for speed)
set.seed(42)
sw <- shapiro.test(sample(resid_vals, min(500, length(resid_vals))))
cat(sprintf("\n  Shapiro-Wilk W=%.4f, p=%.4f  %s\n",
            sw$statistic, sw$p.value,
            ifelse(sw$p.value > 0.05, "Normal", "Non-normal")))

# ═══════════════════════════════════════════════════════════════════════════════
# §9  Forecasting — best model on FULL series, forecast 30 days ahead
# ═══════════════════════════════════════════════════════════════════════════════
y_full   <- ts(dt$daily_kwh, start = c(2011, 1), frequency = 7)
fit_full <- Arima(y_full, model = best_fit)   # refit with same orders on full data
fc_full  <- forecast(fit_full, h = 30)

fc_df <- data.frame(
  date  = seq(max(dt$date) + 1, by = "day", length.out = 30),
  mean  = as.numeric(fc_full$mean),
  lo80  = as.numeric(fc_full$lower[, 1]),
  hi80  = as.numeric(fc_full$upper[, 1]),
  lo95  = as.numeric(fc_full$lower[, 2]),
  hi95  = as.numeric(fc_full$upper[, 2])
)

# Show last 90 days of history + forecast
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
              fill = "#4393C3", alpha = 0.40) +
  geom_line(data = fc_df,
            aes(x = date, y = mean),
            colour = "#D6604D", linewidth = 0.7) +
  geom_vline(xintercept = as.numeric(max(dt$date)),
             linetype = "dashed", colour = "grey40") +
  labs(
    title   = paste("§9 30-Day Forecast —", best_name),
    subtitle = "Dark blue = 80% PI  |  Light blue = 95% PI  |  Red = point forecast",
    x = NULL, y = "Daily Consumption (kWh)"
  )
ggsave(file.path(OUT, "fig11_forecast.png"),
       p_fc, width = 10, height = 4.5, dpi = 300)
cat("Saved: fig11_forecast.png\n")

# ── Test-set forecast plot (visual accuracy check) ────────────────────────────
test_fc_df <- data.frame(
  date  = test$date,
  actual = y_test,
  pred   = best_res$pred
)

p_test <- ggplot(test_fc_df, aes(x = date)) +
  geom_line(aes(y = actual), colour = "#2166AC", linewidth = 0.5) +
  geom_line(aes(y = pred),   colour = "#D6604D", linewidth = 0.5,
            linetype = "dashed") +
  labs(
    title    = paste("Test-Set Forecast vs Actual —", best_name),
    subtitle = "Blue = actual  |  Red dashed = forecast",
    x = NULL, y = "Daily Consumption (kWh)"
  )
ggsave(file.path(OUT, "fig12_test_forecast.png"),
       p_test, width = 10, height = 4, dpi = 300)
cat("Saved: fig12_test_forecast.png\n")

cat("\n=== All done. Summary ===\n")
cat("Best model:", best_name, "\n")
cat(sprintf("Test RMSE=%.2f  MAE=%.2f  MAPE=%.2f%%\n",
            best_res$rmse, best_res$mae, best_res$mape))
cat("Outputs: model_comparison.csv, best_model_fit.rds, figures/fig9-12\n")
