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
y <- ts(dt$daily_kwh, start = c(2011, 1), frequency = 7)

# ── helper: stationarity report ───────────────────────────────────────────────
stat_tests <- function(x, label) {
  adf  <- adf.test(x, alternative = "stationary")
  kpss <- kpss.test(x, null = "Level")
  cat(sprintf("\n[%s]\n", label))
  cat(sprintf("  ADF   p = %.4f  (%s)\n", adf$p.value,
              ifelse(adf$p.value < 0.05, "stationary", "non-stationary")))
  cat(sprintf("  KPSS  p = %.4f  (%s)\n", kpss$p.value,
              ifelse(kpss$p.value > 0.05, "stationary", "non-stationary")))
}

# ── helper: ACF + PACF to PNG ────────────────────────────────────────────────
plot_acf_pacf <- function(x, label, filename, lag_max = 56) {
  png(file.path(OUT, paste0(filename, ".png")),
      width = 10, height = 5, units = "in", res = 300)
  par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
  acf(x,  lag.max = lag_max, main = paste("ACF —", label),  col = "#2166AC")
  pacf(x, lag.max = lag_max, main = paste("PACF —", label), col = "#D6604D")
  dev.off()
  cat("Saved:", filename, ".png\n")
}

# ═══════════════════════════════════════════════════════════════════════════════
# §6.1  PATH A — First differencing (d=1, D=0)
# ═══════════════════════════════════════════════════════════════════════════════
y_fd <- diff(y, differences = 1)

cat("=== §6.1 Stationarity after first differencing (d=1, D=0) ===")
stat_tests(y_fd, "First-diff (d=1)")
plot_acf_pacf(y_fd, "First Diff (d=1, D=0)", "fig7_fd")

fd_df <- data.frame(
  date = dt$date[2:nrow(dt)],
  val  = as.numeric(y_fd)
)
p_fd <- ggplot(fd_df, aes(x = date, y = val)) +
  geom_line(colour = "#2166AC", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = "First-Differenced Series (d=1, D=0)",
       x = NULL, y = expression(Delta * y[t]))
ggsave(file.path(OUT, "fig7a_fd_series.png"), p_fd,
       width = 10, height = 3.5, dpi = 300)
cat("Saved: fig7a_fd_series.png\n")

# ═══════════════════════════════════════════════════════════════════════════════
# §6.1  PATH B — Seasonal differencing  D=1, s=7
# ═══════════════════════════════════════════════════════════════════════════════
y_sd <- diff(y, lag = 7)          # seasonal diff: y_t - y_{t-7}

cat("=== §6.1 Stationarity after seasonal differencing (D=1, s=7) ===")
stat_tests(y_sd, "Seasonal-diff (D=1)")
plot_acf_pacf(y_sd, "Seasonal Diff (D=1, s=7)", "fig7_acf_sd")

# ── Visualise seasonal-differenced series ────────────────────────────────────
sd_df <- data.frame(
  date = dt$date[8:nrow(dt)],   # lose first 7 obs
  val  = as.numeric(y_sd)
)
p_sd <- ggplot(sd_df, aes(x = date, y = val)) +
  geom_line(colour = "#2166AC", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = "Seasonally Differenced Series (D=1, s=7)",
       x = NULL, y = expression(Delta[7] * y[t]))
ggsave(file.path(OUT, "fig7b_sd_series.png"), p_sd,
       width = 10, height = 3.5, dpi = 300)
cat("Saved: fig7b_sd_series.png\n")

# ═══════════════════════════════════════════════════════════════════════════════
# §6.1  STEP 2 — Check if additional first differencing (d=1) needed
# ═══════════════════════════════════════════════════════════════════════════════
# ndiffs / nsdiffs give data-driven recommendation
cat("\n=== §6.1 Differencing orders (data-driven) ===\n")
cat("nsdiffs (OCSB test, s=7):", nsdiffs(y,  m = 7, test = "ocsb"), "\n")
cat("ndiffs  (KPSS test)      :", ndiffs(y_sd, test = "kpss"), "\n")

# ═══════════════════════════════════════════════════════════════════════════════
# §6.2  STEP 3 — First-difference the seasonal-differenced series (if needed)
# ═══════════════════════════════════════════════════════════════════════════════
y_dd <- diff(y_sd, differences = 1)   # d=1, D=1

cat("\n=== §6.1 Stationarity after double differencing (d=1, D=1) ===")
stat_tests(y_dd, "Double-diff (d=1, D=1)")
plot_acf_pacf(y_dd, "Double Diff (d=1, D=1, s=7)", "fig8_acf_dd")

dd_df <- data.frame(
  date = dt$date[9:nrow(dt)],
  val  = as.numeric(y_dd)
)
p_dd <- ggplot(dd_df, aes(x = date, y = val)) +
  geom_line(colour = "#4393C3", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = "Double-Differenced Series (d=1, D=1, s=7)",
       x = NULL, y = expression(Delta * Delta[7] * y[t]))
ggsave(file.path(OUT, "fig8b_dd_series.png"), p_dd,
       width = 10, height = 3.5, dpi = 300)
cat("Saved: fig8b_dd_series.png\n")

# ═══════════════════════════════════════════════════════════════════════════════
# §6.3  ACF / PACF interpretation summary
# ═══════════════════════════════════════════════════════════════════════════════
cat("\n=== §6.3 ACF/PACF Guide ===\n")
cat("Look at fig7_acf_sd.png (seasonal-diff only):\n")
cat("  Non-seasonal lags 1-6:\n")
cat("    ACF  cuts off at lag q  → MA(q)\n")
cat("    PACF cuts off at lag p  → AR(p)\n")
cat("    Both tail off           → ARMA(p,q)\n")
cat("  Seasonal lags 7, 14, 21...:\n")
cat("    ACF  spike at 7 only    → SMA(1)\n")
cat("    PACF spike at 7 only    → SAR(1)\n")
cat("    Both decay              → SARMA(1,1)\n")

# ═══════════════════════════════════════════════════════════════════════════════
# §6.4  auto.arima as benchmark
# ═══════════════════════════════════════════════════════════════════════════════
cat("\n=== §6.4 auto.arima benchmark (stepwise, ~1 min) ===\n")
auto_fit <- auto.arima(y,
                       d = NA, D = NA,
                       max.p = 3, max.q = 3,
                       max.P = 2, max.Q = 2,
                       stepwise   = TRUE,
                       approximation = TRUE,
                       seasonal   = TRUE,
                       ic         = "aicc")
cat("auto.arima selected:", as.character(auto_fit), "\n")
print(auto_fit)

# Save auto.arima model
saveRDS(auto_fit,
        "/Users/brian/Desktop/2026_Spring/TSA/Final Project/auto_arima_fit.rds")

# ═══════════════════════════════════════════════════════════════════════════════
# §6.5  Candidate model table
# ═══════════════════════════════════════════════════════════════════════════════
cat("\n=== §6.5 Candidate Models (fill after reading ACF/PACF plots) ===\n")
# Placeholder — update p,q,P,Q after visual inspection of fig7_acf_sd.png
candidates <- data.frame(
  Model = c(
    "auto.arima (benchmark)",
    "SARIMA(1,1,1)(1,1,1)[7]",
    "SARIMA(2,1,1)(1,1,1)[7]",
    "SARIMA(1,1,2)(1,1,1)[7]",
    "SARIMA(1,1,1)(0,1,1)[7]",
    "SARIMA(1,1,1)(1,1,0)[7]"
  ),
  Rationale = c(
    "Data-driven baseline",
    "Parsimonious ARMA(1,1) both levels",
    "PACF shows 2 significant non-seasonal lags",
    "ACF shows 2 significant non-seasonal lags",
    "SAR term not needed if PACF[7] cuts off",
    "SMA term not needed if ACF[7] cuts off"
  )
)
print(candidates)
write.csv(candidates,
          file.path(OUT, "candidate_models.csv"), row.names = FALSE)

cat("\nDone. Check figures/ for all plots.\n")
