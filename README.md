# Short-Term Electricity Demand Forecasting Using Seasonal ARIMA Models

**Course:** Time Series Analysis (304028011 / 354707001), Spring 2026  
**Student:** Po-En Wu (吳帛恩) · 112207433  
**Department:** Statistics, National Chengchi University (NCCU)

---

## Overview

This project models and forecasts daily electricity consumption for industrial client MT\_320 from the [UCI ElectricityLoadDiagrams 2011–2014 dataset](https://archive.ics.uci.edu/dataset/321). The final model, **ARIMA(0,1,3)(1,0,1)\[7\]**, achieves a test-set MAPE of 9.63% over a 92-day hold-out period (Oct–Dec 2014).

---

## Repository Structure

```
.
├── 01_data_prep.R              # Load raw 15-min data, aggregate to daily kWh
├── 02_eda.R                    # EDA: time series plots, STL, rolling stats, ACF/PACF
├── 03_model_identification.R   # Differencing paths (d=1 / D=1), ACF/PACF, auto.arima
├── 04_model_estimation.R       # Fit 9 candidate SARIMA models, compare AICc/BIC/RMSE
├── 05_final_figures.R          # Final model diagnostics, test-set & 30-day forecasts
├── report.tex                  # LaTeX report (compile with pdflatex)
├── report_draft.txt            # Plain-text draft
├── model_comparison.csv        # AICc / BIC / RMSE / MAE / MAPE for all 9 candidates
├── coef_table.csv              # Estimated coefficients + SE + t-stat for final model
├── daily_series.csv            # Aggregated daily kWh series (2011-01-01 – 2014-12-31)
└── figures/                    # All output figures (PNG, 300 dpi)
```

---

## How to Reproduce

### Requirements

```r
install.packages(c("data.table", "ggplot2", "patchwork",
                   "lubridate", "forecast", "tseries"))
```

### Data

Download `LD2011_2014.txt` from the [UCI repository](https://archive.ics.uci.edu/dataset/321) and place it in the project root. The file is not tracked in git (~350 MB).

### Run in order

```r
source("01_data_prep.R")             # ~2 min (reads 350 MB file)
source("02_eda.R")                   # produces figures/fig1–fig6
source("03_model_identification.R")  # produces figures/fig7_fd, fig7_acf_sd, fig8
source("04_model_estimation.R")      # fits all 9 candidates (~5 min)
source("05_final_figures.R")         # final diagnostics + forecast figures
```

`daily_series.csv` (and `.rds`) is included so steps 02–05 can be run without re-downloading the raw data.

---

## Results Summary

| Metric | Value |
|--------|-------|
| Model  | ARIMA(0,1,3)(1,0,1)[7] |
| Test RMSE | 258.2 kWh/day |
| Test MAE  | 198.4 kWh/day |
| Test MAPE | 9.63% |
| 30-day PI (95%) | ±900 kWh at 30-day horizon |

---

## Key Findings

- Strong weekly seasonality (weekday consumption ~24% higher than weekends)
- Stable long-run mean (~2,500 kWh/day); no secular trend
- Path A (first differencing, d=1) outperforms Path B (seasonal differencing, D=1) in out-of-sample accuracy
- Residual autocorrelation remains due to annual seasonality (s=365) unmodeled by weekly SARIMA

---

## References

- Hyndman & Khandakar (2008). *Journal of Statistical Software*, 27(3).
- Hyndman & Athanasopoulos (2021). *Forecasting: Principles and Practice* (3rd ed.).
- Trindade, A. (2015). ElectricityLoadDiagrams20112014. UCI ML Repository.
- Weron, R. (2014). *International Journal of Forecasting*, 30(4), 1030–1081.
