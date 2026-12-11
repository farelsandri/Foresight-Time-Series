# Foresight Time Series Dashboard

An interactive **R Shiny** web application for end-to-end time series analysis, multi-model forecasting, residual diagnostics, and target growth planning.

**Live Demo:** [foresightdashboard.shinyapps.io/Foresight-Time-Series](https://foresightdashboard.shinyapps.io/Foresight-Time-Series/)

---

## Key Features

1. **Universal Data Parser**
   - Supports `.csv` (auto-detects `,` and `;` delimiters) and Excel (`.xlsx`, `.xls`).
   - Automatically detects both **vertical** (`Tahun`, `Bulan`, variable columns) and **horizontal** (cross-tabulated Indonesian month headers) layouts.
2. **Interactive Data Editor & Shock Simulation**
   - Edit cells directly in the data table, add or delete rows, reset to the original upload, and export cleaned data as CSV.
   - **Shock Analysis**: Simulate sudden crisis drops or spikes over a chosen duration on recent observations.
3. **Stationarity & Decomposition Analysis**
   - **ADF (Augmented Dickey-Fuller) Test** with interactive differencing preview (`d = 0`, `d = 1`, `d = 2`).
   - **STL Decomposition** to inspect Trend, Seasonal, and Remainder components.
4. **Multi-Model Benchmarking (Train vs. Test Split)**
   - Configurable train/test split ratio (`50%`–`95%`) and optional outlier cleaning (`tsclean` on training data).
   - Evaluates **SES**, **DES (Holt's)**, **TES (Holt-Winters)**, and **ARIMA / SARIMA** (auto or manual `p, d, q`).
   - Compares models using **RMSE**, **MAPE**, **AIC**, **BIC**, and **Log-Likelihood**, with automated multi-criteria recommendations and interactive Plotly charts.
5. **Future Projections & Goal Seeking**
   - Full-data out-of-sample forecasting with **80%** and **95%** confidence intervals and CSV export.
   - **Goal Seeking & Growth Planner**: Evaluates whether a target value is statistically realistic based on historical growth rate and volatility.
6. **Residual Diagnostics**
   - **ACF & PACF** plots and formal **Ljung-Box Test** to verify residual independence (white noise).

---

## Tech Stack

- **Framework:** `shiny`, `shinydashboard`
- **Forecasting & Statistics:** `forecast`, `tseries`
- **Visualization:** `ggplot2`, `plotly`, `shinycssloaders`
- **Tables & UI Enhancements:** `DT`, `readxl`, `shinyBS`, custom CSS (Glassmorphism)

---

## How to Run Locally

### 1. Prerequisites
Make sure you have **R** (and optionally **RStudio**) installed.

### 2. Install Required Packages
Run the following command in your R console:

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "forecast",
  "ggplot2",
  "tseries",
  "DT",
  "readxl",
  "shinycssloaders",
  "shinyBS",
  "plotly"
))
```

### 3. Clone & Run the Application
```bash
git clone https://github.com/farelsandri/Foresight-Time-Series.git
cd Foresight-Time-Series
```

Then run in R / RStudio:
```r
shiny::runApp("Foresight-Time-Series.R")
```

### 4. Try with Sample Data
You can upload `sample_data.csv` (included in this repository) via the **Browse...** button in the left sidebar to test all forecasting and diagnostic features immediately.

---

## Supported Data Format

For vertical CSV/Excel files, include `Tahun`, `Bulan` (Indonesian month names: `Januari`–`Desember`), and one or more numeric variable columns:

| Tahun | Bulan | Penjualan | Pengunjung |
| :--- | :--- | :---: | :---: |
| 2023 | Januari | 12400 | 3100 |
| 2023 | Februari | 11850 | 2950 |
| ... | ... | ... | ... |
