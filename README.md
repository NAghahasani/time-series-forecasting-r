# 📈 Time Series Analysis & Forecasting in R (ARIMA & SARIMA)

End-to-end statistical time series modeling, diagnostics, and forecasting in **R** across two real-world domains: **Tehran Stock Exchange daily equity prices (ARIMA)** and **30-year monthly real estate sales (SARIMA)**.

## 📂 Repository Structure
```text
time-series-forecasting-r/
├── stock-price-arima/
│   ├── stock_arima_analysis.R   # EDA, ADF tests, ACF/PACF, ARIMA selection, diagnostics & forecasting
│   └── data/
│       ├── foolad.csv           # Mobarakeh Steel (2,286 trading days)
│       ├── minoo.csv            # Minoo Food Industries (2,350 trading days)
│       └── mellat.csv           # Bank Mellat (2,072 trading days)
├── real-estate-sarima/
│   ├── real_estate_sarima.R     # Decomposition, ADF/PP tests, SARIMA comparison, Ljung-Box & 6-month forecast
│   └── data/
│       └── RealState.csv        # 360 monthly observations (1990–2019)
├── .gitignore
└── README.md
```

---

## 1️⃣ Tehran Stock Exchange Price Modeling (`stock-price-arima/`)

Analyzes daily adjusted closing prices for three major equities (**Foolad**, **Minoo**, and **Mellat**) using the Box–Jenkins methodology:
- **Exploratory & Data Quality Checks:** Descriptive statistics (mean, variance, skewness, kurtosis), missing values, duplicate dates, and trading-day gaps.
- **Stationarity Testing:** Augmented Dickey–Fuller (ADF) tests before and after first-order differencing ($d = 1$).
- **Model Selection & Diagnostics:** Compares candidate models (`ARIMA(0,1,1)`, `ARIMA(0,1,2)`, `ARIMA(1,1,1)`) using AIC, coefficient $z$-tests, and Ljung–Box residual checks, followed by 80/20 train/test evaluation and 250-day forecasting.

| Stock | Observations | Original ADF $p$-value | Differenced ADF $p$-value | Selected Model | AIC |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **Foolad** | 2,286 | 0.4614 | < 0.01 | `ARIMA(0,1,1)` | 31,820.64 |
| **Minoo** | 2,350 | 0.2385 | < 0.01 | `ARIMA(0,1,2)` | 37,004.01 |
| **Mellat** | 2,072 | 0.0241 | < 0.01 | `ARIMA(0,1,1)` *(parsimonious)* | 31,673.11 |

---

## 2️⃣ Monthly Real Estate Sales Forecasting (`real-estate-sarima/`)

Models 30 years of monthly real estate sales (360 observations, 1990–2019) exhibiting both an upward trend and a strong 12-month seasonal cycle:
- **Decomposition & Differencing:** Additive seasonal decomposition followed by regular ($d = 1$) and seasonal ($D = 1, s = 12$) differencing, verified via ADF and Phillips–Perron (PP) tests ($p \le 0.01$).
- **Model Identification:** ACF/PACF inspection identifies a seasonal moving-average structure. The manually specified **`SARIMA(0,1,1)(0,1,1)[12]`** significantly outperforms `auto.arima` on both AIC and BIC.
- **Residual Diagnostics & Holdout Evaluation:** Ljung–Box test at lag 24 confirms white-noise residuals ($\chi^2 = 22.5, p = 0.5494$). On a 6-month holdout test set, the model achieves **RMSE = 1.387** and **MAPE = 1.97%** with no overfitting.

| Model | df | AIC | BIC |
| :--- | :---: | :---: | :---: |
| **`SARIMA(0,1,1)(0,1,1)[12]` (Selected)** | **3** | **1475.88** | **1487.43** |
| `SARIMA(0,1,1)(1,1,1)[12]` | 4 | 1476.79 | 1492.19 |
| `SARIMA(0,1,1)(1,1,0)[12]` | 3 | 1575.28 | 1586.83 |
| `auto.arima` → `SARIMA(3,1,0)(2,1,0)[12]` | 6 | 1613.34 | 1636.44 |

---

## 🛠️ Tech Stack
- **Language:** R
- **Packages:** `forecast`, `tseries`, `aTSA`, `moments`

## 🚀 How to Run
1. Clone the repository:
   ```bash
   git clone https://github.com/NAghahasani/time-series-forecasting-r.git
   cd time-series-forecasting-r
   ```
2. Run either analysis script in RStudio or from the command line (missing CRAN packages are installed automatically):
   ```bash
   Rscript stock-price-arima/stock_arima_analysis.R
   Rscript real-estate-sarima/real_estate_sarima.R
   ```
