# SupplyStat

**Open-Source Demand Forecasting and Inventory Optimization for R**

SupplyStat is an R package for demand forecasting, inventory optimization, and demand segmentation. The package combines ensemble time-series forecasting, Monte Carlo inventory simulation, k-means clustering, and rolling-origin cross-validation into a unified toolkit for supply-chain analytics.

## Features

* Ensemble demand forecasting using ETS, STL decomposition, and autoregressive models
* Projected gradient descent for optimal ensemble weight estimation
* Bootstrap-based prediction intervals for uncertainty quantification
* Monte Carlo inventory optimization and safety stock estimation
* k-means demand segmentation for SKU classification
* Rolling-origin cross-validation for forecast evaluation and calibration

---

## Installation

```r
install.packages("devtools")

devtools::install_github("pravj24/supplystat")

library(supplystat)
```

### Requirements

* R >= 4.0.0
* forecast >= 8.0

---

## Quick Start

```r
library(supplystat)

# Load built-in dataset
data(sku_demand)

# Demand segmentation
seg <- segment_skus(sku_demand)
print_segments(seg)

# Forecast validation
sku1 <- subset(sku_demand, sku == "SKU_001")
ev <- cv_forecast_evaluate(sku1, n_folds = 5)
print_cv(ev)

# Demand forecasting
fc <- demand_forecast(sku1, horizon = 12)
print(fc)

# Inventory optimization
ss <- safety_stock(
  sku1,
  lead_time = 3,
  lead_time_sd = 0.5
)
print(ss)
```

---

## Package Components

### demand_forecast()

Generates multi-step demand forecasts by combining multiple forecasting models through constrained ensemble optimization.

**Workflow**

1. Fit ETS, STL, and autoregressive models on the training history.
2. Generate out-of-sample validation forecasts.
3. Learn optimal ensemble weights using projected gradient descent.
4. Refit on the complete history.
5. Construct bootstrap prediction intervals.

**Methods**

* Exponential Smoothing (ETS)
* STL Decomposition
* Autoregressive Models
* Projected Gradient Descent
* Bootstrap Sampling

---

### safety_stock()

Estimates safety stock requirements under stochastic demand and lead-time uncertainty using simulation-based inventory analysis.

**Methods**

* Monte Carlo Simulation
* Bootstrap Sampling
* Central Limit Theorem Approximations

**Outputs**

* Recommended safety stock
* Expected demand during lead time
* Service-level estimates
* Comparison with analytical approximations

---

### segment_skus()

Segments products into demand archetypes using feature engineering and unsupervised learning.

**Features Extracted**

* Mean demand
* Coefficient of variation
* Trend slope
* Seasonality strength
* Intermittency
* Demand skewness

**Methods**

* Feature Standardization
* k-Means Clustering
* Elbow Method Optimization

---

### cv_forecast_evaluate()

Evaluates forecast robustness using rolling-origin cross-validation.

**Metrics**

* Mean Absolute Error (MAE)
* Interval Coverage
* Calibration Diagnostics

**Methods**

* Time-Series Cross-Validation
* Coverage Estimation
* Statistical Calibration Analysis

---

## Statistical Methods

| Method                          | Application                                         |
| ------------------------------- | --------------------------------------------------- |
| Projected Gradient Descent      | Ensemble weight estimation                          |
| Bootstrap Sampling              | Prediction intervals and uncertainty quantification |
| Monte Carlo Simulation          | Inventory optimization and safety stock estimation  |
| k-Means Clustering              | Demand segmentation                                 |
| Rolling-Origin Cross Validation | Forecast evaluation                                 |
| Time-Series Modeling            | Demand forecasting                                  |

---

## Dataset

The package includes a built-in demand dataset for experimentation and demonstration.

```r
data(sku_demand)
```

**Dataset Characteristics**

* 50 Stock Keeping Units (SKUs)
* 208 weeks of historical demand
* 10,400 observations
* Weekly demand frequency

**Demand Archetypes**

* High-volume stable demand
* Strongly seasonal demand
* Intermittent low-volume demand
* Declining demand patterns

---

## Example Output

```r
> safety_stock(sku1, lead_time = 3)

Recommended Safety Stock : 42 units
Expected Lead-Time Demand: 128 units
Target Service Level     : 95%
Simulation Runs          : 10000
```

---

## Ensemble Forecasting Framework

```
Historical Demand
        │
        ├── Training Window (80%)
        │       ├── ETS
        │       ├── STL
        │       └── AR
        │
        └── Validation Window (20%)
                │
                ├── Out-of-sample forecasts
                │
                └── Projected Gradient Descent
                        ↓
                 Optimal Ensemble Weights
                        ↓
                Combined Forecast
                        ↓
             Bootstrap Prediction Intervals
```

---

## Repository Structure

```
supplystat/
├── R/
├── man/
├── data/
├── data-raw/
├── inst/
├── DESCRIPTION
├── NAMESPACE
├── LICENSE
└── README.md
```

---

## License

MIT License.
