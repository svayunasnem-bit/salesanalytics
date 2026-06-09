# salesanalytics

R package for sales time series analysis (ARIMA & Prophet)

---

## Installation

```r
devtools::install()
devtools::document()
devtools::load_all()
library(salesanalytics)

### Full workflow example

sales_raw <- load_sales_data(
  "data-raw/train.csv",
  "data-raw/stores.csv",
  "data-raw/holidays_events.csv"
)

validate_sales_ts(sales_raw)

sales_clean <- clean_sales_ts(
sales_raw,
fill_na_method = "zero",
aggregate_level = "weekly"
)

metrics <- compute_sales_metrics(sales_clean)

summary <- create_management_summary(metrics)

arima <- create_prognosis_arima(
  data = sales_clean,
  store_id = 45,
  family = "GROCERY I",
  h = 30
)

prophet <- create_prognosis_prophet(
  data = sales_clean,
  store_id = 45,
  family = "GROCERY I",
  h = 30
)

comparison <- compare_prognosis_models(arima, prophet)

cat(comparison$report)

#### Features

data validation
cleaning pipeline & aggregation
business metrics
ARIMA forecasting
Prophet forecasting
model comparison with business report
