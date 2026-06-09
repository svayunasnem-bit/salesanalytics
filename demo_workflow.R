library(salesanalytics)

# 1. Load data
sales_raw <- load_sales_data(
  "data-raw/train.csv",
  "data-raw/stores.csv",
  "data-raw/holidays_events.csv"
)

# 2. Validate
validate_sales_ts(sales_raw)

# 3. Clean
sales_clean <- clean_sales_ts(
  sales_raw,
  fill_na_method = "zero",
  aggregate_level = "weekly"
)

# 4. Metrics
metrics <- compute_sales_metrics(sales_clean)

# 5. Summary
create_management_summary(metrics)

# 6. ARIMA
arima <- create_prognosis_arima(
  sales_clean,
  store_id = 45,
  family = "GROCERY I",
  h = 30
)

# 7. Prophet
prophet <- create_prognosis_prophet(
  sales_clean,
  store_id = 45,
  family = "GROCERY I",
  h = 30
)

# 8. Compare
result <- compare_prognosis_models(arima, prophet)

# 9. Report
cat(result$report)
