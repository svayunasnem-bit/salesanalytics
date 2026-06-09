#' Tworzymy alternatywną prognozę z użyciem prophet
#'
#' @export
create_prognosis_prophet <- function(data,
                                     store_id = 1,
                                     family = "GROCERY I",
                                     h = 30) {

  library(dplyr)
  library(prophet)

  ts_data <- data |>
    filter(store_nbr == store_id,
           family == family) |>
    group_by(date) |>
    summarise(y = sum(sales, na.rm = TRUE)) |>
    arrange(date)

  df <- ts_data |>
    rename(ds = date)

  model <- prophet(df)

  future <- make_future_dataframe(model, periods = h)
  forecast <- predict(model, future)

  p <- plot(model, forecast)
  print(p)

  return(list(
    model = model,
    forecast = forecast
  ))
}
