#' Tworzymy prognozę sprzedaży z użyciem ARIMA
#'
#' @param data oczyszczone dane (wg. clean_sales_ts)
#' @param store_id numer sklepu
#' @param family rodzina produktów
#' @param h horyzont prognozy
#'
#' @export
create_prognosis_arima <- function(data,
                             store_id = 1,
                             family = "GROCERY I",
                             h = 30) {

  library(dplyr)
  library(forecast)

  ts_data <- data |>
    dplyr::filter(store_nbr == store_id,
                  family == family) |>
    dplyr::group_by(date) |>
    dplyr::summarise(sales = sum(sales, na.rm = TRUE)) |>
    dplyr::arrange(date)

  ts_object <- ts(ts_data$sales, frequency = 365)

  ts_object <- na.omit(ts_object)

  arima_model <- forecast::auto.arima(ts_object)

  forecast_arima <- forecast::forecast(arima_model, h = h)

  fc <- forecast_arima

  df_forecast <- data.frame(
    date = seq(max(ts_data$date) + 1,
               by = "day",
               length.out = h),
    forecast = as.numeric(fc$mean),
    lo80 = fc$lower[,1],
    hi80 = fc$upper[,1]
  )

  plot(ts_data$date, ts_data$sales,
       type = "l",
       col = "black",
       lwd = 2,
       main = paste("ARIMA Forecast - Store", store_id, family),
       xlab = "Date",
       ylab = "Sales")

  # linia prognozy
  lines(df_forecast$date, df_forecast$forecast,
        col = "blue", lwd = 2)

  # przedział ufności
  lines(df_forecast$date, df_forecast$lo80,
        col = "gray40", lty = 2)

  lines(df_forecast$date, df_forecast$hi80,
        col = "gray40", lty = 2)

  # podziałka wizualna
  abline(v = max(ts_data$date), lty = 3, col = "red")

  return(list(
    model = arima_model,
    forecast = df_forecast
  ))
}
