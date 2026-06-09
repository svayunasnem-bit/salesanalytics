#' Porównanie prognoz ARIMA vs Prophet
#'
#' @export
compare_prognosis_models <- function(arima_result,
                                     prophet_result,
                                     h = 30) {

  # PROGNOZY
  arima_pred <- arima_result$forecast$forecast
  prophet_pred <- tail(prophet_result$forecast$yhat, h)

  # BACKTEST do poprzednich wartości
  true <- tail(arima_result$model$x, h)

  n <- min(length(true), length(arima_pred), length(prophet_pred))

  true <- true[1:n]
  arima_pred <- arima_pred[1:n]
  prophet_pred <- prophet_pred[1:n]

  # METRYKI
  rmse <- function(a, p) sqrt(mean((a - p)^2))
  mae  <- function(a, p) mean(abs(a - p))

  results <- data.frame(
    model = c("ARIMA", "PROPHET"),
    RMSE = c(rmse(true, arima_pred),
             rmse(true, prophet_pred)),
    MAE = c(mae(true, arima_pred),
            mae(true, prophet_pred))
  )

  # ZWYCIĘZCA
  winner <- results$model[which.min(results$RMSE)]

  print(results)
  cat("\nWinner:", winner, "\n")

  # PLOT
  ylim_range <- range(c(true, arima_pred, prophet_pred), na.rm = TRUE)

  plot(true, type = "l",
       col = "black",
       lwd = 2,
       ylim = c(0, max(ylim_range) * 1.4),
       main = "Forecast Comparison (Backtest)",
       ylab = "Sales", xlab = "Time")

  lines(arima_pred, col = "blue", lwd = 2)
  lines(prophet_pred, col = "red", lwd = 2)

  legend("topleft",
         legend = c("True", "ARIMA", "Prophet"),
         col = c("black", "blue", "red"),
         lty = 1)

  # INTERPRETACJA WYNIKU
  arima_rmse <- results$RMSE[results$model == "ARIMA"]
  prophet_rmse <- results$RMSE[results$model == "PROPHET"]

  improvement <- (arima_rmse - prophet_rmse) / arima_rmse * 100

  #RAPORT
  recommendation <- if (winner == "PROPHET") {
    "Rekomendacja: Prophet jest lepiej dopasowany do tego zbioru danych z uwagi na możliwość odzwierciedlania trendów nieliniowych w danych sprzedażowych."
  } else {
    "Rekomendacja: ARIMA radzi sobie lepiej, co wskazuje na stabilne trendy liniowe w szeregu czasowym."
  }

  report <- paste(
    "Podsumowanie porównania modeli:\n\n",
    "ARIMA RMSE: ", round(arima_rmse, 2), "\n",
    "Prophet RMSE: ", round(prophet_rmse, 2), "\n\n",
    "Korekta najlepszego modelu: ", round(improvement, 2), "%\n\n",
    "Zwycięzca: ", winner, "\n\n",
    recommendation
  )

  return(list(
    metrics = results,
    winner = winner,
    report = report
  ))
}
