#' Weryfikuj dane szeregu czasowego
#'
#' Sprawdza jakość danych o brakujące wartości, duplikaty, nieprawidłowe daty, czy ujemne wartości.
#'
#' @param data Zbiór danych sprzedażowych
#'
#' @return Lista z wynikiem weryfikacji
#' @export
validate_sales_ts <- function(data) {

  # tylko "podejrzane" NA
  critical_na <- sum(is.na(data$sales)) +
    sum(is.na(data$date)) +
    sum(is.na(data$store_nbr))

  duplicate_rows <- sum(duplicated(data))

  invalid_dates <- sum(is.na(as.Date(data$date)))

  negative_sales <- sum(data$sales < 0, na.rm = TRUE)

  passed <- (
    critical_na == 0 &
      duplicate_rows == 0 &
      invalid_dates == 0 &
      negative_sales == 0
  )

  list(
    passed = passed,
    critical_na = critical_na,
    duplicate_rows = duplicate_rows,
    invalid_dates = invalid_dates,
    negative_sales = negative_sales,
    note = "Brakujące wartości w kolumnach ze świętami sa oczekiwane i ignorowane"
  )
}
