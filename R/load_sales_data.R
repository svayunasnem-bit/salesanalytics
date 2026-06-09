#' Załaduj dane o sprzedaży
#'
#' Czyta zbiory danych: train, stores i holidays.
#'
#' @param train_path ścieżka train.csv
#' @param stores_path ścieżka stores.csv
#' @param holidays_path ścieżka holidays_events.csv
#'
#' @return Joined dataframe
#' @export
load_sales_data <- function(
    train_path,
    stores_path,
    holidays_path
) {

  train <- readr::read_csv(train_path)

  stores <- readr::read_csv(stores_path)

  holidays <- readr::read_csv(holidays_path)

  train$date <- as.Date(train$date)

  holidays$date <- as.Date(holidays$date)

  data <- train |>
    dplyr::left_join(
      stores,
      by = "store_nbr"
    ) |>
    dplyr::left_join(
      holidays,
      by = "date"
    )

  return(data)
}
