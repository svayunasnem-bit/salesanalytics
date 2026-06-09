#' Czyste dane (szereg czasowy o sprzedaży, z uwzględnieniem brakujących danych, sortowania/agregacji)
#'
#' @param data surowy zbiór danych
#' @param fill_na_method ogarnia wartości NA ("zero" lub "mean")
#' @param aggregate_level agregacja po ("daily", "weekly", "monthly")
#'
#' @return czysty zbiór danych
#' @export
clean_sales_ts <- function(
    data,
    fill_na_method = "zero",
    aggregate_level = "daily"
) {

  data <- data |>
    dplyr::mutate(
      sales = ifelse(is.na(sales),
                     ifelse(fill_na_method == "zero", 0, NA),
                     sales)
    )

  data <- data |>
    dplyr::arrange(date)

  if (aggregate_level == "weekly") {

    data <- data |>
      dplyr::mutate(week = lubridate::floor_date(date, "week")) |>
      dplyr::group_by(store_nbr, family, week) |>
      dplyr::summarise(
        sales = sum(sales, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::rename(date = week)

  } else if (aggregate_level == "monthly") {

    data <- data |>
      dplyr::mutate(month = lubridate::floor_date(date, "month")) |>
      dplyr::group_by(store_nbr, family, month) |>
      dplyr::summarise(
        sales = sum(sales, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::rename(date = month)
  }

  data <- data |>
    dplyr::arrange(store_nbr, family, date)

  return(data)
}
