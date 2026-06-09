#' Tworzymy raport/podsumowanie danych na cele biznesowe
#'
#' @param metrics wynik z compute_sales_metrics()
#'
#' @export
create_management_summary <- function(metrics) {

  df <- metrics$summary_metrics

  best_store <- df |>
    dplyr::group_by(store_nbr) |>
    dplyr::summarise(total = sum(total_sales)) |>
    dplyr::slice_max(total, n = 1)

  worst_store <- df |>
    dplyr::group_by(store_nbr) |>
    dplyr::summarise(total = sum(total_sales)) |>
    dplyr::slice_min(total, n = 1)

  fastest_category <- df |>
    dplyr::group_by(family) |>
    dplyr::summarise(total = sum(total_sales)) |>
    dplyr::slice_max(total, n = 1)

  decline_category <- df |>
    dplyr::group_by(family) |>
    dplyr::summarise(total = sum(total_sales)) |>
    dplyr::slice_min(total, n = 1)

  list(
    best_store = best_store,
    worst_store = worst_store,
    fastest_category = fastest_category,
    worst_category = decline_category,
    total_sales = sum(df$total_sales)
  )
}
