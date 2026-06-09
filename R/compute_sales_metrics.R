#' Policz metryki
#'
#' @param data czyste dane o sprzedaży
#'
#' @return lista z metrykami i poprawionym zbiorem danych
#' @export
compute_sales_metrics <- function(data) {

  data <- data |>
    dplyr::group_by(store_nbr, family) |>
    dplyr::arrange(date) |>
    dplyr::mutate(

      sales_ma7 = zoo::rollmeanr(sales, 7, fill = NA),

      sales_lag1 = dplyr::lag(sales),

      sales_change = sales - sales_lag1
    ) |>
    dplyr::ungroup()

  summary_metrics <- data |>
    dplyr::group_by(store_nbr, family) |>
    dplyr::summarise(

      total_sales = sum(sales, na.rm = TRUE),
      mean_sales = mean(sales, na.rm = TRUE),
      sd_sales = sd(sales, na.rm = TRUE),

      cv_pct = sd_sales / mean_sales * 100,

      avg_change = mean(sales_change, na.rm = TRUE),

      max_sales = max(sales, na.rm = TRUE),

      avg_days_between_peaks =
        if (sum(sales == max(sales, na.rm = TRUE)) > 1) {
          mean(diff(which(sales == max(sales, na.rm = TRUE))))
        } else {
          NA_real_
        },

      .groups = "drop"
    )

  list(
    data_with_ma = data,
    summary_metrics = summary_metrics
  )
}
