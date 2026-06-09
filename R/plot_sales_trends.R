#' rysujemy wykres trendów w sprzedaży
#'
#' @param data czyste dane/uzupełnione o metryki
#'
#' @export
plot_sales_trends <- function(data, store_id = 1, product_family = "GROCERY I") {

  df <- data |>
    dplyr::filter(store_nbr == store_id,
                  family == product_family)

  p <- ggplot2::ggplot(df, ggplot2::aes(x = date, y = sales)) +
    ggplot2::geom_line() +
    ggplot2::geom_line(ggplot2::aes(y = sales_ma7), color = "red") +
    ggplot2::labs(
      title = paste("Sales trend - Store", store_id, "-", product_family),
      y = "Sales"
    )

  print(p)
}
