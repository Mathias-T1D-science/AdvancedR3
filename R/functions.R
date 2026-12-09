#' Calculate descriptive statistics of each variable.
#'
#' @param data The CV risk dataset.
#'
#' @return A data.frame/tibble.
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}

#' Visualize counts of logical variables in the CV risk dataset.
#'
#' @param data The CV risk dataset.
#'
#' @returns A plot
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.logical)) |>
    tidyr::pivot_longer(everything()) |>
    ggplot2::ggplot(
      aes(x = value)
    ) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(vars(name))
}
