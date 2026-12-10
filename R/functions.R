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
create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    ggplot2::ggplot(
      ggplot2::aes(x = value)
    ) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name)) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      x = "",
      y = "Count",
    )
}


#' Fit the model to the data and get the results.
#'
#' @param data The CV risk dataset.
#' @param model The fitted model
#'
#' @returns A tibble of the results.
#'
fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  trasformed_data <- subsetted_data |>
    dplyr::mutate(
      dplyr::across(
        where(is.numeric), \(x) as.vector(scale(x))
      )
    )

  fitted_model <- glm(
    formula = model,
    data = trasformed_data,
    family = binomial
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = everything()
    )
}


#' fit_all_models from fit_model
#'
#' @param data The CV risk dataset.
#'
#' @returns A dataframe for fitted model
#'
fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender + smoking + alcohol_use
  ) |>
    purrr::map(
      \(model) fit_model(data, model)
    ) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    )
}


#'  Dot wisker plot
#'
#' @param results
#'
#' @returns
#'
create_plot_model_results <- function(results) {
  results |>
    dplyr::filter(stringr::str_detect(term, predictor)) |>
    dplyr::mutate(
      results = dplyr::case_when(
      stringr::str_count(model, "\\w+") > 3 ~ "Adjusted model",
      .default = "Unadjusted model"
    )) |>
    # Plot code here:
    ggplot2::ggplot(
      ggplot2::aes(
        y = predictor,
        x = estimate,
        xmin = estimate - std.error,
        xmax = estimate + std.error,
        color = results
      )
    ) +
    ggplot2::geom_pointrange(position = ggplot2::position_dodge(width = 0.5)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::facet_grid(cols = ggplot2::vars(outcome))
}
