## Library for our functions from the console
# source(here::here("R/functions.R"))

#' Descriptive table
#'
#' @param cv_risk raw data
#'
#' @returns a data.frame/tibble
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd))) |>
    dplyr::mutate(
      name = name |>
        stringr::str_replace_all("_", " ")
    ) |>
    # Round all number columns to one digit.
    dplyr::mutate(dplyr::across(
      tidyselect::where(is.numeric),
      \(x) round(x, digits = 1)
    )) |>
    # Join the mean and SD columns into one so it looks like, e.g. `2.3 (0.2)`.
    dplyr::mutate(MeanSD = glue::glue("{value_mean} ({value_sd})")) |>
    # Rename the columns so that they will look how you want them to look in
    # the table.
    dplyr::select(Variable = name, `Mean SD` = MeanSD)
}

#' Plot logical variables
#'
#' @param cv-risk raw data
#'
#' @returns a plot object

create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(dplyr::vars(name))
}

#' Function for running model
#'
#' @param data The data to fit
#' @param model model The Formula
#'
#' @returns A tibble of the results

fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(
      dplyr::across(tidyselect::where(is.numeric), \(x) as.vector(scale(x)))
    )

  fitted_model <- stats::glm(
    formula = model,
    data = transformed_data,
    family = stats::binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200),
      .before = tidyselect::everything()
    )
}

#' Function to fit all models to a given dataframe
#'
#' @param models_list List of models to fit
#' @param data Dataframe to fit the models to
#'
#' @returns A dataframe with results from all models

fit_all_models <- function(models_list, data) {
  models_list |>
    purrr::map(\(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    )
}

#' Create a plot from model results
#'
#' @param results Tibble from fit_all_models function
#'
#' @returns A whiskers plot of estimate and st.dev

create_plot_model_results <- function(results) {
  results |>
    dplyr::filter(stringr::str_detect(predictor, term)) |>
    dplyr::mutate(model = dplyr::case_when(
      stringr::str_count(model, "\\w+") > 3 ~ "Adjusted",
      .default = "Unadjusted"
    )) |>
    ggplot2::ggplot(ggplot2::aes(
      y = predictor,
      x = estimate,
      xmin = estimate - std.error,
      xmax = estimate + std.error,
      colour = model
    )) +
    ggplot2::geom_pointrange(position = ggplot2::position_dodge(
      width = 0.2
    )) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::facet_grid(cols = ggplot2::vars(outcome))
}
