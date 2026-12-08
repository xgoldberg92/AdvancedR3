## Library for our functions from the console
#source(here::here("R/functions.R"))

#' Descriptive table
#'
#' @param cv_risk raw data
#'
#' @returns a data.frame/tibble

create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(across(value, list(mean = mean, sd = sd)))
}
