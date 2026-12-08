
#' Function to identify data as well as make a descriptive list
#'
#' @param cv_risk

create_table_descriptive_stats <- function(cv_risk) {
  cv_risk |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}




