# convert the table into a function
#' Create table descriptive statistics
#'
#' @param data The CV risk data set
#'
#' @returns A data.frame/tibble.
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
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

#' Create plot counts
#'
#' @param data Th CV risk data set
#'
#' @returns A plot object

create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::mutate(
      name = snakecase::to_sentence_case(name)
    ) |>
    ggplot2::ggplot(ggplot2::aes(x = value, fill = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name)) +
    ggplot2::scale_fill_viridis_d() +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "none") +
    ggplot2::labs(
      x = "Binary value",
      y = "Count"
    )
}

#' Fitted model function
#'
#' @param data transformed data
#' @param model fitted model
#'
#' @returns odds ratio for numeric variables in the data set

fit_model <- function(data, model) {
  stats::glm(
    formula = model,
    data = transformed_data,
    family = stats::binomial(link = logit)
  ) |> broom::tidy(exponentiate=TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = tidyselect::everything()
    )
}
