# values names the color of each level of role. The default holds the
# two roles of a flat split. The nested design passes three roles.
split_density_plot <- function(
  data,
  title,
  fold_col = NULL,
  values = c(Training = "#85898A", Testing = "#0051BA")
) {
  d <- data |>
    dplyr::select(
      role,
      dplyr::any_of(fold_col),
      # is.numeric() is TRUE for hardhat case weights, but they are a vctrs
      # class that pivot_longer() cannot combine with plain doubles -- and a
      # constant-per-class weight has no distribution worth plotting anyway.
      dplyr::where(\(x) is.numeric(x) && !hardhat::is_case_weights(x))
    ) |>
    tidyr::pivot_longer(
      cols = -c(role, dplyr::any_of(fold_col)),
      names_to = "variable",
      values_to = "value"
    ) |>
    dplyr::mutate(
      variable = dplyr::coalesce(
        unname(var_names[variable]),
        variable
      )
    )

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(x = value, fill = role)
  ) +
    ggplot2::geom_density(alpha = 0.5, na.rm = TRUE) +
    ggplot2::scale_fill_manual(values = values) +
    ggplot2::labs(
      title = title,
      x = NULL,
      y = NULL
    ) +
    ggplot2::theme(
      legend.title = ggplot2::element_blank()
    )

  if (is.null(fold_col)) {
    p +
      ggplot2::facet_wrap(
        ggplot2::vars(variable),
        scales = "free"
      )
  } else {
    p +
      ggplot2::facet_grid(
        rows = ggplot2::vars(!!rlang::sym(fold_col)),
        cols = ggplot2::vars(variable),
        scales = "free"
      )
  }
}
