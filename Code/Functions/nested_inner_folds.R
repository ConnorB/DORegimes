# The inner resampling loop of the nested design.
#
# fit_outer_block() and the design figures both call this function. So
# the figures always show the splits that the model used. A second copy
# of these three lines can drift away from the model in silence.
#
# The split is time-blocked, not site-grouped. Every site can appear on
# both sides of every inner split. So the inner search asks the same
# question as the outer loop, one level down: can the model predict an
# unseen time block, within sites that it already knows?
nested_inner_folds <- function(train_data, site_levels, v = 5) {
  train_data |>
    dplyr::mutate(Site = factor(Site, levels = site_levels)) |>
    dplyr::arrange(Site, Date) |>
    blocked_cv_by_site(Site, v = v)
}
