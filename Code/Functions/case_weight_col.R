# One definition of the case-weight schemes of this project.
#
# Code/03b_RF_LOSO.qmd compares 4 schemes, and boot_replicate() rebuilds
# the weights on every resample. Both callers read this function, so the
# formula lives in one place. A second copy can drift away from the
# document, and the bootstrap intervals then describe a model that no
# other section fits.
#
# The 4 schemes, for N rows, K classes, S sites, n_c rows of class c,
# N_s rows of site s, and n_sc rows of class c at site s:
#
#   global      w = N / (K * n_c)
#     Inverse class frequency over all sites together. The mean weight is
#     1. This is the scheme that Code/03_RF.qmd uses.
#   none        no weights at all
#     Returns NULL. The caller must then drop the column, and it must
#     build the workflow without add_case_weights().
#   site_class  w = N_s / (K * n_sc)
#     Inverse class frequency inside each site.
#   site_size   w = N / (S * N_s)
#     One total weight for each site. No class balancing.
#
# Two denominators differ on purpose:
#
#   global divides by the number of *observed* classes, because that is
#   what the earlier code did. A resample that draws only 2 classes must
#   keep the earlier numbers, so that Code/03_RF.qmd and
#   Code/04_bootstrap_hpc.R do not move.
#   site_class divides by length(cluster_levels), a fixed 3. GBJ and JDR
#   hold no rows of Cluster 3. A denominator of 2 there would raise the 12
#   GBJ rows of Cluster 2 to a weight of 14.3, and ranger samples rows in
#   proportion to this weight. A fixed 3 holds that weight at 9.6, and a
#   site with a missing class then contributes nothing for that class.
#   The cost is visible: those 2 sites carry 2/3 of their row count in
#   total weight, so the scheme also down-weights them against the other
#   6 sites. The "Case Weight Diagnostic" chunk prints that ratio.
#
# The return value is always a hardhat case-weights vector, never a plain
# numeric. split_density_plot() tests for the case-weights class, and it
# draws a plain numeric weight column as a fake predictor panel.
case_weight_col <- function(data, scheme, cluster_levels = c("1", "2", "3")) {
  known <- c("global", "none", "site_class", "site_size")

  if (length(scheme) != 1L || !scheme %in% known) {
    stop(
      "scheme must be one of: ",
      paste(known, collapse = ", "),
      ". Got: ",
      paste(scheme, collapse = ", ")
    )
  }

  if (scheme == "none") {
    return(NULL)
  }

  n_row <- nrow(data)

  w <- switch(
    scheme,
    global = n_row /
      (dplyr::n_distinct(data$Cluster) * case_weight_group_n(data, "Cluster")),
    site_class = case_weight_group_n(data, "Site") /
      (length(cluster_levels) *
        case_weight_group_n(data, c("Site", "Cluster"))),
    site_size = n_row /
      (dplyr::n_distinct(data$Site) * case_weight_group_n(data, "Site"))
  )

  hardhat::importance_weights(w)
}

# The size of the group of each row, in row order. mutate() with .by
# keeps the row order, so the result lines up with data.
case_weight_group_n <- function(data, cols) {
  data |>
    dplyr::select(dplyr::all_of(cols)) |>
    dplyr::mutate(.group_n = dplyr::n(), .by = dplyr::all_of(cols)) |>
    dplyr::pull(.group_n)
}
