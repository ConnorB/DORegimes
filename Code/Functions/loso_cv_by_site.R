# Leave-one-site-out resampling.
#
# One split for each site. The assessment set holds every row of that
# site. The analysis set holds every row of the other 7 sites.
#
# The id of each split is the site name, not "Resample1". So every
# downstream table names the site that the model never saw.
#
# The order of the splits follows the order of the site column. Arrange
# the data by a Site factor before you call this function, and the splits
# then follow the level order of that factor.
loso_cv_by_site <- function(data, site) {
  site_vec <- data |>
    dplyr::pull({{ site }}) |>
    as.character()

  ids <- unique(site_vec)

  splits <- purrr::map(ids, function(s) {
    rsample::make_splits(
      list(analysis = which(site_vec != s), assessment = which(site_vec == s)),
      data = data
    )
  })

  rsample::manual_rset(splits, ids)
}
