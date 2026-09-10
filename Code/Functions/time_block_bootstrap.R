# Moving-block bootstrap in time, within each site.
#
# The daily records are autocorrelated, and the predictors carry lags up
# to 60 days. A bootstrap that resamples single days treats those days as
# independent. That assumption gives artificially narrow intervals. These
# two functions make a contiguous run of observations the resampling
# unit instead.
#
# assign_time_blocks() cuts each site record into blocks.
# resample_time_blocks() draws those blocks with replacement.

# Blocks count observations, not calendar days. The records are seasonal
# and hold long gaps. A block must never span a gap, because the rows on
# the two sides of a gap are not one contiguous run. So this function
# starts a new segment at every gap longer than gap_days, and cuts blocks
# inside each segment.
#
# The last block of each segment holds fewer than block_len rows. So the
# blocks are not all the same length, and the draw gives every block the
# same probability. This slightly over-weights the rows in the short
# blocks. Verify the block table before each run.
assign_time_blocks <- function(data, site, date, block_len, gap_days = 7) {
  data |>
    dplyr::arrange({{ site }}, {{ date }}) |>
    dplyr::group_by({{ site }}) |>
    dplyr::mutate(
      .gap = as.numeric({{ date }} - dplyr::lag({{ date }}), units = "days"),
      .gap = tidyr::replace_na(.gap, 0),
      .seg = cumsum(.gap > gap_days)
    ) |>
    dplyr::group_by({{ site }}, .seg) |>
    dplyr::mutate(.blk = (dplyr::row_number() - 1L) %/% block_len) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      .block = paste({{ site }}, .seg, .blk, sep = "_")
    ) |>
    dplyr::select(-.gap, -.seg, -.blk)
}

# Draw whole blocks with replacement inside each site, until the site
# reaches its original row count. The last block is truncated. The site
# composition of the resample therefore stays fixed: this is a time
# bootstrap, not a site bootstrap. Its intervals describe the effect of a
# driver within these 8 sites only.
resample_time_blocks <- function(blocked_data, site) {
  blocked_data |>
    dplyr::group_by({{ site }}) |>
    dplyr::group_modify(function(d, ...) {
      n_target <- nrow(d)
      blocks <- split(d, d$.block)
      sizes <- purrr::map_int(blocks, nrow)

      # Every block holds at least one row. So n_target draws always
      # reach n_target rows, and this sample never runs short.
      drawn <- sample.int(length(blocks), size = n_target, replace = TRUE)
      n_keep <- which(cumsum(sizes[drawn]) >= n_target)[[1]]

      blocks[drawn[seq_len(n_keep)]] |>
        purrr::list_rbind() |>
        utils::head(n_target)
    }) |>
    dplyr::ungroup()
}
