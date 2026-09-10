# One-dimensional accumulated local effects (ALE) for a 3-class ranger fit.
#
# Why this function, and not the ale package: the ale package runs its
# own internal bootstrap. This analysis wraps ALE inside a time-blocked
# bootstrap of the whole pipeline. Two nested bootstraps count the same
# uncertainty twice. This function computes the curve only. The caller
# owns the resampling.
#
# The bin edges arrive as an argument. This function never computes them.
# Every bootstrap replicate must evaluate its curve at the same x
# positions. If each replicate picks its own quantile edges, the curves
# land on different x positions, and a pointwise percentile interval
# across replicates has no meaning. This error is silent, so the edges
# stay an explicit argument.
#
# The data must already be baked. This function does no imputation.
ale_1d <- function(
  engine_fit,
  data,
  feature,
  breaks,
  predictors,
  num_threads = 1
) {
  n_bin <- length(breaks) - 1L
  bin_id <- findInterval(data[[feature]], breaks, all.inside = TRUE)
  counts <- tabulate(bin_id, nbins = n_bin)

  # Replace the feature with its lower bin edge, then with its upper bin
  # edge. The difference in prediction is the local effect of the feature
  # inside that bin. Every other predictor keeps its observed value.
  x_lo <- as.data.frame(data[, predictors, drop = FALSE])
  x_hi <- x_lo
  x_lo[[feature]] <- breaks[bin_id]
  x_hi[[feature]] <- breaks[bin_id + 1L]

  p_lo <- predict(engine_fit, data = x_lo, num.threads = num_threads)
  p_hi <- predict(engine_fit, data = x_hi, num.threads = num_threads)
  delta <- p_hi$predictions - p_lo$predictions

  purrr::imap(
    purrr::set_names(seq_len(ncol(delta)), colnames(delta)),
    function(col, cls) {
      d <- delta[, col]

      # An empty bin contributes no effect.
      mean_delta <- purrr::map_dbl(seq_len(n_bin), function(b) {
        if (counts[b] == 0L) 0 else mean(d[bin_id == b])
      })

      # Accumulate the local effects across bins, then center the curve
      # on the observed distribution of the feature.
      curve <- c(0, cumsum(mean_delta))
      offset <- sum(
        counts * (curve[-1] + curve[-length(curve)]) / 2
      ) /
        sum(counts)

      tibble::tibble(
        Predictor = feature,
        Cluster = cls,
        x = breaks,
        ale = curve - offset
      )
    }
  ) |>
    purrr::list_rbind()
}
