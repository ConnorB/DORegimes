# The inner resampling loop of one bootstrap replicate.
#
# boot_replicate() calls this function to score the candidate
# hyperparameters of its own resample. The split is time-blocked inside
# each site, in the same spirit as nested_inner_folds(). It differs in
# two ways, and both come from the resample.
#
# 1. It groups by .block, the original block id that assign_time_blocks()
#    wrote. A resample draws blocks with replacement, so two draws of one
#    block hold identical rows. A row-level split can put those two
#    copies on opposite sides of a fold. The analysis set then holds
#    exact copies of the assessment rows. That leakage rewards small
#    terminal nodes, and it biases the selected min_n down.
#
# 2. It uses v = 3, not the 5 of the outer designs. The two numbers are
#    independent. A resample holds fewer distinct blocks than the record
#    does, and the short records run out first. JDR holds 185 rows. A
#    block length of 60 gives it 5 blocks, and a draw returns 2 or 3 of
#    them. So JDR reaches no more than 3 folds, and it is absent from one
#    fold in most draws. That is acceptable. A larger v would empty more
#    folds of that site, and it would give nothing in exchange.
#
# The "Bootstrap Setup" chunk prints the distinct blocks that a draw
# returns for each site. Read that table before you raise v.
#
# Fold sizes come out uneven, because a block drawn 3 times carries 3
# times the rows. This is expected for a grouped split.
boot_inner_folds <- function(resamp, site_levels, v = 3) {
  data <- resamp |>
    dplyr::mutate(Site = factor(Site, levels = site_levels)) |>
    dplyr::arrange(Site, Date)

  # Order the distinct blocks of each site by their earliest date, then
  # cut the block list, not the row list. Every row of one block keeps
  # one fold.
  fold_of_block <- data |>
    dplyr::summarize(.start = min(Date), .by = c(Site, .block)) |>
    dplyr::arrange(Site, .start) |>
    dplyr::mutate(.fold = dplyr::ntile(dplyr::row_number(), v), .by = Site) |>
    dplyr::select(Site, .block, .fold)

  fold_id <- data |>
    dplyr::left_join(fold_of_block, by = c("Site", ".block")) |>
    dplyr::pull(.fold)

  # A row with no matching (Site, .block) pair gets an NA fold, and
  # which(fold_id != i) then drops that row from every analysis set and
  # every assessment set at once. Since 2026-08-08 this function runs
  # twice in a nested bootstrap replicate: once on the whole resample,
  # for the outer split, and once more on the outer analysis set, for
  # the inner split. A dropped .block in the outer call carries silently
  # into the inner call too, unless this stops it here.
  if (anyNA(fold_id)) {
    stop(
      "boot_inner_folds(): ",
      sum(is.na(fold_id)),
      " row(s) matched no (Site, .block) pair and got no fold. ",
      "Verify that .block survived into data unchanged."
    )
  }

  splits <- purrr::map(seq_len(v), function(i) {
    rsample::make_splits(
      list(analysis = which(fold_id != i), assessment = which(fold_id == i)),
      data = data
    )
  })
  rsample::manual_rset(splits, paste0("Block", seq_len(v)))
}
