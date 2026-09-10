# One bootstrap replicate of the whole pipeline.
#
# The replicate resamples time blocks, then runs a nested (double) CV on
# that resample: an outer loop tests the model, and an inner loop tunes
# it, exactly as fit_outer_block() does in Code/03_RF.qmd. Both loops
# call boot_inner_folds(), so both stay block-group-aware. The final
# model then fits on the whole resample, at the median of the outer-fold
# selections, and that fit is what SHAP and ALE explain. This mirrors
# the 3-step chain of Code/03_RF.qmd: Nested CV chooses best_params, the
# Final Model fits on all the data, and SHAP/ALE explain that fit.
#
# outer_v and inner_v both default to 3, not the 5 that
# blocked_cv_by_site() uses. A resample of GBJ or JDR holds as few as 2
# to 4 distinct blocks (see "Bootstrap Setup" in Code/03_RF.qmd). At
# v = 5, two nested levels of splitting leave some site with 0 or 1
# block in an inner fold. v = 3 at both levels matches the existing
# default of boot_inner_folds(), chosen for the same reason.
#
# The explain set, the background set, and the bin edges all come from
# the original data and never change. Only the fitted model changes. So
# every replicate estimates the same quantity, and a percentile interval
# across replicates has a meaning.
#
# weight_scheme names the case-weight formula, and
# Code/Functions/case_weight_col.R holds the 4 formulas. The default of
# "global" reproduces the earlier hand-written line exactly, including
# its denominator of observed classes. So Code/03_RF.qmd and
# Code/04_bootstrap_hpc.R do not move. Code/03b_RF_LOSO.qmd passes its
# own switch.
#
# The tuning step is inside the bootstrap for the same reason the nested
# CV tunes inside every outer fold. The nested CV of Code/03_RF.qmd
# chose a min_n between 43 and 190 across its 5 outer folds, a factor of
# more than 4. A bootstrap that fixes an unstable hyperparameter reports
# the uncertainty of the effects at one arbitrary point of a flat
# surface, and it understates the true uncertainty.
#
# Fearn (2010, Double cross-validation) states the principle. The outer
# loop measures the variability of the tuning procedure only because the
# tuning is repeated inside the loop.
#
# The search is a fixed space-filling grid, and the caller supplies it.
# Every outer fold of every replicate scores the same tune_grid_df. A
# Bayesian search adds its own path to every fold, and that path
# confounds search noise with the data variability that the interval
# must measure. Fearn names a more stable selection criterion as the
# remedy for an unstable selected form, and a coarse fixed grid is that
# criterion.

# Assign each explained row to a fixed bin, for the SHAP dependence
# curves. The bins come from the same edges that the ALE curves use. Both
# the explain set and the edges are fixed, so this grid is identical in
# every replicate. Code/03_RF.qmd calls this function directly, on the
# pooled SHAP values, so it stays a free function and not a step inside
# boot_replicate().
shap_bin_grid <- function(explain_data, predictors, ale_breaks) {
  purrr::map(purrr::set_names(predictors), function(v) {
    br <- ale_breaks[[v]]
    bin <- findInterval(explain_data[[v]], br, all.inside = TRUE)
    tibble::tibble(
      row_id = seq_len(nrow(explain_data)),
      Predictor = v,
      bin = bin,
      x_mid = (br[bin] + br[bin + 1L]) / 2
    )
  }) |>
    purrr::list_rbind()
}

# One outer fold: tune on an inner split of the analysis set, fit the
# winner on the whole analysis set, and predict the assessment set. This
# is fit_outer_block() from Code/03_RF.qmd, at inner_v = 3 in place of
# 5, and grouped by .block in place of a plain blocked_cv_by_site()
# split, because the analysis set here is a resample and can hold
# duplicated blocks.
fit_outer_boot <- function(
  outer_split,
  wf,
  tune_grid_df,
  site_levels,
  inner_v
) {
  train_data <- rsample::analysis(outer_split)
  test_data <- rsample::assessment(outer_split)

  inner_folds <- boot_inner_folds(train_data, site_levels, v = inner_v)

  inner_tune <- tune::tune_grid(
    wf,
    resamples = inner_folds,
    grid = tune_grid_df,
    metrics = yardstick::metric_set(yardstick::bal_accuracy),
    control = tune::control_grid(
      save_pred = FALSE,
      save_workflow = FALSE,
      allow_par = FALSE
    )
  )

  # A resample can draw blocks that leave one inner fold with no rows of
  # Cluster 3. bal_accuracy is then undefined for that class, and
  # tune_grid() drops the fold from the mean without a message, so
  # different candidates get scored over different numbers of folds.
  # fold_counts_ok reports that state instead of hiding it.
  fold_counts <- tune::collect_metrics(inner_tune) |>
    dplyr::filter(.metric == "bal_accuracy") |>
    dplyr::pull(n) |>
    unique()

  inner_best <- tune::select_best(inner_tune, metric = "bal_accuracy")

  outer_fit <- wf |>
    tune::finalize_workflow(inner_best) |>
    parsnip::fit(data = train_data)

  preds <- predict(outer_fit, test_data) |>
    dplyr::bind_cols(test_data |> dplyr::select(Cluster))

  list(
    best_params = inner_best |> dplyr::select(mtry, min_n),
    preds = preds,
    fold_counts_ok = length(fold_counts) == 1
  )
}

# num_threads controls the SHAP step and the ALE step. Those 2 steps call
# ranger directly, so they take the count as an argument.
#
# The other 2 steps read it from elsewhere, and the caller owns both.
# Every fit, inside the tuning and after it, reads num.threads from the
# engine spec of wf. Every predict inside tune_grid() reads
# getOption("ranger.num.threads") instead, because parsnip holds no
# num.threads in its prediction module for ranger. So a caller that wants
# a threaded replicate sets all 3. Code/04_bootstrap_hpc.R does.
#
# The default of 1 keeps the laptop behavior: the laptop runs one
# replicate for each future worker, so a threaded replicate there
# oversubscribes the machine. The cluster runs one replicate at a time
# with no future plan, so it raises every number together.
boot_replicate <- function(
  blocked_data,
  wf,
  tune_grid_df,
  explain_data,
  bg_data,
  ale_data,
  predictors,
  ale_breaks,
  site_levels,
  outer_v = 3,
  inner_v = 3,
  num_threads = 1,
  cluster_levels = c("1", "2", "3"),
  weight_scheme = "global",
  block_len = NA_integer_,
  rep_id = NA_integer_
) {
  out <- try(
    {
      resamp <- resample_time_blocks(blocked_data, Site) |>
        dplyr::mutate(Cluster = factor(Cluster, levels = cluster_levels))

      # A resample duplicates blocks, and that shifts the class balance.
      # So the weights need a new calculation on every resample. The
      # scheme must be the scheme that the caller fitted its point
      # estimate with. A resample weighted one way and a point estimate
      # weighted another way describe 2 different models, and the
      # interval across replicates then has no meaning. That failure is
      # silent, so the scheme is an argument and never a constant.
      #
      # case_weight_col() returns NULL for the "none" scheme. The
      # workflow of the caller then carries no add_case_weights() call,
      # so the resample must carry no column either. blocked_data can
      # bring an inherited column, and any_of() drops it.
      boot_wts <- case_weight_col(resamp, weight_scheme, cluster_levels)

      if (is.null(boot_wts)) {
        resamp <- resamp |> dplyr::select(-dplyr::any_of("case_wts"))
      } else {
        resamp <- resamp |> dplyr::mutate(case_wts = boot_wts)
      }

      # Outer loop: tune, train, and test, once for each of outer_v
      # blocked-and-grouped folds of this resample.
      outer_folds <- boot_inner_folds(resamp, site_levels, v = outer_v)

      outer_results <- purrr::map(
        outer_folds$splits,
        fit_outer_boot,
        wf = wf,
        tune_grid_df = tune_grid_df,
        site_levels = site_levels,
        inner_v = inner_v
      )

      outer_best_params <- purrr::map(outer_results, "best_params") |>
        purrr::list_rbind()

      # The final fit takes the median of the outer-fold selections,
      # exactly as "Best Params From Nested CV" reduces
      # blocked_nested_best_params in Code/03_RF.qmd. The 3 outer folds
      # give an odd count, so the median is one of the selected values.
      rep_best_params <- outer_best_params |>
        dplyr::summarize(
          mtry = as.integer(round(median(mtry))),
          min_n = as.integer(round(median(min_n)))
        )

      # Confusion counts, not row-level predictions. 1 table for each
      # outer test fold, and the fold column keeps them apart. The outer
      # fold is the unit that the combined matrix of Code/03_RF.qmd
      # averages over, so a table pooled here would lose that unit and
      # could never be recovered. Fold sizes are uneven, because a block
      # drawn 3 times carries 3 times the rows, so a mean over the folds
      # and a sum over the folds give different answers.
      #
      # These 9 counts for each fold still hold every prediction of the
      # replicate, so Code/03_RF.qmd builds its matrix without holding
      # the row-level predictions of every replicate in memory at once.
      #
      # Cluster is a factor of cluster_levels, so conf_mat() returns all
      # 9 cells even when 1 fold holds no rows of a class.
      conf_counts <- purrr::map(outer_results, "preds") |>
        purrr::imap(function(preds, fold) {
          preds |>
            yardstick::conf_mat(truth = Cluster, estimate = .pred_class) |>
            purrr::pluck("table") |>
            tibble::as_tibble() |>
            dplyr::mutate(fold = fold)
        }) |>
        purrr::list_rbind()

      fold_counts_ok <- all(purrr::map_lgl(outer_results, "fold_counts_ok"))

      # Train: 1 final fit on the whole resample, at the median outer-fold
      # hyperparameters. This is the model that the SHAP and ALE steps
      # below explain, mirroring "Fit Final Model and Importance" in
      # Code/03_RF.qmd.
      boot_fit <- wf |>
        tune::finalize_workflow(rep_best_params) |>
        parsnip::fit(data = resamp)

      engine_fit <- workflows::extract_fit_engine(boot_fit)

      # compute_shap() holds both guards: it stops when the forest lost a
      # Cluster level, and when a zero-variance step dropped a predictor.
      shap <- compute_shap(
        engine_fit = engine_fit,
        explain_data = explain_data,
        bg_data = bg_data,
        predictors = predictors,
        parallel = FALSE,
        num_threads = num_threads
      )

      ale <- purrr::map(predictors, function(v) {
        ale_1d(
          engine_fit = engine_fit,
          data = ale_data,
          feature = v,
          breaks = ale_breaks[[v]],
          predictors = predictors,
          num_threads = num_threads
        )
      }) |>
        purrr::list_rbind()

      list(
        ok = TRUE,
        params = rep_best_params,
        fold_counts_ok = fold_counts_ok,
        conf_counts = conf_counts,
        shap = shap$long,
        ale = ale,
        fail_reason = NA_character_
      )
    },
    silent = TRUE
  )

  if (inherits(out, "try-error")) {
    fail_reason <- conditionMessage(attr(out, "condition"))
    warning(
      "Replicate ",
      rep_id,
      " at block length ",
      block_len,
      " failed and was skipped: ",
      fail_reason
    )
    return(list(
      ok = FALSE,
      params = NULL,
      fold_counts_ok = NA,
      conf_counts = NULL,
      shap = NULL,
      ale = NULL,
      fail_reason = fail_reason
    ))
  }

  out
}
