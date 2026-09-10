# Exact Kernel SHAP for the 3-class random forest.
#
# This function explains the ranger engine fit, not the workflow. The
# recipe holds step_impute_median() and step_zv() only. Neither step
# changes data that is already baked. So the engine fit and the workflow
# return the same predictions. This route also avoids one bake call
# inside each of the 254 coalition evaluations.
#
# The model has 8 predictors. So kernelshap runs the exact computation
# with 2^8 - 2 = 254 coalitions. There is no sampling error to report.
#
# Kernel SHAP with an explicit background set gives the interventional
# form of the SHAP value. TreeSHAP gives the path-dependent form. The two
# forms disagree when the drivers correlate. The interventional form is
# the one this analysis reports.
compute_shap <- function(
  engine_fit,
  explain_data,
  bg_data,
  predictors,
  parallel = FALSE,
  num_threads = 1
) {
  # Guard 1: step_zv() can drop a predictor from a bootstrap resample.
  # The fit then holds 7 split variables while feature_names passes 8,
  # and kernelshap fails part way through the run.
  fit_vars <- engine_fit$forest$independent.variable.names
  dropped <- setdiff(predictors, fit_vars)
  if (length(dropped) > 0) {
    stop(
      "The fitted forest has no split variable for: ",
      paste(dropped, collapse = ", "),
      ". A zero-variance step dropped this predictor."
    )
  }

  explain_x <- as.data.frame(explain_data[, predictors, drop = FALSE])
  bg_x <- as.data.frame(bg_data[, predictors, drop = FALSE])

  pred_fun <- function(object, newdata) {
    predict(object, data = newdata, num.threads = num_threads)$predictions
  }

  # Guard 2: a resample that loses a Cluster level gives a 2-column
  # prediction matrix. The per-class results then misalign in silence.
  probe <- pred_fun(engine_fit, explain_x[1, , drop = FALSE])
  if (ncol(probe) != 3) {
    stop(
      "The forest predicts ",
      ncol(probe),
      " classes, not 3. The training data lost a Cluster level."
    )
  }

  shap_obj <- kernelshap::kernelshap(
    object = engine_fit,
    X = explain_x,
    bg_X = bg_x,
    pred_fun = pred_fun,
    feature_names = predictors,
    parallel = parallel,
    verbose = FALSE
  )

  s_list <- shap_obj$S
  if (is.null(names(s_list))) {
    names(s_list) <- colnames(probe)
  }

  shap_long <- purrr::imap(s_list, function(mat, cls) {
    mat |>
      tibble::as_tibble() |>
      dplyr::mutate(row_id = dplyr::row_number(), Cluster = cls) |>
      tidyr::pivot_longer(
        cols = tidyselect::all_of(predictors),
        names_to = "Predictor",
        values_to = "shap"
      )
  }) |>
    purrr::list_rbind()

  list(obj = shap_obj, long = shap_long)
}
