#' calculate the brier score for the given model
#'
#' @description
#' The Brier Score is calculated using the formula \deqn{BS=\frac{1}{n}\sum_{t=1}^n{(f_t - o_t)^2}} where \eqn{n} is the population size, \eqn{f_t} is the predictions for the row \eqn{t} and \eqn{o_t} is the dichotomous observation for the row \eqn{t}.
#'
#' For a logistic regression model the outcome is dichotomous; if it is a `Surv` object its status is used. For a Cox model the outcome is the event status at the prediction horizon `t` of the model, and subjects censored before `t` are handled with inverse probability of censoring weights (Graf et al., 1999). When there is no censoring before `t` this is the formula above.
#'
#' The estimate is calculated in the validation data. The confidence interval is calculated by bootstrap resamples.
#'
#' @param model Model generated with [mv_model_cox()] or [mv_model_logreg()]. Needs the expected prediction parameter already calculated in the model. To generate the predictions you must use the function/s [calculate_predictions()], [calculate_predictions_recalibrated_type_1()] or [calculate_predictions_recalibrated_type_2()]
#' @param data Data for what the observed predictions will be calculated.
#' @param type Type of the predictions that the calibration plot data should be generated from: `"prediction"`, `"prediction_type_1"` or `"prediction_type_2"`
#' @param n_boot number of bootstrap resamples to calculate the Brier Score standar error.
#' @param seed random seed generator
#'
#' @references
#' Graf E, Schmoor C, Sauerbrei W, Schumacher M (1999). Assessment and comparison of prognostic classification schemes for survival data. Statistics in Medicine, 18(17-18), 2529-2545.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' model |>
#'   calculate_brier_score(data, type = "prediction")
#' }
calculate_brier_score <- function(model, data, type = c("prediction", "prediction_type_1", "prediction_type_2"), n_boot = 1000, seed = NULL) {
  type <- type[1]
  is_dichotomous <- \(x) is.numeric(x) & length(unique(x)) == 2
  if (!is.null(seed)) set.seed(seed)

  # assertions --------------------------------------------------------------
  error_message <- NULL
  if (!methods::is(model, "MiceExtVal")) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg model} must be {.cls MiceExtVal}"))
  } else {
    if (!methods::is(data, "data.frame")) {
      error_message <- c(error_message, "*" = cli::format_error("{.arg data} must be {.cls data.frame}"))
    } else {
      if (!any(type %in% c("prediction", "prediction_type_1", "prediction_type_2"))) {
        error_message <- c(error_message, "*" = cli::format_error("{.arg type} must be one of the following types: {.arg {c('prediction', 'prediction_type_1', 'prediction_type_2')}}"))
      } else {
        if (methods::is(model, "MiceExtVal") && is.null(model[["predictions_agg"]][[type]])) {
          error_message <- c(error_message, "*" = cli::format_error("It seems that {.arg type} is not yet calculated, calculate it using {.fn {c('MiceExtVal::calculate_predictions', 'MiceExtVal::calculate_predictions_recalibrated_type_1', 'MiceExtVal::calculate_predictions_recalibrated_type_2')}}"))
        }
      }

      if (!".imp" %in% colnames(data)) {
        error_message <- c(error_message, "*" = cli::format_error("{.arg data} variable must contain {.arg .imp}"))
      }

      dependent_variable <- all.vars(model[["formula"]])[1]
      if (
        methods::is(model, "logreg") &
          (!methods::is(data[[dependent_variable]], "Surv") & !methods::is(data[[dependent_variable]], "numeric"))
      ) {
        error_message <- c(error_message, "*" = cli::format_error("The dependent variable {.var {dependent_variable}} must be {.cls {c('Surv', 'numeric')}}"))
      } else {
        if (methods::is(data[[dependent_variable]], "numeric") & !is_dichotomous(data[[dependent_variable]])) {
          error_message <- c(error_message, "*" = cli::format_error("The dependent variable {.var {dependent_variable}} must be {.arg dichotomous}"))
        }
      }

      if (methods::is(model, "cox")) {
        # Returns an error if `S0` does not exist or it is bad defined in the cox model
        if (is.null(model[["S0"]]) | !is.numeric(model[["S0"]])) {
          error_message <- c(error_message, "*" = cli::format_error("{.arg S0} must be {.cls numeric}"))
        }
      }
    }
  }

  if (!is.null(error_message)) cli::cli_abort(error_message)

  # brier score calculation -------------------------------------------------
  # Cox: outcome at the horizon with inverse probability of censoring weights
  # Logistic regression: dichotomous outcome, all the weights are one
  get_brier_score <- function(d) {
    y <- d[[dependent_variable]]
    if (methods::is(model, "cox")) {
      out <- outcome_at_horizon(y, model[["t"]])
      if (is.null(model[["t"]])) out[["t"]] <- horizon
      w <- ipc_weights(out[["time"]], out[["status"]], out[["t"]])
      return(mean(w * (d[[type]] - out[["status"]])^2))
    }
    if (methods::is(y, "Surv")) y <- y[, "status"]
    mean((d[[type]] - y)^2)
  }

  brier_data <- model[["predictions_agg"]] |>
    dplyr::left_join(
      data |>
        dplyr::filter(.data[[".imp"]] == 1) |>
        dplyr::select(dplyr::all_of(c("id", dependent_variable))),
      by = "id"
    )
  if (methods::is(model, "cox")) {
    horizon <- outcome_at_horizon(brier_data[[dependent_variable]], model[["t"]])[["t"]]
  }

  boot_bs_res <- purrr::map_dbl(
    rsample::bootstraps(data = brier_data, times = n_boot)[["splits"]],
    ~ get_brier_score(rsample::analysis(.x))
  )

  # assign variable in the model --------------------------------------------
  # The estimate is the score in the validation data, not the bootstrap mean
  res <- c(
    "Estimate" = get_brier_score(brier_data),
    "95% CI L" = stats::quantile(boot_bs_res, 0.025) |> unname(),
    "95% CI U" = stats::quantile(boot_bs_res, 0.975) |> unname(),
    "P-val" = NA_real_
  )

  results_agg <- if (!is.null(model[["results_agg"]])) {
    switch(type,
      "prediction" = model[["results_agg"]] |> dplyr::filter(.data[["name"]] != "brier_score"),
      "prediction_type_1" = model[["results_agg"]] |> dplyr::filter(.data[["name"]] != "brier_score_type_1"),
      "prediction_type_2" = model[["results_agg"]] |> dplyr::filter(.data[["name"]] != "brier_score_type_2"),
    )
  } else {
    model[["results_agg"]]
  }

  model[["results_agg"]] <- dplyr::bind_rows(
    results_agg,
    tibble::tibble(
      name = switch(type,
        "prediction" = "brier_score",
        "prediction_type_1" = "brier_score_type_1",
        "prediction_type_2" = "brier_score_type_2"
      ),
      estimate = res[["Estimate"]],
      lower = res[["95% CI L"]],
      upper = res[["95% CI U"]],
      p_val = res[["P-val"]]
    )
  )

  return(model)
}
