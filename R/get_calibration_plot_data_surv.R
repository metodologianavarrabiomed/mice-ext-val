#' @title
#' Generates the data needed for the calibration plot
#'
#' @description
#' Generates the data needed for the calibration plot. The calibration plot needs to separate the model predictions by risk groups. First the function separates the predictions in `n_groups` then computes the mean value of the model predictions and also the observed value. The observed value is the estimated value at the study time estimated using a Kaplan-Meier estimator.
#'
#' @param model Model generated with [mv_model_cox()] or [mv_model_logreg()]. Needs the `predictions` parameter of the model, to generate it the function [calculate_predictions()] must be executed over the model. If we want to obtain also the recalibrated data the model must be initalize the recalibrated predictions with [calculate_predictions_recalibrated_type_1()] and [calculate_predictions_recalibrated_type_2()].
#' @param data Data for what the observed predictions will be calculated.
#' @param n_groups Number of groups that must be calculated.
#' @param type Type of the predictions that the calibration plot data should be generated from: `"prediction"`, `"prediction_type_1"` or `"prediction_type_2"`
#'
#' @return `tibble` with the data ready to generate a calibration plot.
#'
#' | group | prediction | observed  |
#' |-------------|:-------------:|:-----:|
#' | 1 | 0.03 | 0.05 |
#' | ... | ... | ... |
#' | n_group | 0.84 | 0.79 |
#'
#' @export
#'
#' @examples
#' \dontrun{
#' model |>
#'   get_calibration_plot_data_surv(data = test_data, n_groups = 10, type = "prediction")
#' }
get_calibration_plot_data_surv <- function(model, data, n_groups, type = "prediction") {
  error_message <- NULL
  if (!methods::is(model, "MiceExtVal")) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg model} must be {.cls MiceExtVal}"))
  }
  if (!methods::is(data, "data.frame")) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg data} must be {.cls data.frame}"))
  }

  if (!methods::is(n_groups, "numeric")) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg n_groups} must be {.cls numeric}"))
  }

  if (!any(type %in% c("prediction", "prediction_type_1", "prediction_type_2"))) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg type} must be one of the following types: {.arg {c('prediction', 'prediction_type_1', 'prediction_type_2')}}"))
  }

    if (methods::is(model, "MiceExtVal") && is.null(model[["predictions_agg"]][[type]])) {
    error_message <- c(error_message, "*" = cli::format_error("It seems that {.arg {type}} is not yet calculated, calculate it using {.fn {c('MiceExtVal::calculate_predictions', 'MiceExtVal::calculate_predictions_recalibrated_type_1', 'MiceExtVal::calculate_predictions_recalibrated_type_2')}}"))
    }

  # Returns an error if `.imp` is not part of the `data` parameter
  if (!".imp" %in% colnames(data)) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg data} variable must contain {.arg .imp}"))
  }

  # Returns an error if `id` is not part of the `data` parameter
  if (!"id" %in% colnames(data)) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg data} variable must contain {.arg id}"))
  }

  # Returns an error if the dependent variable in the model formula does not exist
  # in `data` or is not a survival class
  dependent_variable <- all.vars(model[["formula"]])[1]
  if (!dependent_variable %in% colnames(data)) {
    error_message <- c(error_message, "*" = cli::format_error("the dependent variable {.var {dependent_variable}} must be part of {.arg data}"))
  }
  if (!methods::is(data[[dependent_variable]], "Surv")) {
    error_message <- c(error_message, "*" = cli::format_error("the dependent variable {.var {dependent_variable}} must be {.cls Surv}"))
  }

  if (!is.null(error_message)) cli::cli_abort(error_message)

  # We assume that the observed variable is completed and therefore the same in
  # all the imputed datasets. If not we should generate the aggregated result
  # using Rubin Rules.
  original_data <- data |> dplyr::filter(.data[[".imp"]] == 1) |>
    # We also assume that data is a `mice` imputed dataset in long format.
    # Thus, `.imp` exists and have at least 1 imputed dataset.
    dplyr::select(dplyr::all_of(c("id", dependent_variable)))

  horizon <- outcome_at_horizon(original_data[[dependent_variable]], model[["t"]])[["t"]]

  model[["predictions_agg"]] |>
    # Generates the groups by the prediction variable and group by the generated group
    dplyr::mutate(group = dplyr::ntile(!!as.name(type), n_groups)) |>
    dplyr::left_join(original_data, by = "id") |>
    dplyr::group_by_at(dplyr::vars("group")) |>
    # Calculates the predicted and observed value for each of the predicted risk groups
    dplyr::group_map(~ {
      out <- outcome_at_horizon(.x[[dependent_variable]], horizon)
      # Estimates the observed risk inside the group at the prediction horizon. The
      # log-log interval is always inside [0, 1]
      km <- survival::survfit(
        survival::Surv(time, status) ~ 1,
        data = data.frame(time = out[["time"]], status = out[["status"]]),
        conf.type = "log-log"
      ) |>
        surv_at(horizon)

      tibble::tibble(
        bin = .y[["group"]],
        predicted = mean(.x[[type]]),
        observed = 1 - km[["surv"]],
        # `summary.survfit` returns the standard error of the survival, whereas
        # `survfit` stores the one of the cumulative hazard
        se_observed = km[["std.err"]],
        ll = 1 - km[["upper"]],
        ul = 1 - km[["lower"]]
      )
    }) |>
    dplyr::bind_rows()
}
