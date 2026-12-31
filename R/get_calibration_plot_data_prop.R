#' @title
#' Generates the data needed for the calibration plot
#'
#' @description
#' Generates the data needed for the calibration plot. In each imputed dataset the subjects are divided into `n_groups` groups by their predicted risk, and the mean predicted risk and the observed risk of each group are calculated. Then the results of each group are pooled over the imputations (Wood et al., 2015). The observed risk is the proportion of events, with a Wilson confidence interval for multiply imputed data (Lott and Reiter, 2020).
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
#' @references
#' Wood AM, Royston P, White IR (2015). The estimation and use of predictions for the assessment of model performance using large samples with multiply imputed data. Biometrical Journal, 57(4), 614-632.
#'
#' Lott A, Reiter JP (2020). Wilson confidence intervals for binomial proportions with multiple imputation for missing data. The American Statistician, 74(2), 109-115.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' model |>
#'   get_calibration_plot_data_surv(data = test_data, n_groups = 10, type = "prediction")
#' }
get_calibration_plot_data_prop <- function(model, data, n_groups, type = "prediction") {
  is_dichotomous <- \(x) is.numeric(x) && length(unique(x)) == 2
  error_message <- NULL
  if (!methods::is(model, "MiceExtVal")) {
    error_message <- c(error_message, "*" = cli::format_error("{.arg model} must be {.cls MiceExtVal}"))
  }

  # assertions --------------------------------------------------------------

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

  if (methods::is(model, "logreg")) {
    if (!methods::is(data[[dependent_variable]], "numeric") && !methods::is(data[[dependent_variable]], "Surv")) {
      error_message <- c(error_message, "*" = cli::format_error("the dependent variable {.var {dependent_variable}} must be {.cls {c('Surv', 'numeric')}} and dichotomous"))
    } else if (!methods::is(data[[dependent_variable]], "Surv") && !is_dichotomous(data[[dependent_variable]])) {
      error_message <- c(error_message, "*" = cli::format_error("the dependent variable {.var {dependent_variable}} must be {.cls {c('Surv', 'numeric')}} and dichotomous"))
    }
  } else if (methods::is(model, "cox")) {
    if (!methods::is(data[[dependent_variable]], "Surv")) {
      error_message <- c(error_message, "*" = cli::format_error("the dependent variable {.var {dependent_variable}} must be {.cls Surv}"))
    }
  }

  if (!is.null(error_message)) cli::cli_abort(error_message)

  # calculate calibration plot data -----------------------------------------
  get_validation_data(model, data, type, surv = FALSE) |>
    # Groups by predicted risk within each imputation
    dplyr::group_by_at(".imp") |>
    dplyr::mutate(bin = dplyr::ntile(.data[["pred"]], n_groups)) |>
    dplyr::group_by_at(c("bin", ".imp")) |>
    dplyr::summarise(
      predicted = mean(.data[["pred"]]), p = mean(.data[["status"]]), n = dplyr::n(),
      .groups = "drop"
    ) |>
    # Pools the results of each group
    dplyr::group_by_at("bin") |>
    dplyr::group_map(~ {
      pooled <- pool_proportion(.x[["p"]], .x[["n"]])
      tibble::tibble(
        bin = .y[["bin"]],
        predicted = mean(.x[["predicted"]]),
        observed = pooled[["est"]],
        se_observed = pooled[["se"]],
        ll = pooled[["lower"]],
        ul = pooled[["upper"]]
      )
    }) |>
    dplyr::bind_rows()
}
