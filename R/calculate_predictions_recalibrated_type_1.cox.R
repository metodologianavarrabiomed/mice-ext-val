#' @title
#' Calculates the type 1 recalibrated predictions
#'
#' @description
#' Using the function [get_recalibrate_param_type_1_cox()] calculates the recalibration parameters in each of the imputed datasets stored in `data`. With all the parameters estimated aggregates them and calculates the recalibrated predictions of each imputation with these aggregated parameters. The predictions in `predictions_agg` are their average over the imputations.
#'
#' @param model Model generated with [mv_model_cox()]. Needs the `prediction_agg` and `predictions_imp` parameters of the model, to generate it, the function [calculate_predictions()] must be executed over the model.
#' @param data External validation data. Multiple imputation dataset in long format.
#' @param .progress `TRUE` to render the progress bar `FALSE` otherwise.
#'
#' @return A model with the parameter `prediction_type_1` added to `predictions_imp` and `predictions_agg`, and the parameter `alpha` stored in `recal_parameters`
#'
#'    * `predictions_imp` and `predictions_agg`: store now a new variable `prediction_type_1`
#'    * `alpha`: stored in `recal_parameters` and contains the \eqn{\alpha} recalibration parameter.
#'
#' @exportS3Method calculate_predictions_recalibrated_type_1 cox
#'
#' @examples
#' set.seed(123)
#'
#' model <- mv_model_cox(
#'   formula = event ~ 0.5 * (x - 1) + 0.3 * (z - 2),
#'   S0 = 0.98765
#' )
#'
#' data <- data.frame(
#'   .imp = c(1, 1, 1, 2, 2, 2, 3, 3, 3),
#'   id = c(1, 2, 3, 1, 2, 3, 1, 2, 3),
#'   x = rnorm(9, 1, 0.25),
#'   z = rnorm(9, 2, 0.75),
#'   event = survival::Surv(rpois(9, 5), rbinom(n = 9, size = 1, prob = 0.5))
#' )
#'
#' model |>
#'   calculate_predictions(data) |>
#'   calculate_predictions_recalibrated_type_1(data)
calculate_predictions_recalibrated_type_1.cox <- function(model, data, .progress = FALSE) {
  error_message <- get_error_message_calculate_recalibrated(model, data)
  if (!is.null(error_message)) cli::cli_abort(error_message)

  # Progress bar code
  if (.progress) {
    env <- rlang::env()
    cli::cli_progress_step("calculating type 1 recalibration parameters", spinner = TRUE, .envir = env)
  }

  # Obtain the `alpha` value
  alpha <- data |>
    dplyr::group_by_at(dplyr::vars(".imp")) |>
    dplyr::group_map(~ {
      # Progress bar code
      if (.progress) {
        cli::cli_progress_update(.envir = env)
      }

      # Obtains the data of the event variable
      survival_data <- outcome_at_horizon(.x[[all.vars(model[["formula"]])[1]]], model[["t"]])
      survival_predictions <- 1 - model[["predictions_imp"]] |>
        dplyr::filter(.imp == .y[[".imp"]]) |>
        dplyr::pull(prediction)

      # Calculates the `alpha` parameter value
      get_recalibrate_param_type_1_cox(
        time = survival_data[["time"]],
        event = survival_data[["status"]],
        survival_predictions = survival_predictions,
        t = survival_data[["t"]]
      )
    }) |>
    dplyr::bind_rows() |>
    dplyr::pull("alpha") |>
    mean() # Aggregates the results, no rubin rules here

  # Progress bar code
  if (.progress) {
    cli::cli_progress_done(.envir = env)
    cli::cli_progress_step("recalibrating predictions with type 1 recalibration", .envir = env)
  }

  model[["recal_parameters"]] <- update_recal_parameters(
    model[["recal_parameters"]],
    param = "alpha",
    value = alpha
  )

  # Calculates the recalibrated type 1 predictions
  model <- add_recalibrated_predictions(model, "prediction_type_1", \(x) 1 - exp(-exp(alpha + log(-log(1 - x[["prediction"]])))))

  if (.progress) {
    cli::cli_progress_done(.envir = env)
  }

  return(model)
}
