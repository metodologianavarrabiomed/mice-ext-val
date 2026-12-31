#' calculate the brier score for the given model
#'
#' @description
#' The Brier Score is calculated using the formula \deqn{BS=\frac{1}{n}\sum_{t=1}^n{(f_t - o_t)^2}} where \eqn{n} is the population size, \eqn{f_t} is the predictions for the row \eqn{t} and \eqn{o_t} is the dichotomous observation for the row \eqn{t}.
#'
#' For a logistic regression model the outcome is dichotomous; if it is a `Surv` object its status is used. For a Cox model the outcome is the event status at the prediction horizon `t` of the model, and subjects censored before `t` are handled with inverse probability of censoring weights (Graf et al., 1999). When there is no censoring before `t` this is the formula above.
#'
#' The score is calculated in each imputed dataset and pooled with Rubin's rules, as recommended by Wood et al. (2015); the score of the predictions averaged over the imputations can overestimate the performance. The standard error in each imputed dataset is obtained by bootstrap, with the same resamples of subjects in all of them.
#'
#' @param model Model generated with [mv_model_cox()] or [mv_model_logreg()]. Needs the expected prediction parameter already calculated in the model. To generate the predictions you must use the function/s [calculate_predictions()], [calculate_predictions_recalibrated_type_1()] or [calculate_predictions_recalibrated_type_2()]
#' @param data Data for what the observed predictions will be calculated.
#' @param type Type of the predictions that the calibration plot data should be generated from: `"prediction"`, `"prediction_type_1"` or `"prediction_type_2"`
#' @param n_boot number of bootstrap resamples to calculate the standard error of the Brier score.
#' @param seed random seed generator
#'
#' @return The `model` with the Brier score of each imputation in `results_imp` and the pooled one in `results_agg`.
#'
#' @references
#' Wood AM, Royston P, White IR (2015). The estimation and use of predictions for the assessment of model performance using large samples with multiply imputed data. Biometrical Journal, 57(4), 614-632.
#'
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
  # In a pipe the previous steps are evaluated when `model` is used. They must be
  # evaluated before the seed is set, or they would modify the random numbers
  force(model)
  force(data)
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
  surv <- methods::is(model, "cox")
  brier_data <- get_validation_data(model, data, type, surv)
  t <- attr(brier_data, "t")
  brier_data <- split(brier_data, brier_data[[".imp"]])
  # same order of the subjects in every imputation, to share the resamples
  brier_data <- lapply(brier_data, \(x) x[order(x[["id"]]), ])

  get_weights <- \(x) if (surv) ipc_weights(x[["time"]], x[["status"]], t) else rep(1, nrow(x))
  error <- vapply(brier_data, \(x) (x[["pred"]] - x[["status"]])^2, numeric(nrow(brier_data[[1]])))
  weights <- vapply(brier_data, get_weights, numeric(nrow(error)))
  bs_imp <- colMeans(weights * error)

  # The weights only depend on the outcome, that usually is the same in all the
  # imputations
  outcome <- lapply(brier_data, \(x) x[, intersect(c("time", "status"), names(x)), drop = FALSE])
  same_outcome <- all(vapply(outcome, \(x) isTRUE(all.equal(x, outcome[[1]], check.attributes = FALSE)), logical(1)))
  boot_bs <- vapply(seq_len(n_boot), \(b) {
    idx <- sample.int(nrow(error), replace = TRUE)
    w <- if (same_outcome) {
      get_weights(outcome[[1]][idx, , drop = FALSE])
    } else {
      vapply(outcome, \(x) get_weights(x[idx, , drop = FALSE]), numeric(nrow(error)))
    }
    colMeans(w * error[idx, , drop = FALSE])
  }, numeric(ncol(error)))
  se_imp <- apply(matrix(boot_bs, nrow = ncol(error)), 1, stats::sd)

  # assign variable in the model --------------------------------------------
  pooled <- pool_estimates(unname(bs_imp), se_imp, n = nrow(error))
  res <- c(
    "Estimate" = pooled[["Estimate"]],
    "95% CI L" = max(0, pooled[["95% CI L"]]),
    "95% CI U" = pooled[["95% CI U"]],
    "P-val" = NA_real_
  )
  result_name <- sub("prediction", "brier_score", type)

  results_imp <- model[["results_imp"]]
  if (!is.null(results_imp)) {
    results_imp <- results_imp |> dplyr::filter(.data[["name"]] != result_name)
  }
  model[["results_imp"]] <- dplyr::bind_rows(
    results_imp,
    tibble::tibble(
      name = result_name,
      .imp = unique(data[[".imp"]])[match(names(brier_data), as.character(unique(data[[".imp"]])))],
      estimate = unname(bs_imp), se = se_imp
    )
  )

  results_agg <- model[["results_agg"]]
  if (!is.null(results_agg)) {
    results_agg <- results_agg |> dplyr::filter(.data[["name"]] != result_name)
  }

  model[["results_agg"]] <- dplyr::bind_rows(
    results_agg,
    tibble::tibble(
      name = result_name,
      estimate = res[["Estimate"]],
      lower = res[["95% CI L"]],
      upper = res[["95% CI U"]],
      p_val = res[["P-val"]]
    )
  )

  return(model)
}
