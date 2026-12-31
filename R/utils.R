#' Follow-up time and status at the prediction horizon
#'
#' The predictions of a Cox model refer to a fixed time horizon `t`, thus every
#' performance measure must be evaluated at that time. The follow-up is
#' administratively censored at `t`: events observed afterwards are not events for
#' the model. If the model has no horizon defined (`t = NULL`) the last observed
#' time is used.
#'
#' @param surv `Surv` object with the observed outcome
#' @param t prediction horizon or `NULL`
#'
#' @return a `list` with `time`, `status` and `t`
#'
#' @noRd
#' @keywords internal
outcome_at_horizon <- function(surv, t = NULL) {
  time <- as.numeric(surv[, "time"])
  status <- as.numeric(surv[, "status"])
  if (is.null(t)) t <- max(time)

  list(
    time = pmin(time, t),
    status = as.numeric(status == 1 & time <= t),
    t = t
  )
}

#' Survival estimated at time `t` from a `survfit` object
#'
#' @noRd
#' @keywords internal
surv_at <- function(fit, t) {
  summary(fit, times = t, extend = TRUE)
}

#' Inverse probability of censoring weights
#'
#' Subjects censored before the horizon have zero weight, the others are weighted
#' by the inverse of the Kaplan-Meier estimate of the probability of remaining
#' uncensored just before their time (Graf et al., 1999). When nobody is censored
#' before the horizon all the weights are one.
#'
#' @noRd
#' @keywords internal
ipc_weights <- function(time, status, t) {
  km <- survival::survfit(survival::Surv(time, 1 - status) ~ 1)
  g <- stats::stepfun(km[["time"]], c(1, km[["surv"]]), right = TRUE)
  ifelse(status == 1 | time >= t, 1 / g(time), 0)
}

#' Adds or replaces the recalibration parameters of a model
#'
#' @noRd
#' @keywords internal
update_recal_parameters <- function(recal_parameters, param, value) {
  if (!is.null(recal_parameters)) {
    recal_parameters <- recal_parameters[!recal_parameters[["param"]] %in% param, ]
  }
  dplyr::bind_rows(recal_parameters, tibble::tibble(param = param, value = value))
}

#' Pools an estimate with Rubin's rules
#'
#' `psfmi::pool_RR` is not defined when the estimates are the same in all the
#' imputations, e.g. if the predictors of the model have no missing values. In that
#' case there is no variability between imputations and the interval is the one of a
#' complete dataset.
#'
#' @noRd
#' @keywords internal
pool_estimates <- function(est, se, n) {
  if (length(est) > 1 && !isTRUE(stats::var(est) <= .Machine$double.eps)) {
    return(psfmi::pool_RR(est = est, se = se, n = n, k = 1))
  }
  se <- sqrt(mean(se^2))
  q <- stats::qt(0.975, n - 1)
  c(
    "Estimate" = est[[1]], "95% CI L" = est[[1]] - q * se, "95% CI U" = est[[1]] + q * se,
    "P-val" = 2 * stats::pt(-abs(est[[1]] / se), n - 1)
  )
}

#' Applies a recalibration to the predictions of every imputation
#'
#' The recalibrated model has a single set of parameters. It is applied to the linear
#' predictor of each patient in each imputation, and the aggregated predictions are the
#' average over the imputations, as those of the original model.
#'
#' @param model `MiceExtVal` model
#' @param name name of the variable with the recalibrated predictions
#' @param fn function of `predictions_imp` that returns the recalibrated predictions
#'
#' @noRd
#' @keywords internal
add_recalibrated_predictions <- function(model, name, fn) {
  model[["predictions_imp"]][[name]] <- fn(model[["predictions_imp"]])
  agg <- tapply(model[["predictions_imp"]][[name]], model[["predictions_imp"]][["id"]], mean)
  model[["predictions_agg"]][[name]] <- as.numeric(agg[as.character(model[["predictions_agg"]][["id"]])])
  model
}

#' Predictions and observed outcome of each imputation
#'
#' @return a `data.frame` with `.imp`, `id`, `pred` and the outcome (`time` and `status`,
#'   at the prediction horizon if the outcome is evaluated as survival, and only `status`
#'   otherwise). The horizon is stored in the attribute `t`.
#'
#' @noRd
#' @keywords internal
get_validation_data <- function(model, data, type, surv) {
  outcome <- data[[all.vars(model[["formula"]])[1]]]
  observed <- data.frame(.imp = data[[".imp"]], id = data[["id"]])
  t <- NULL
  if (surv) {
    # subjects of `data` outside the validation of the model do not define its horizon
    in_model <- data[["id"]] %in% model[["predictions_imp"]][["id"]]
    t <- outcome_at_horizon(outcome[in_model, ], model[["t"]])[["t"]]
    out <- outcome_at_horizon(outcome, t)
    observed[["time"]] <- out[["time"]]
    observed[["status"]] <- out[["status"]]
  } else {
    observed[["status"]] <- if (methods::is(outcome, "Surv")) as.numeric(outcome[, "status"]) else outcome
  }
  predictions <- model[["predictions_imp"]][, c(".imp", "id", type)]
  names(predictions)[3] <- "pred"
  res <- as.data.frame(dplyr::inner_join(predictions, observed, by = c(".imp", "id")))
  attr(res, "t") <- t
  res
}

#' Wilson interval of a proportion estimated in several imputations
#'
#' Wilson interval for multiply imputed data (Lott and Reiter, 2020): the solutions of
#' \eqn{(P - \bar{p})^2 = t^2 (1 + r) P (1 - P) / n}, where \eqn{r} is the relative
#' increase in variance due to the missing data. It is always inside the range 0 to 1.
#' Without variability between imputations it is the usual Wilson interval.
#'
#' @param p proportion in each imputation
#' @param n number of subjects in each imputation
#'
#' @noRd
#' @keywords internal
pool_proportion <- function(p, n) {
  m <- length(p)
  n <- mean(n)
  est <- mean(p)
  within <- mean(p * (1 - p) / n)
  between <- if (m > 1) stats::var(p) else 0
  # proportions of 0 and 1 in different imputations: there is no information
  if (within == 0 && between > 0) {
    return(c(est = est, se = NA_real_, lower = 0, upper = 1))
  }
  r <- if (between > 0) (1 + 1 / m) * between / within else 0
  df <- if (r > 0) (m - 1) * (1 + 1 / r)^2 else Inf
  k <- stats::qt(0.975, df)^2 * (1 + r) / n
  half <- sqrt(k * est * (1 - est) + k^2 / 4)
  c(
    est = est, se = sqrt(within * (1 + r)),
    lower = max(0, (est + k / 2 - half) / (1 + k)), upper = min(1, (est + k / 2 + half) / (1 + k))
  )
}

#' Risk estimated by Kaplan-Meier in several imputations
#'
#' Rubin's rules after the complementary log-log transformation of the survival
#' (Marshall et al., 2009). The transformation does not exist when the survival is 0 or 1
#' in any of the imputations. Then the risks are pooled as proportions of the subjects
#' whose status at the horizon is known.
#'
#' @param surv survival in each imputation
#' @param se standard error of `surv`
#' @param n number of subjects in each imputation
#' @param n_known number of subjects with known status at the horizon
#'
#' @noRd
#' @keywords internal
pool_km_risk <- function(surv, se, n, n_known) {
  if (any(surv <= 0 | surv >= 1)) {
    return(pool_proportion(1 - surv, n_known))
  }
  theta <- log(-log(surv))
  pooled <- pool_estimates(theta, se / abs(surv * log(surv)), n = mean(n))
  risk <- 1 - exp(-exp(pooled[c("Estimate", "95% CI L", "95% CI U")]))
  m <- length(surv)
  between <- if (m > 1) stats::var(surv) else 0
  c(
    est = risk[[1]], se = sqrt(mean(se^2) + (1 + 1 / m) * between),
    lower = risk[[2]], upper = risk[[3]]
  )
}
