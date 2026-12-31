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
  if (!isTRUE(stats::var(est) <= .Machine$double.eps) && length(est) > 1) {
    return(psfmi::pool_RR(est = est, se = se, n = n, k = 1))
  }
  se <- sqrt(mean(se^2))
  q <- stats::qt(0.975, n - 1)
  c(
    "Estimate" = est[[1]], "95% CI L" = est[[1]] - q * se, "95% CI U" = est[[1]] + q * se,
    "P-val" = 2 * stats::pt(-abs(est[[1]] / se), n - 1)
  )
}
