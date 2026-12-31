# Checks against independent calculations made with `survival` and `pROC`
make_surv_data <- function(n = 400, m = 3) {
  set.seed(1)
  d <- data.frame(id = seq_len(n), x = rnorm(n, 1), z = rnorm(n))
  event <- rexp(n, 0.12 * exp(0.5 * d$x + 0.4 * d$z))
  censor <- pmin(rexp(n, 0.08), 12)
  d$time <- pmin(event, censor)
  d$status <- as.numeric(event <= censor)
  d <- d[rep(seq_len(n), m), ]
  d$.imp <- rep(seq_len(m), each = n)
  d$x <- d$x + ifelse(d$id %% 5 == 0, rnorm(n * m, 0, 0.3), 0)
  d$event <- survival::Surv(d$time, d$status)
  d
}

make_model <- function(data, t = 5) {
  mv_model_cox(event ~ 0.7 * x + 0.2 * z, S0 = 0.7, t = t) |>
    calculate_predictions(data) |>
    calculate_predictions_recalibrated_type_1(data) |>
    calculate_predictions_recalibrated_type_2(data)
}

brier_ref <- function(d, p, t) {
  km <- survival::survfit(survival::Surv(time, 1 - status) ~ 1, data = d)
  g <- \(u) vapply(u, \(v) c(1, km$surv)[sum(km$time < v) + 1], numeric(1))
  ev <- d$status == 1 & d$time <= t
  mean(ifelse(ev, (1 - p)^2 / g(d$time), ifelse(d$time > t, p^2 / g(t), 0)))
}

test_that("the horizon must be a positive number", {
  expect_error(mv_model_cox(y ~ x, S0 = 0.9, t = "a"), "must be a single positive")
  expect_error(mv_model_cox(y ~ x, S0 = 0.9, t = -1), "must be a single positive")
})

test_that("results do not depend on the follow-up after the horizon", {
  data <- make_surv_data()
  cut <- data
  cut$event <- survival::Surv(pmin(data$time, 5), data$status * (data$time <= 5))
  a <- make_model(data) |> calculate_harrell_c_index(data)
  b <- make_model(cut) |> calculate_harrell_c_index(cut)
  expect_equal(a$predictions_agg, b$predictions_agg)
  expect_equal(a$results_agg, b$results_agg)
  expect_equal(get_calibration_plot_data_surv(a, data, 4), get_calibration_plot_data_surv(b, cut, 4))
})

test_that("each type of prediction has its own Brier score, weighted for censoring", {
  data <- make_surv_data()
  model <- make_model(data)
  for (type in c("prediction", "prediction_type_1", "prediction_type_2")) {
    model <- calculate_brier_score(model, data, type = type, n_boot = 5, seed = 1)
  }
  # average over the imputations of the score in each of them
  ref <- purrr::map_dbl(c("prediction", "prediction_type_1", "prediction_type_2"), \(type) {
    mean(purrr::map_dbl(1:3, \(j) brier_ref(
      data[data$.imp == j, ], model$predictions_imp[[type]][model$predictions_imp$.imp == j], 5
    )))
  })
  # `psfmi::pool_RR` rounds to seven decimal places
  expect_equal(model$results_agg$estimate, ref, tolerance = 1e-6)
  expect_equal(length(unique(ref)), 3)
})

test_that("type 2 recalibration are the predictions of a Cox model with the linear predictor", {
  data <- make_surv_data(m = 1)
  model <- make_model(data)
  d <- data.frame(time = pmin(data$time, 5), status = data$status * (data$time <= 5), lp = model$predictions_agg$betax)
  fit <- survival::coxph(survival::Surv(time, status) ~ lp, data = d)
  ref <- 1 - as.numeric(summary(survival::survfit(fit, newdata = d), times = 5)$surv)
  expect_equal(model$predictions_agg$prediction_type_2, ref)
})

test_that("without missing values the calibration plot has the Kaplan-Meier interval", {
  data <- make_surv_data(m = 1)
  model <- make_model(data)
  res <- get_calibration_plot_data_surv(model, data, 4)
  sel <- dplyr::ntile(model$predictions_agg$prediction, 4) == 2
  km <- survival::survfit(survival::Surv(time, status) ~ 1, data = data[sel, ], conf.type = "log-log") |>
    summary(times = 5)
  expect_equal(res$observed[2], 1 - km$surv)
  expect_equal(res$se_observed[2], km$std.err)
  # `t` distribution with 99 degrees of freedom instead of the normal one
  expect_equal(c(res$ll[2], res$ul[2]), 1 - c(km$upper, km$lower), tolerance = 0.02)
})

test_that("the groups of the calibration plot are made and pooled by imputation", {
  data <- make_surv_data()
  data$y <- data$status
  model <- mv_model_logreg(y ~ 0.7 * x + 0.2 * z - 1) |> calculate_predictions(data)
  res <- get_calibration_plot_data_prop(model, data, 5)
  ref <- purrr::map_dbl(1:3, \(j) {
    sel <- model$predictions_imp$.imp == j
    mean(data$y[data$.imp == j][dplyr::ntile(model$predictions_imp$prediction[sel], 5) == 4])
  })
  expect_gt(stats::sd(ref), 0)
  expect_equal(res$observed[4], mean(ref))
  expect_equal(
    res$se_observed[4], sqrt(mean(ref * (1 - ref) / 80) + (1 + 1 / 3) * stats::var(ref))
  )
})

test_that("the Wilson interval for multiple imputation", {
  # without variability between imputations it is the usual one
  ref <- stats::prop.test(12, 80, correct = FALSE)$conf.int
  res <- pool_proportion(rep(12 / 80, 5), rep(80, 5))
  expect_equal(unname(res[c("lower", "upper")]), as.numeric(ref))
  # wider with variability, and defined without events
  wider <- pool_proportion(c(10, 12, 14) / 80, rep(80, 3))
  expect_gt(diff(wider[c("lower", "upper")]), diff(res[c("lower", "upper")]))
  zero <- pool_proportion(rep(0, 5), rep(80, 5))
  expect_equal(zero[["lower"]], 0)
  expect_gt(zero[["upper"]], 0)
})

test_that("groups without events have an interval", {
  zero <- pool_km_risk(c(1, 1), c(0, 0), c(50, 50), c(40, 40))
  expect_equal(zero[["est"]], 0)
  expect_false(anyNA(zero))
})

test_that("recalibrated predictions are the average of those of each imputation", {
  data <- make_surv_data()
  model <- make_model(data)
  for (type in c("prediction_type_1", "prediction_type_2")) {
    ref <- tapply(model$predictions_imp[[type]], model$predictions_imp$id, mean)
    expect_equal(model$predictions_agg[[type]], as.numeric(ref))
  }
})

test_that("the variability between imputations is part of the interval of the Brier score", {
  data <- make_surv_data()
  model <- make_model(data) |> calculate_brier_score(data, n_boot = 50, seed = 1)
  imp <- model$results_imp
  expect_equal(nrow(imp), 3)
  expect_equal(model$results_agg$estimate, mean(imp$estimate), tolerance = 1e-6)
  total <- sqrt(mean(imp$se^2) + (1 + 1 / 3) * stats::var(imp$estimate))
  expect_gt(model$results_agg$upper - model$results_agg$lower, 2 * 1.95 * total)
})

test_that("a model validated in a subgroup accepts the complete data", {
  data <- make_surv_data()
  men <- data[data$id <= 200, ]
  model <- make_model(men)
  expect_equal(get_calibration_plot_data_surv(model, data, 4), get_calibration_plot_data_surv(model, men, 4))
})

test_that("the standard error of the AUC is the one of pROC", {
  data <- make_surv_data()
  data$y <- data$status
  model <- mv_model_logreg(y ~ 0.7 * x + 0.2 * z - 1) |>
    calculate_predictions(data) |>
    calculate_auc(data)
  p <- model$predictions_imp$prediction[data$.imp == 1]
  ref <- suppressMessages(pROC::roc(data$y[data$.imp == 1], p))
  expect_equal(model$results_imp$se[1], sqrt(pROC::var(ref)))
})

test_that("models without missing predictors have a confidence interval", {
  data <- make_surv_data(m = 1)
  data <- data[rep(seq_len(nrow(data)), 2), ]
  data$.imp <- rep(1:2, each = 400)
  model <- make_model(data) |> calculate_harrell_c_index(data)
  expect_false(anyNA(model$results_agg[, c("lower", "upper")]))
})

test_that("recalibrating twice does not duplicate the parameters", {
  data <- make_surv_data()
  model <- make_model(data) |> calculate_predictions_recalibrated_type_2(data)
  expect_identical(anyDuplicated(model$recal_parameters$param), 0L)
})

test_that("the forestplot can be a ggplot object", {
  data <- make_surv_data()
  model <- make_model(data) |> calculate_harrell_c_index(data)
  expect_s3_class(
    get_forestplot_data("All", "harrell_c_index", A = model) |> get_forestplot(output = "ggplot"), "ggplot"
  )
})

test_that("the seed gives the same Brier score in a pipe", {
  data <- make_surv_data()
  model <- make_model(data)
  alone <- calculate_brier_score(model, data, type = "prediction_type_2", n_boot = 20, seed = 1)
  piped <- model |>
    calculate_brier_score(data, type = "prediction_type_1", n_boot = 20, seed = 1) |>
    calculate_brier_score(data, type = "prediction_type_2", n_boot = 20, seed = 1)
  expect_identical(alone$results_agg, piped$results_agg[2, ])
})
