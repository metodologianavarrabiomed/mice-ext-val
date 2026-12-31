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
  ref <- purrr::map_dbl(
    c("prediction", "prediction_type_1", "prediction_type_2"),
    ~ brier_ref(data[data$.imp == 1, ], model$predictions_agg[[.x]], 5)
  )
  expect_equal(model$results_agg$estimate, ref)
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

test_that("intervals of the calibration plot are those of the Kaplan-Meier estimator", {
  data <- make_surv_data()
  model <- make_model(data)
  res <- get_calibration_plot_data_surv(model, data, 4)
  sel <- dplyr::ntile(model$predictions_agg$prediction, 4) == 2
  km <- survival::survfit(survival::Surv(time, status) ~ 1, data = data[data$.imp == 1, ][sel, ], conf.type = "log-log") |>
    summary(times = 5)
  expect_equal(unlist(res[2, c("observed", "ll", "ul")], use.names = FALSE), 1 - c(km$surv, km$upper, km$lower))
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
