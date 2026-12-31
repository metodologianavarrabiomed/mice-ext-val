# MiceExtVal 1.1.0

This version changes numerical results. Analyses made with previous versions should be
run again.

## Corrected errors

* `calculate_brier_score()` used the original predictions for every `type`, so that the
  scores of the recalibrated predictions were those of the original model (only in
  version 1.0.0).
* `calculate_brier_score()` counted the subjects censored before the horizon as
  non-events. For Cox models the score is now weighted by the inverse probability of
  censoring (Graf et al., 1999).
* The `seed` of `calculate_brier_score()` did not make the result reproducible when the
  function was chained with another one that also generates random numbers.
* `calculate_auc()` divided the standard error by `sqrt(n)` twice. The confidence interval
  only reflected the variability between imputations.
* Type 2 recalibration of Cox models used the survival at the mean of the linear predictor
  as baseline survival. It is now the survival for a linear predictor of 0.
* `get_calibration_plot_data_surv()` used the standard error of the cumulative hazard as if
  it were the one of the survival.
* The AUC and the C-index had a `NaN` confidence interval if the predictors had no missing
  values.
* Recalibrating a model twice duplicated its `recal_parameters`.
* The default `type` of `get_calibration_plot_data_*()` and
  `get_stratified_calibration_plot_*()` was not a valid value.

## Pooling of the results

The performance is evaluated in each imputed dataset and then pooled, as recommended by
Wood et al. (2015), <https://doi.org/10.1002/bimj.201400004>. Before, the Brier score and
the calibration plots used the predictions averaged over the imputations, which can
overestimate the performance.

* `calculate_brier_score()` calculates the score and its bootstrap standard error in each
  imputed dataset and pools them with Rubin's rules. The scores of each imputation are
  stored in `results_imp`.
* `get_calibration_plot_data_prop()` and `get_calibration_plot_data_surv()` make the groups
  of risk and estimate the observed risks in each imputed dataset. Proportions have a Wilson
  interval for multiple imputation (Lott and Reiter, 2020). Kaplan-Meier estimates are pooled
  after a complementary log-log transformation (Marshall et al., 2009).
* The recalibrated predictions of each imputation are stored in `predictions_imp`. Those in
  `predictions_agg` are their average.

## New features

* `mv_model_cox()` has an argument `t` with the prediction horizon. Discrimination,
  calibration, Brier score and recalibration are evaluated at `t`. Without it the last
  observed time is used, as before, with a message.
* `get_forestplot()` has an argument `output`. With `"ggplot"` it returns a `ggplot2` object.

## Data and documentation

* The `framingham` data have been removed. They are the BioLINCC teaching data, which are not
  suitable for publication purposes, and the model was derived in the same cohort.
* The vignette with a survival outcome validates two models for breast cancer, developed in
  the Rotterdam data and validated in the GBSG data of the `survival` package. The previous
  one compared predictions at 10 years with a follow-up of 24 years.
* The vignette with a dichotomous outcome has been updated to the new results.
* The documentation of `gusto` gives the source of the data and the reference of the trial.

## Other

* The license is GPL-3 (before, CC BY 4.0).
* The package needs R 4.3 or later (before, 4.4) and no longer imports `rsample`.
