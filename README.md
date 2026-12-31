# MiceExtVal

External validation is a necessary step before a prediction model is used in practice. Many models have never been evaluated outside the population in which they were developed, so that their performance in other settings is unknown.

The data available for an external validation often come from electronic health records and have missing values. Multiple imputation is one of the recommended methods to handle them, but it turns every step of the validation into a set of analyses whose results have to be combined.

`MiceExtVal` provides a workflow to externally validate published logistic regression and Cox models in multiply imputed data, with a common syntax for both types of models. The performance is evaluated in each imputed dataset and the results are pooled. The package calculates discrimination, calibration and Brier score, recalibrates the models to the new population, and compares several models or strata.

```mermaid
flowchart LR
data[(fa:fa-database multiple imputed data)] --> a1(fa:fa-chart-simple analysis dataset 1)
data --> adots(...)
data --> an(fa:fa-chart-simple analysis dataset n)
a1 --> res1(fa:fa-magnifying-glass results analysis 1)
adots --> res2(...)
an --> resn(fa:fa-magnifying-glass results analysis n)
res1 --> total_results(fa:fa-layer-group aggregated results)
res2 --> total_results
resn --> total_results
total_results --> cal_plot(calibration plot)
total_results --> c_index(c index forestplot)
```

If you need information on how the package works we recommend you to read the documentation available in our [webpage](https://metodologianavarrabiomed.github.io/mice-ext-val)

## Installation

You can install the development version of `MiceExtVal` from [GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("metodologianavarrabiomed/mice-ext-val")

# alternatively you can use the `pak` package
# install.packages("pak")
pak::pkg_install("metodologianavarrabiomed/mice-ext-val")
```
