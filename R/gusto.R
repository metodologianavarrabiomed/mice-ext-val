#' An example of the GUSTO-I W region dataset extracted from the book 'Clinical Prediction Models', see references. We have inserted missing values to the dataset in order to be used as an example for this package.
#'
#' @format A data frame with nine variables:
#' \describe{
#' \item{\code{sho}}{Shock: Killip class 3/4 vs. 1/2}
#' \item{\code{a65}}{If the patient is older than 65 years old}
#' \item{\code{dia}}{Diagnosed diabetes}
#' \item{\code{hig}}{Categorized for high risk of Anterior Infart Location or Prevous Myocardial Infarction}
#' \item{\code{hyp}}{Hypotension: Systolic Blood Pressure < 100 mmHg}
#' \item{\code{hrt}}{Heart rate: Pulse>80 (Tachycardia)}
#' \item{\code{ttr}}{Time to relief of chest pain > 1h}
#' \item{\code{day30}}{30 day mortality}
#' \item{\code{sex}}{Gender}
#' }
#'
#' @docType data
#' @keywords dataset
#' @name gusto
#' @usage data(gusto)
#' @format a dataset with 2188 rows and 9 variables
#'
#' @source Patients of the West region (region 1) of the GUSTO-I trial. The complete anonymized
#' data of the trial (40830 patients) are distributed in the R package 'predtools' with a GPL
#' license, <https://CRAN.R-project.org/package=predtools>.
#'
#' @references The GUSTO Investigators (1993). An international randomized trial comparing four
#' thrombolytic strategies for acute myocardial infarction. The New England Journal of Medicine,
#' 329(10), 673-682. https://doi.org/10.1056/NEJM199309023291001
#'
#' Steyerberg, E.W. (2019). Updating for a New Setting. In: Clinical Prediction Models. Statistics for Biology and Health. Springer, Cham. https://doi.org/10.1007/978-3-030-16399-0_20
"gusto"
