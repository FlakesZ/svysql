#' A small made-up survey
#'
#' Simulated data for the examples and tests. It does **not** describe any real
#' population. It imitates a stratified sample of clusters (towns) with unequal
#' weights. The script is in `data-raw/toy_survey.R` in the source repository.
#'
#' @format A data frame with 480 rows and 11 columns:
#' \describe{
#'   \item{stratum}{Stratum, `"north"`, `"centre"`, `"south"` or `"coast"`.}
#'   \item{town}{Primary sampling unit. The numbering restarts at 1 in each
#'     stratum, so designs need `nest = TRUE`.}
#'   \item{n_towns}{Number of towns in the stratum in the (made-up) population.}
#'   \item{weight}{Sampling weight.}
#'   \item{age_group}{`"15-29"`, `"30-59"` or `"60+"`.}
#'   \item{employed}{`TRUE` or `FALSE`.}
#'   \item{transport}{Main transport, a category with some missing values.}
#'   \item{income}{Monthly income, with some missing values.}
#'   \item{food}{Monthly spending on food.}
#'   \item{rooms}{Rooms in the home.}
#'   \item{members}{People in the home.}
#' }
"toy_survey"
