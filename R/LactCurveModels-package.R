#' LactCurveModels: Lactation Curve Model Fitting for Dairy Animals
#'
#' Fits up to 20 nonlinear lactation curve models to daily milk yield data
#' from one or more dairy animals.  For each animal the package produces:
#' \itemize{
#'   \item Four CSV tables (parameter estimates, actual vs predicted values,
#'     residuals, and a goodness-of-fit summary).
#'   \item Fifteen diagnostic figures (model overlays, ranked panels, residual
#'     diagnostics, bubble charts, bar charts for R-squared (R2), Root Mean
#'     Square Error (RMSE), Akaike Information Criterion (AIC), Bayesian
#'     Information Criterion (BIC), Durbin-Watson (DW) statistic, correlation
#'     heatmap, and peak-yield charts).
#' }
#' When multiple animals are analysed, three additional combined cross-animal
#' outputs are produced: an R2 comparison figure, an RMSE comparison figure,
#' and a best-model overlay figure, plus combined CSV tables.
#'
#' @section Quick start:
#'
#' \strong{Note:} \code{out_dir} must always be supplied — choose any folder
#' on your system where you want results saved.
#'
#' \preformatted{
#' library(LactCurveModels)
#'
#' # All animals, all 20 models
#' results <- run_lactation_analysis(
#'   input_csv_path = "path/to/mydata.csv",
#'   out_dir        = "path/to/results"
#' )
#'
#' # Selected animals and models
#' results <- run_lactation_analysis(
#'   input_csv_path   = "path/to/mydata.csv",
#'   selected_models  = c("Wood_1967", "Wilmink_k005", "Ali_Schaeffer"),
#'   selected_animals = c("Animal_A", "Animal_B"),
#'   out_dir          = "path/to/results"
#' )
#' }
#'
#' @section Input CSV format:
#' The CSV file must contain exactly three columns:
#' \describe{
#'   \item{\code{animal_id}}{Character identifier for each animal.}
#'   \item{\code{dim}}{Integer fortnightly time index (1 to 20).}
#'   \item{\code{dmy}}{Numeric daily milk yield (kg/day).}
#' }
#'
"_PACKAGE"
