# =============================================================================
# tables.R
# Functions that build, print, and save result tables.
#   create_parameter_table()     -- parameter estimates + SEs
#   create_predictions_table()   -- actual vs predicted values
#   create_residuals_table()     -- residuals per model
#   print_results()              -- console summary + returns metrics df
#   print_formatted_tables()     -- formatted console print of all tables
#   write_tables_to_csv()        -- save four CSV files
# =============================================================================

#' @importFrom utils capture.output
NULL

# -----------------------------------------------------------------------------
#' Build a wide parameter-estimates table
#'
#' @param model_fits Named list returned by \code{fit_lactation_models()}.
#'
#' @return A data frame with one row per model, columns Model, Param_1 ...
#'   Param_n, SE_1 ... SE_n.
#' @keywords internal
create_parameter_table <- function(model_fits) {
  all_params <- list(); all_ses <- list()
  for (mn in names(model_fits)) {
    params <- coef(model_fits[[mn]]$model)
    se     <- model_fits[[mn]]$std_errors
    if (is.null(se) || length(se) != length(params)) {
      se <- rep(NA_real_, length(params)); names(se) <- names(params)
    }
    all_params[[mn]] <- params; all_ses[[mn]] <- se
  }
  max_p        <- max(sapply(all_params, length))
  param_matrix <- matrix(NA_real_, nrow = length(all_params), ncol = max_p)
  se_matrix    <- matrix(NA_real_, nrow = length(all_ses),    ncol = max_p)
  for (i in seq_along(all_params)) {
    param_matrix[i, 1:length(all_params[[i]])] <- all_params[[i]]
    se_matrix[i,    1:length(all_ses[[i]])]    <- all_ses[[i]]
  }
  df <- data.frame(Model = names(all_params), param_matrix, se_matrix)
  colnames(df) <- c("Model", paste0("Param_", 1:max_p), paste0("SE_", 1:max_p))
  return(df)
}

# -----------------------------------------------------------------------------
#' Build an actual-vs-predicted table
#'
#' @param data       Data frame with columns \code{x} and \code{y}.
#' @param model_fits Named list returned by \code{fit_lactation_models()}.
#'
#' @return A data frame with columns Days, Actual, and one \code{<Model>_Pred}
#'   column per fitted model.
#' @keywords internal
create_predictions_table <- function(data, model_fits) {
  df <- data.frame(Days = data$x, Actual = data$y)
  for (mn in names(model_fits))
    df[[paste0(mn, "_Pred")]] <- model_fits[[mn]]$predictions
  return(df)
}

# -----------------------------------------------------------------------------
#' Build a residuals table (predicted minus actual)
#'
#' @param data       Data frame with columns \code{x} and \code{y}.
#' @param model_fits Named list returned by \code{fit_lactation_models()}.
#'
#' @return A data frame with column Days and one residual column per model.
#' @keywords internal
create_residuals_table <- function(data, model_fits) {
  df <- data.frame(Days = data$x)
  for (mn in names(model_fits))
    df[[mn]] <- model_fits[[mn]]$predictions - data$y
  return(df)
}

# -----------------------------------------------------------------------------
#' Print per-model results to the console and return a summary data frame
#'
#' @param model_fits Named list returned by \code{fit_lactation_models()}.
#'
#' @return A data frame with one row per model and columns Model, R_squared,
#'   Adj_R_squared, AIC, BIC, RMSE, Durbin_Watson.
#' @keywords internal
print_results <- function(model_fits) {
  summary_metrics <- data.frame(
    Model = character(), R_squared = numeric(), Adj_R_squared = numeric(),
    AIC = numeric(), BIC = numeric(), RMSE = numeric(),
    Durbin_Watson = numeric(), stringsAsFactors = FALSE)
  for (mn in names(model_fits)) {
    message("\n=== Results for ", mn, " ===")
    message("Parameters:")
    message(paste(capture.output(print(coef(model_fits[[mn]]$model))), collapse = "\n"))
    message("Standard Errors:")
    message(paste(capture.output(print(model_fits[[mn]]$std_errors)), collapse = "\n"))
    message("Metrics:")
    message(paste(capture.output(print(unlist(model_fits[[mn]]$metrics))), collapse = "\n"))
    m <- model_fits[[mn]]$metrics
    summary_metrics <- rbind(summary_metrics,
      data.frame(Model = mn, R_squared = m$R_squared,
                 Adj_R_squared = m$adj_R_squared, AIC = m$AIC,
                 BIC = m$BIC, RMSE = m$RMSE, Durbin_Watson = m$Durbin_Watson))
  }
  message("\n=== Summary of All Models ===")
  message(paste(capture.output(print(summary_metrics, row.names = FALSE)), collapse = "\n"))
  return(summary_metrics)
}

# -----------------------------------------------------------------------------
#' Print all four result tables to the console in formatted form
#'
#' @param param_table          Output of \code{create_parameter_table()}.
#' @param pred_table           Output of \code{create_predictions_table()}.
#' @param resid_table          Output of \code{create_residuals_table()}.
#' @param summary_metrics_table Output of \code{print_results()}.
#'
#' @return Invisibly returns NULL (called for side effects).
#' @keywords internal
print_formatted_tables <- function(param_table, pred_table,
                                   resid_table, summary_metrics_table) {
  message("\n=== Parameter Estimates and Standard Errors ===")
  message(paste(capture.output(print(format(param_table, digits = 4, scientific = FALSE), row.names = FALSE)), collapse = "\n"))
  message("\n=== Actual and Predicted Values ===")
  message(paste(capture.output(print(format(pred_table,  digits = 4, scientific = FALSE), row.names = FALSE)), collapse = "\n"))
  message("\n=== Residuals (Predicted - Actual) ===")
  message(paste(capture.output(print(format(resid_table, digits = 4, scientific = FALSE), row.names = FALSE)), collapse = "\n"))
  message("\n=== Summary Metrics of All Models ===")
  message(paste(capture.output(print(format(summary_metrics_table, digits = 4, scientific = FALSE), row.names = FALSE)), collapse = "\n"))
  invisible(NULL)
}

# -----------------------------------------------------------------------------
#' Write the four result tables to CSV files
#'
#' @param param_table           Output of \code{create_parameter_table()}.
#' @param pred_table            Output of \code{create_predictions_table()}.
#' @param resid_table           Output of \code{create_residuals_table()}.
#' @param summary_metrics_table Output of \code{print_results()}.
#' @param prefix                Character string prepended to every file name
#'   (include trailing path separator + animal ID, e.g.
#'   \code{file.path(tempdir(), "Animal_A", "Animal_A_")}).
#'   Must be supplied explicitly; there is no default to avoid writing to
#'   the user's working directory.
#'
#' @return Invisibly returns a character vector of the four file paths written.
#' @keywords internal
write_tables_to_csv <- function(param_table, pred_table, resid_table,
                                summary_metrics_table, prefix) {
  paths <- c(
    paste0(prefix, "parameter_estimates.csv"),
    paste0(prefix, "actual_and_predicted_values.csv"),
    paste0(prefix, "residuals.csv"),
    paste0(prefix, "summary_metrics.csv")
  )
  write.csv(param_table,           file = paths[1], row.names = FALSE)
  write.csv(pred_table,            file = paths[2], row.names = FALSE)
  write.csv(resid_table,           file = paths[3], row.names = FALSE)
  write.csv(summary_metrics_table, file = paths[4], row.names = FALSE)
  message("4 CSV files saved.")
  invisible(paths)
}
