# =============================================================================
# helpers.R
# Low-level internal helpers:
#   calculate_metrics()          -- goodness-of-fit statistics
#   calculate_standard_errors()  -- parameter SEs from fitted nls object
#   store_result()               -- safely store one model's result
#   make_animal_df()             -- build the data frame passed to nls
# =============================================================================

# -----------------------------------------------------------------------------
#' Calculate goodness-of-fit metrics for a fitted nls model
#'
#' @param model A fitted \code{nls} object.
#' @param data  A data frame with column \code{y} (observed values).
#'
#' @return A named list: R_squared, adj_R_squared, AIC, BIC, RMSE,
#'   Durbin_Watson.
#' @keywords internal
calculate_metrics <- function(model, data) {
  p           <- length(coef(model))
  n           <- nrow(data)
  resids      <- residuals(model)
  RSS         <- sum(resids^2)
  TSS         <- sum((data$y - mean(data$y))^2)
  RMSE        <- sqrt(RSS / (n - p - 1))
  R_squared   <- 1 - (RSS / TSS)
  adj_R_sq    <- 1 - ((1 - R_squared) * (n - 1) / (n - p))
  AIC         <- n * log(RSS / n) + 2 * p
  BIC         <- n * log(RSS / n) + p * log(n)
  dw          <- sum(diff(resids)^2) / sum(resids^2)
  return(list(R_squared = R_squared, adj_R_squared = adj_R_sq,
              AIC = AIC, BIC = BIC, RMSE = RMSE, Durbin_Watson = dw))
}

# -----------------------------------------------------------------------------
#' Extract parameter standard errors from a fitted nls model
#'
#' Tries three approaches in order: summary coefficients table, vcov(),
#' and finally returns NAs if both fail.
#'
#' @param model A fitted \code{nls} object.
#'
#' @return A named numeric vector of standard errors.
#' @keywords internal
calculate_standard_errors <- function(model) {
  npar   <- length(coef(model))
  pnames <- names(coef(model))
  se <- tryCatch({
    sm <- summary(model)
    if (!is.null(sm$coefficients) &&
        "Std. Error" %in% colnames(sm$coefficients) &&
        nrow(sm$coefficients) == npar) {
      v <- sm$coefficients[, "Std. Error"]
      names(v) <- pnames; v
    } else stop("no Std. Error column")
  }, error = function(e1) {
    tryCatch({
      v <- sqrt(diag(vcov(model)))
      names(v) <- pnames; v
    }, error = function(e2) {
      v <- rep(NA_real_, npar)
      names(v) <- pnames; v
    })
  })
  return(se)
}

# -----------------------------------------------------------------------------
#' Safely store a model result in the results list
#'
#' If \code{fit} is a \code{try-error} or metrics cannot be computed the
#' function returns \code{results} unchanged.
#'
#' @param results Named list of already-stored model results.
#' @param name    Character. Name to store the result under.
#' @param fit     Output of \code{try(nls(...))}.
#' @param data    Data frame used for fitting (needed for metrics).
#'
#' @return Updated \code{results} list.
#' @keywords internal
store_result <- function(results, name, fit, data) {
  if (inherits(fit, "try-error")) {
    message("Did not converge: ", name); return(results)
  }
  metrics <- tryCatch(calculate_metrics(fit, data), error = function(e) {
    message("Metrics failed for ", name, ": ", e$message); NULL
  })
  if (is.null(metrics)) return(results)
  se <- tryCatch(calculate_standard_errors(fit), error = function(e) {
    v <- rep(NA_real_, length(coef(fit))); names(v) <- names(coef(fit)); v
  })
  results[[name]] <- list(model       = fit,
                          metrics     = metrics,
                          predictions = fitted(fit),
                          std_errors  = se)
  return(results)
}

# -----------------------------------------------------------------------------
#' Build the data frame required by the nls fitting functions
#'
#' Creates columns \code{x} (time index), \code{y} (milk yield), and
#' \code{z} (x / 365, used by the Morant-Gnanasakthy model).
#'
#' @param animal A list with elements \code{x} and \code{y}.
#'
#' @return A data frame with columns x, y, z.
#' @keywords internal
make_animal_df <- function(animal) {
  df   <- data.frame(x = animal$x, y = animal$y)
  df$z <- df$x / 365
  return(df)
}
