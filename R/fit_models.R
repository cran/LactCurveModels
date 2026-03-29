# =============================================================================
# fit_models.R
# fit_lactation_models() -- fits up to 20 nls lactation curve models.
# =============================================================================

#' Fit lactation curve models to a single animal's data
#'
#' Attempts to fit up to 20 nonlinear lactation curve models using
#' \code{nls()} with the \code{"port"} algorithm.  Models that fail to
#' converge are silently skipped.
#'
#' @param data            A data frame with columns \code{x} (time index),
#'   \code{y} (milk yield kg/day), and \code{z} (x/365, for
#'   Morant-Gnanasakthy).  Create it with \code{make_animal_df()}.
#' @param selected_models Either \code{"all"} (default) to fit all 20 models,
#'   or a character vector of model names to fit a subset.
#'   Valid names:
#'   \code{"Brody_1923"}, \code{"Brody_1924"}, \code{"Parabolic_Exp_Sikka"},
#'   \code{"Wood_1967"}, \code{"Wood_Dhanoa"}, \code{"Cobby_LeDu"},
#'   \code{"Quadratic_Dave"}, \code{"Mixed_Log_GS"}, \code{"Khandekar"},
#'   \code{"Wilmink_k005"}, \code{"Wilmink_k_estimated"},
#'   \code{"Ali_Schaeffer"}, \code{"Cappio_Borlino"},
#'   \code{"Papajcsik_Bodero1"}, \code{"Papajcsik_Bodero2"},
#'   \code{"Papajcsik_Bodero3"}, \code{"Inverse_Poly_Nelder"},
#'   \code{"Log_Quadratic_Adediran"}, \code{"Morant_Gnanasakthy"},
#'   \code{"Pollott_Multiplicative"}.
#'
#' @return A named list.  Each element corresponds to one successfully fitted
#'   model and contains: \code{model} (nls object), \code{metrics} (list of
#'   fit statistics), \code{predictions} (fitted values), \code{std_errors}
#'   (parameter SEs).
#'
#' @examples
#' # Minimal toy example (auto-tested)
#' toy <- data.frame(
#'   x = 1:10,
#'   y = c(8, 11, 13, 12, 11, 10, 9, 8, 7, 6),
#'   z = (1:10) / 365
#' )
#' fits <- fit_lactation_models(toy, selected_models = "Wood_1967")
#'
#' \donttest{
#' # Full run with all 20 models (takes longer)
#' fits_all <- fit_lactation_models(toy)
#'
#' # Selected models only
#' fits_sub <- fit_lactation_models(toy,
#'               selected_models = c("Wood_1967", "Wilmink_k005"))
#' }
#' @export
fit_lactation_models <- function(data, selected_models = "all") {

  all_model_names <- c(
    "Brody_1923", "Brody_1924", "Parabolic_Exp_Sikka", "Wood_1967",
    "Wood_Dhanoa", "Cobby_LeDu", "Quadratic_Dave", "Mixed_Log_GS",
    "Khandekar", "Wilmink_k005", "Wilmink_k_estimated", "Ali_Schaeffer",
    "Cappio_Borlino", "Papajcsik_Bodero1", "Papajcsik_Bodero2",
    "Papajcsik_Bodero3", "Inverse_Poly_Nelder", "Log_Quadratic_Adediran",
    "Morant_Gnanasakthy", "Pollott_Multiplicative"
  )

  # ---- resolve which models to run ------------------------------------------
  if (identical(selected_models, "all")) {
    run_models <- all_model_names
  } else {
    invalid <- setdiff(selected_models, all_model_names)
    if (length(invalid) > 0)
      warning("Unrecognised model name(s) ignored: ",
              paste(invalid, collapse = ", "))
    run_models <- intersect(selected_models, all_model_names)
    if (length(run_models) == 0)
      stop("No valid model names provided in selected_models.")
    message("Model selection active: fitting ", length(run_models),
            " of 20 model(s): ", paste(run_models, collapse = ", "))
  }

  results <- list()

  # ---- 1. Brody (1923) -------------------------------------------------------
  if ("Brody_1923" %in% run_models) {
    fit <- try(nls(y ~ a * exp(-b * x), data = data,
                   start = list(a = 12.06, b = 0.0343), algorithm = "port",
                   lower = c(0, 0), upper = c(20, 1)), silent = TRUE)
    results <- store_result(results, "Brody_1923", fit, data)
  }

  # ---- 2. Brody (1924) -------------------------------------------------------
  if ("Brody_1924" %in% run_models) {
    fit <- try(nls(y ~ a * (exp(-b * x) - exp(-c * x)), data = data,
                   start = list(a = 15, b = 0.05, c = 2.5), algorithm = "port",
                   lower = c(0, 0.001, 0.1), upper = c(100, 0.5, 20)), silent = TRUE)
    results <- store_result(results, "Brody_1924", fit, data)
  }

  # ---- 3. Parabolic Exponential (Sikka) -------------------------------------
  if ("Parabolic_Exp_Sikka" %in% run_models) {
    fit <- try(nls(y ~ a * exp((b * x) - (c * x^2)), data = data,
                   start = list(a = 8.99, b = 0.0459, c = 0.0038), algorithm = "port",
                   lower = c(0, 0, 0), upper = c(20, 1, 0.1)), silent = TRUE)
    results <- store_result(results, "Parabolic_Exp_Sikka", fit, data)
  }

  # ---- 4. Wood (1967) --------------------------------------------------------
  if ("Wood_1967" %in% run_models) {
    fit <- try(nls(y ~ a * (x^b) * exp(-c * x), data = data,
                   start = list(a = 9.26, b = 0.3416, c = 0.0780), algorithm = "port",
                   lower = c(0, 0, 0), upper = c(20, 2, 1)), silent = TRUE)
    results <- store_result(results, "Wood_1967", fit, data)
  }

  # ---- 5. Wood-Dhanoa --------------------------------------------------------
  if ("Wood_Dhanoa" %in% run_models) {
    fit <- try(nls(y ~ a * (x^b) * exp(-c * x) + d, data = data,
                   start = list(a = 9, b = 0.3, c = 0.08, d = 0.01), algorithm = "port",
                   lower = c(0, 0, 0, -10), upper = c(20, 2, 1, 10)), silent = TRUE)
    results <- store_result(results, "Wood_Dhanoa", fit, data)
  }

  # ---- 6. Cobby & Le Du ------------------------------------------------------
  if ("Cobby_LeDu" %in% run_models) {
    fit <- try(nls(y ~ a - b * x - c * exp(-x), data = data,
                   start = list(a = 11, b = 0.15, c = 2), algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Cobby_LeDu", fit, data)
  }

  # ---- 7. Quadratic (Dave) ---------------------------------------------------
  if ("Quadratic_Dave" %in% run_models) {
    fit <- try(nls(y ~ a + (b * x) - c * (x^2), data = data,
                   start = list(a = 5, b = 0.5, c = 0.01), algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Quadratic_Dave", fit, data)
  }

  # ---- 8. Mixed Log (Guo & Swalve) ------------------------------------------
  if ("Mixed_Log_GS" %in% run_models) {
    fit <- try(nls(y ~ a + (b * (x^0.5)) + (c * log(x)), data = data,
                   start = list(a = 5, b = 1, c = -1), algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Mixed_Log_GS", fit, data)
  }

  # ---- 9. Khandekar ----------------------------------------------------------
  if ("Khandekar" %in% run_models) {
    fit <- try(nls(y ~ a + (b * x) + c * (x^2) + d * log(x), data = data,
                   start = list(a = 5, b = 0.5, c = -0.01, d = -1), algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Khandekar", fit, data)
  }

  # ---- 10. Wilmink (k fixed = 0.05) -----------------------------------------
  if ("Wilmink_k005" %in% run_models) {
    fit <- try(nls(y ~ a + b * exp(-0.05 * x) + (c * x), data = data,
                   start = list(a = 10, b = -1, c = -0.1), algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Wilmink_k005", fit, data)
  }

  # ---- 11. Wilmink (k estimated) --------------------------------------------
  if ("Wilmink_k_estimated" %in% run_models) {
    fit <- try(nls(y ~ a + b * exp(-k * x) + (c * x), data = data,
                   start = list(a = 41, b = -32, k = 0.053, c = -1.27), algorithm = "port",
                   lower = c(-100, -100, 0.001, -50), upper = c(100, 100, 5, 50)), silent = TRUE)
    results <- store_result(results, "Wilmink_k_estimated", fit, data)
  }

  # ---- 12. Ali & Schaeffer ---------------------------------------------------
  if ("Ali_Schaeffer" %in% run_models) {
    fit <- try(nls(y ~ a + (b * (x/305)) + c * ((x/305)^2) +
                         d * log(305/x) + e * (log(305/x))^2,
                   data = data, start = list(a = 10, b = 1, c = -1, d = -1, e = 0.1),
                   algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Ali_Schaeffer", fit, data)
  }

  # ---- 13. Cappio-Borlino ----------------------------------------------------
  if ("Cappio_Borlino" %in% run_models) {
    fit <- try(nls(y ~ a * exp(b * x - c * x^2 + d * log(x)), data = data,
                   start = list(a = 9.07, b = 0.0428, c = 0.00365, d = 0.30),
                   algorithm = "port",
                   lower = c(0, 0, 0, 0), upper = c(20, 1, 0.1, 2)), silent = TRUE)
    results <- store_result(results, "Cappio_Borlino", fit, data)
  }

  # ---- 14. Papajcsik & Bodero (1) -------------------------------------------
  if ("Papajcsik_Bodero1" %in% run_models) {
    fit <- try(nls(y ~ a * exp(-b * x) * (1 - exp(-c * x)), data = data,
                   start = list(a = 15, b = 0.05, c = 1.5), algorithm = "port",
                   lower = c(0, 0, 0), upper = c(30, 1, 10)), silent = TRUE)
    results <- store_result(results, "Papajcsik_Bodero1", fit, data)
  }

  # ---- 15. Papajcsik & Bodero (2) -------------------------------------------
  if ("Papajcsik_Bodero2" %in% run_models) {
    fit <- try(nls(y ~ a * (1 - exp(-b * x)) * exp(-c * x^2), data = data,
                   start = list(a = 12, b = 2.0, c = 0.004), algorithm = "port",
                   lower = c(0, 0.01, 1e-6), upper = c(25, 20, 0.05),
                   control = nls.control(maxiter = 200, tol = 1e-6)), silent = TRUE)
    results <- store_result(results, "Papajcsik_Bodero2", fit, data)
  }

  # ---- 16. Papajcsik & Bodero (3) -------------------------------------------
  if ("Papajcsik_Bodero3" %in% run_models) {
    fit <- try(nls(y ~ a * x * exp(-b * x^c), data = data,
                   start = list(a = 11, b = 0.25, c = 0.75), algorithm = "port",
                   lower = c(0, 0.001, 0.1), upper = c(200, 10, 2)), silent = TRUE)
    results <- store_result(results, "Papajcsik_Bodero3", fit, data)
  }

  # ---- 17. Inverse Polynomial (Nelder) --------------------------------------
  if ("Inverse_Poly_Nelder" %in% run_models) {
    fit <- try(nls(y ~ x * (a + (b * x) + (c * x^2))^(-1), data = data,
                   start = list(a = 0.1, b = 0.01, c = 0.001), algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Inverse_Poly_Nelder", fit, data)
  }

  # ---- 18. Log-Quadratic (Adediran) -----------------------------------------
  if ("Log_Quadratic_Adediran" %in% run_models) {
    fit <- try(nls(y ~ exp(a + b * x + c * x^2), data = data,
                   start = list(a = 2.2, b = 0.01, c = -0.003), algorithm = "port"), silent = TRUE)
    results <- store_result(results, "Log_Quadratic_Adediran", fit, data)
  }

  # ---- 19. Morant & Gnanasakthy ---------------------------------------------
  if ("Morant_Gnanasakthy" %in% run_models) {
    fit <- try(nls(y ~ exp(a + b*z + c*z^2 + d*log(z) + e*(log(z))^2),
                   data = data,
                   start = list(a = 2.3, b = 10.0, c = -500.0, d = 0.5, e = -0.05),
                   algorithm = "port",
                   lower = c(-20, -500, -5000, -10, -5),
                   upper = c( 20,  500,  5000,  10,  5),
                   control = nls.control(maxiter = 1000, tol = 1e-6)), silent = TRUE)
    results <- store_result(results, "Morant_Gnanasakthy", fit, data)
  }

  # ---- 20. Pollott Multiplicative -------------------------------------------
  if ("Pollott_Multiplicative" %in% run_models) {
    fit <- try(nls(y ~ G * (x^n) / (K^n + x^n) * exp(-delta * x), data = data,
                   start = list(G = 12, n = 2, K = 3, delta = 0.05), algorithm = "port",
                   lower = c(0, 0.1, 0.1, 0), upper = c(100, 5, 50, 1)), silent = TRUE)
    results <- store_result(results, "Pollott_Multiplicative", fit, data)
  }

  return(results)
}
