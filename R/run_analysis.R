# =============================================================================
# run_analysis.R
# Main exported function and per-animal pipeline.
#   run_lactation_analysis()  -- user-facing, exported
#   run_single_animal()       -- internal per-animal pipeline
# =============================================================================

# -----------------------------------------------------------------------------
#' Run lactation curve analysis for one or more dairy animals
#'
#' Reads a CSV file containing milk yield records, fits up to 20 nonlinear
#' lactation curve models for each animal (or a selected subset of animals
#' and/or models), saves per-animal diagnostic figures and CSV tables, and
#' produces combined cross-animal summary outputs.
#'
#' @param input_csv_path  Character. Full path to the input CSV file.
#'   The file must contain exactly these three columns (any column order):
#'   \describe{
#'     \item{animal_id}{Character or factor identifying each animal.}
#'     \item{dim}{Integer or numeric time index (days-in-milk fortnightly
#'       index, i.e. 1, 2, ..., 20).}
#'     \item{dmy}{Numeric daily milk yield (kg/day).}
#'   }
#'
#' @param selected_models Either \code{"all"} (default) to fit all 20
#'   lactation curve models, or a character vector of model names.
#'   Valid names: \code{"Brody_1923"}, \code{"Brody_1924"},
#'   \code{"Parabolic_Exp_Sikka"}, \code{"Wood_1967"}, \code{"Wood_Dhanoa"},
#'   \code{"Cobby_LeDu"}, \code{"Quadratic_Dave"}, \code{"Mixed_Log_GS"},
#'   \code{"Khandekar"}, \code{"Wilmink_k005"}, \code{"Wilmink_k_estimated"},
#'   \code{"Ali_Schaeffer"}, \code{"Cappio_Borlino"},
#'   \code{"Papajcsik_Bodero1"}, \code{"Papajcsik_Bodero2"},
#'   \code{"Papajcsik_Bodero3"}, \code{"Inverse_Poly_Nelder"},
#'   \code{"Log_Quadratic_Adediran"}, \code{"Morant_Gnanasakthy"},
#'   \code{"Pollott_Multiplicative"}.
#'
#' @param selected_animals Either \code{"all"} (default) to analyse every
#'   animal present in the CSV, or a character vector of animal IDs that
#'   match entries in the \code{animal_id} column exactly.
#'
#' @param out_dir Character. Base output directory.  A sub-folder is created
#'   for each animal.  Must be supplied explicitly — there is no default.
#'   The directory is created automatically if it does not already exist.
#'   Example: \code{out_dir = "D:/lactation_results"}.
#'
#' @return A named list (one element per animal) each containing:
#'   \describe{
#'     \item{id}{Animal ID string.}
#'     \item{model_fits}{Named list of fitted model objects and metrics.}
#'     \item{param_table}{Parameter estimates data frame.}
#'     \item{pred_table}{Actual vs predicted data frame.}
#'     \item{resid_table}{Residuals data frame.}
#'     \item{metrics_df}{Per-model goodness-of-fit metrics, sorted by R2.}
#'     \item{summary_metrics}{Wide summary metrics data frame.}
#'   }
#'   Returned invisibly so large objects are not auto-printed.
#'
#' @examples
#' \donttest{
#' # Build a small example CSV in a temporary directory
#' tmp_csv <- file.path(tempdir(), "example_animals.csv")
#' example_data <- data.frame(
#'   animal_id = rep(c("Animal_A", "Animal_B"), each = 20),
#'   dim       = rep(1:20, times = 2),
#'   dmy       = c(
#'     8.1, 11.2, 13.0, 12.5, 11.8, 11.0, 10.4, 9.8, 9.3, 8.8,
#'     8.3, 7.9, 7.5, 7.1, 6.8, 6.5, 6.2, 5.9, 5.7, 5.4,
#'     7.5, 10.1, 11.8, 11.3, 10.7, 10.0, 9.4, 8.9, 8.4, 7.9,
#'     7.5, 7.1, 6.8, 6.4, 6.1, 5.8, 5.6, 5.3, 5.1, 4.9
#'   )
#' )
#' write.csv(example_data, tmp_csv, row.names = FALSE)
#'
#' # Analyse all animals with two selected models
#' results <- run_lactation_analysis(
#'   input_csv_path  = tmp_csv,
#'   selected_models = c("Wood_1967", "Wilmink_k005"),
#'   out_dir         = tempdir()
#' )
#'
#' # Analyse one animal only
#' results2 <- run_lactation_analysis(
#'   input_csv_path   = tmp_csv,
#'   selected_models  = c("Wood_1967", "Ali_Schaeffer"),
#'   selected_animals = "Animal_A",
#'   out_dir          = tempdir()
#' )
#' }
#' @export
run_lactation_analysis <- function(input_csv_path,
                                   selected_models  = "all",
                                   selected_animals = "all",
                                   out_dir) {

 # ---- 1. Read and validate CSV ---------------------------------------------
  raw_data <- read.csv(input_csv_path, stringsAsFactors = FALSE)
  raw_data$animal_id <- as.character(raw_data$animal_id)          # <-- FIX

  required_cols <- c("animal_id", "dim", "dmy")
  missing_cols  <- setdiff(required_cols, names(raw_data))
  if (length(missing_cols) > 0)
    stop("Missing columns in CSV: ", paste(missing_cols, collapse = ", "))

  all_ids <- unique(raw_data$animal_id)                           # now always character

  # ---- 2. Apply animal selection -------------------------------------------
  if (!identical(selected_animals, "all")) {
    selected_animals <- as.character(selected_animals)            # <-- FIX
    invalid_animals  <- setdiff(selected_animals, all_ids)
    if (length(invalid_animals) > 0)
      warning("Animal ID(s) not found in CSV (ignored): ",
              paste(invalid_animals, collapse = ", "))
    animal_ids <- intersect(selected_animals, all_ids)
    if (length(animal_ids) == 0)
      stop("No valid animal IDs found. Check your selected_animals argument.")
    message("Animal selection: analysing ", length(animal_ids), " of ", length(all_ids),
            " animal(s): ", paste(animal_ids, collapse = ", "))
  } else {
    animal_ids <- all_ids
  }

  # ---- 3. Build animal data list -------------------------------------------
  animal_data_list <- stats::setNames(
    lapply(animal_ids, function(aid) {
      sub_df <- raw_data[raw_data$animal_id == aid, ]
      sub_df <- sub_df[order(sub_df$dim), ]
      list(id = aid,
           x  = as.integer(sub_df$dim),
           y  = as.numeric(sub_df$dmy))
    }),
    animal_ids
  )

  message("Loaded ", length(animal_data_list), " animal(s) from: ", input_csv_path)
  for (aid in animal_ids)                                         # animal_ids already character
    message("  ", aid, " : ", length(animal_data_list[[aid]]$x), " observations")

  # ---- 4. Create base output directory -------------------------------------
  base_out_dir <- normalizePath(out_dir, mustWork = FALSE)
  if (!dir.exists(base_out_dir))
    dir.create(base_out_dir, showWarnings = TRUE, recursive = TRUE)
  message("Output directory: ", base_out_dir)

  # ---- 5. Run per-animal analysis ------------------------------------------
  message(strrep("#", 70))
  message("  MULTI-ANIMAL LACTATION CURVE ANALYSIS")
  message("  Animals to process: ", length(animal_data_list))
  message(strrep("#", 70))

  all_animal_results <- vector("list", length(animal_data_list))
  names(all_animal_results) <- names(animal_data_list)

  for (aid in names(animal_data_list)) {
    all_animal_results[[aid]] <- tryCatch(
      run_single_animal(animal_data_list[[aid]], base_out_dir, selected_models),
      error = function(e) {
        message("\n*** ERROR processing animal '", aid, "': ", conditionMessage(e),
                "\n    Skipping to next animal. ***\n")
        NULL
      }
    )
  }

  # Remove failed animals
  failed <- names(Filter(is.null, all_animal_results))
  if (length(failed) > 0) {
    warning("Animal(s) excluded from combined outputs due to errors: ",
            paste(failed, collapse = ", "))
    all_animal_results <- Filter(Negate(is.null), all_animal_results)
  }

  if (length(all_animal_results) == 0)
    stop("No animals were successfully analysed.")

  # ---- 6. Combined cross-animal summary CSV --------------------------------
  message(strrep("=", 70))
  message(" Building combined cross-animal summary...")

  combined_metrics <- do.call(rbind, lapply(all_animal_results, `[[`, "summary_metrics"))
  combined_metrics <- combined_metrics[, c("Animal", setdiff(names(combined_metrics), "Animal"))]
  combined_metrics <- combined_metrics[order(combined_metrics$Animal,
                                              combined_metrics$R_squared,
                                              decreasing = c(FALSE, TRUE),
                                              method = "radix"), ]
  write.csv(combined_metrics,
            file = normalizePath(
              file.path(base_out_dir, "COMBINED_summary_metrics_all_animals.csv"),
              mustWork = FALSE),
            row.names = FALSE)
  message("Saved: COMBINED_summary_metrics_all_animals.csv")

  # ---- 7. Combined parameter table CSV ------------------------------------
  combined_params <- do.call(rbind, lapply(all_animal_results, function(res) {
    pt <- res$param_table; pt$Animal <- res$id
    pt[, c("Animal", setdiff(names(pt), "Animal"))]
  }))
  write.csv(combined_params,
            file = normalizePath(
              file.path(base_out_dir, "COMBINED_parameter_estimates_all_animals.csv"),
              mustWork = FALSE),
            row.names = FALSE)
  message("Saved: COMBINED_parameter_estimates_all_animals.csv")

  # ---- 8. Best model per animal table + CSV --------------------------------
  best_model_table <- do.call(rbind, lapply(all_animal_results, function(res) {
    best <- res$metrics_df[1, ]
    data.frame(
      Animal       = res$id,
      Best_Model   = best$Model,
      Label        = best$Label,
      R2           = round(best$R2,    6),
      Adj_R2       = round(best$AdjR2, 6),
      RMSE         = round(best$RMSE,  6),
      AIC          = round(best$AIC,   4),
      BIC          = round(best$BIC,   4),
      DW           = round(best$DW,    4),
      n_parameters = best$npar,
      stringsAsFactors = FALSE)
  }))
  message("\n=== BEST MODEL PER ANIMAL ===")
  message(paste(capture.output(print(best_model_table, row.names = FALSE)), collapse = "\n"))
  write.csv(best_model_table,
            file = normalizePath(
              file.path(base_out_dir, "COMBINED_best_model_per_animal.csv"),
              mustWork = FALSE),
            row.names = FALSE)
  message("Saved: COMBINED_best_model_per_animal.csv")

  # ---- 9. Combined cross-animal figures ------------------------------------
  if (length(all_animal_results) > 1) {
    tryCatch(plot_cross_animal_R2(all_animal_results, base_out_dir),
             error = function(e) message("  COMBINED R2 figure skipped: ", e$message))
    tryCatch(plot_cross_animal_RMSE(all_animal_results, base_out_dir),
             error = function(e) message("  COMBINED RMSE figure skipped: ", e$message))
    tryCatch(plot_best_model_overlay(animal_data_list, all_animal_results, base_out_dir),
             error = function(e) message("  COMBINED overlay figure skipped: ", e$message))
  } else {
    message("Only 1 animal analysed -- cross-animal combined figures skipped")
  }

  # ---- 10. Final summary ---------------------------------------------------
  message(strrep("#", 70))
  message(" ALL DONE")
  message(strrep("#", 70))
  message(" Output directory: ", base_out_dir)
  message(" Per-animal sub-folders:")
  for (id in names(animal_data_list))
    message("   ", id, "/  ->  CSVs + PNGs")
  message(" Combined outputs:")
  message("   COMBINED_summary_metrics_all_animals.csv")
  message("   COMBINED_parameter_estimates_all_animals.csv")
  message("   COMBINED_best_model_per_animal.csv")
  if (length(all_animal_results) > 1) {
    message("   COMBINED_Fig_R2_CrossAnimal.png")
    message("   COMBINED_Fig_RMSE_CrossAnimal.png")
    message("   COMBINED_Fig_BestModel_Overlay.png")
  }
  message(strrep("#", 70))

  invisible(all_animal_results)
}

# =============================================================================
# run_single_animal() -- internal per-animal pipeline
# =============================================================================
run_single_animal <- function(animal, base_out_dir, selected_models = "all") {

  id <- animal$id
  message(strrep("=", 70))
  message(" Processing animal: ", id)
  message(strrep("=", 70))

  data <- make_animal_df(animal)

  # Create animal-specific sub-folder
  out_dir <- normalizePath(file.path(base_out_dir, id), mustWork = FALSE)
  if (!dir.exists(out_dir)) {
    created <- dir.create(out_dir, showWarnings = TRUE, recursive = TRUE)
    if (!created) stop("Could not create directory: ", out_dir)
  }
  message("Output folder: ", out_dir)

  # Fit models
  model_fits <- fit_lactation_models(data, selected_models)
  n_requested <- if (identical(selected_models, "all")) 20L else length(selected_models)
  message("Models fitted: ", length(model_fits), " / ", n_requested)

  # Build tables
  param_table           <- create_parameter_table(model_fits)
  pred_table            <- create_predictions_table(data, model_fits)
  resid_table           <- create_residuals_table(data, model_fits)
  summary_metrics_table <- print_results(model_fits)

  # Save CSVs
  csv_prefix <- paste0(normalizePath(out_dir, mustWork = FALSE), "/", id, "_")
  write_tables_to_csv(param_table, pred_table, resid_table,
                      summary_metrics_table, prefix = csv_prefix)

  # Build metrics data frame sorted by R2
  model_names <- names(model_fits)
  metrics_df  <- do.call(rbind, lapply(model_names, function(mn) {
    m <- model_fits[[mn]]$metrics
    data.frame(
      Model  = mn,
      Label  = ifelse(mn %in% names(short_labels), short_labels[mn], mn),
      R2     = m$R_squared,
      AdjR2  = m$adj_R_squared,
      AIC    = m$AIC,
      BIC    = m$BIC,
      RMSE   = m$RMSE,
      DW     = m$Durbin_Watson,
      npar   = length(coef(model_fits[[mn]]$model)),
      stringsAsFactors = FALSE)
  }))
  metrics_df <- metrics_df[order(metrics_df$R2, decreasing = TRUE), ]

  # Save figures (each wrapped so one failure does not abort the rest)
  message("Saving figures to: ", out_dir)
  fig_calls <- list(
    function() plot_fig1 (data, model_fits, metrics_df, out_dir),
    function() plot_fig2 (data, model_fits, metrics_df, out_dir),
    function() plot_fig3 (data, model_fits, metrics_df, out_dir),
    function() plot_fig4 (data, model_fits, metrics_df, out_dir),
    function() plot_fig5 (      model_fits, metrics_df, out_dir),
    function() plot_fig6 (data, model_fits, metrics_df, out_dir),
    function() plot_fig7 (      metrics_df,             out_dir),
    function() plot_fig8 (      metrics_df,             out_dir),
    function() plot_fig9 (      metrics_df,             out_dir),
    function() plot_fig10(      metrics_df,             out_dir),
    function() plot_fig11(      metrics_df,             out_dir),
    function() plot_fig12(      metrics_df,             out_dir),
    function() plot_fig13(data, model_fits, metrics_df, out_dir),
    function() plot_fig14(      model_fits,             out_dir),
    function() plot_fig15(data, model_fits, metrics_df, out_dir)
  )
  for (fig_call in fig_calls)
    tryCatch(fig_call(),
             error = function(e) message("  Figure skipped: ", conditionMessage(e)))

  summary_metrics_table$Animal <- id
  metrics_df$Animal             <- id

  return(list(
    id              = id,
    model_fits      = model_fits,
    param_table     = param_table,
    pred_table      = pred_table,
    resid_table     = resid_table,
    metrics_df      = metrics_df,
    summary_metrics = summary_metrics_table
  ))
}
