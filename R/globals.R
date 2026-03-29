# =============================================================================
# globals.R
# Colour palettes, model short-labels, family groupings, PNG helper.
# All objects are internal (not exported).
# =============================================================================

#' @keywords internal
short_labels <- c(
  Brody_1923             = "Brody'23",
  Brody_1924             = "Brody'24",
  Parabolic_Exp_Sikka    = "Sikka",
  Wood_1967              = "Wood",
  Wood_Dhanoa            = "Wood-Dhanoa",
  Cobby_LeDu             = "Cobby-LeDu",
  Quadratic_Dave         = "Quadratic",
  Mixed_Log_GS           = "Mix.Log",
  Khandekar              = "Khandekar",
  Wilmink_k005           = "Wilmink(k.05)",
  Wilmink_k_estimated    = "Wilmink(k~)",
  Ali_Schaeffer          = "Ali-Schaef.",
  Cappio_Borlino         = "Cappio-Borl.",
  Papajcsik_Bodero1      = "PB-1",
  Papajcsik_Bodero2      = "PB-2",
  Papajcsik_Bodero3      = "PB-3",
  Inverse_Poly_Nelder    = "InvPoly",
  Log_Quadratic_Adediran = "Log-Quad",
  Morant_Gnanasakthy     = "Morant-G",
  Pollott_Multiplicative = "Pollott"
)

#' @keywords internal
pal20 <- c(
  "#1F77B4","#FF7F0E","#2CA02C","#D62728","#9467BD",
  "#8C564B","#E377C2","#7F7F7F","#BCBD22","#17BECF",
  "#AEC7E8","#FFBB78","#98DF8A","#FF9896","#C5B0D5",
  "#C49C94","#F7B6D2","#C7C7C7","#DBDB8D","#9EDAE5"
)

#' @keywords internal
families <- list(
  "Brody / Exponential" = c("Brody_1923","Brody_1924","Parabolic_Exp_Sikka",
                              "Papajcsik_Bodero1","Papajcsik_Bodero3"),
  "Wood / Gamma-type"   = c("Wood_1967","Wood_Dhanoa","Cappio_Borlino",
                              "Papajcsik_Bodero2","Pollott_Multiplicative"),
  "Polynomial / Linear" = c("Cobby_LeDu","Quadratic_Dave","Mixed_Log_GS",
                              "Khandekar","Inverse_Poly_Nelder"),
  "Wilmink / Log-exp"   = c("Wilmink_k005","Wilmink_k_estimated","Ali_Schaeffer",
                              "Log_Quadratic_Adediran","Morant_Gnanasakthy")
)

#' @keywords internal
fam_cols <- c(
  "Brody / Exponential" = "#D62728",
  "Wood / Gamma-type"   = "#2CA02C",
  "Polynomial / Linear" = "#1F77B4",
  "Wilmink / Log-exp"   = "#9467BD"
)

# -----------------------------------------------------------------------------
# importFrom declarations -- these tell roxygen2 what to write into NAMESPACE
# -----------------------------------------------------------------------------
#' @importFrom grDevices colorRampPalette dev.off png
#' @importFrom graphics abline axis barplot image legend lines mtext par plot
#'   plot.new points rect symbols text
#' @importFrom stats approx coef cor fitted lowess nls nls.control qqline
#'   qqnorm residuals setNames vcov
#' @importFrom utils head read.csv tail write.csv
NULL

# Suppress R CMD CHECK notes for variables used inside functions
utils::globalVariables(c("short_labels","pal20","families","fam_cols"))

# -----------------------------------------------------------------------------
# open_png() -- internal helper to open a PNG device consistently
# -----------------------------------------------------------------------------
open_png <- function(fname, w = 10, h = 7.5) {
  fname <- normalizePath(fname, mustWork = FALSE)
  fname <- gsub("([^:])//+", "\\1/", fname)
  fname <- gsub("\\\\\\\\+", "\\\\", fname)
  png(fname, width = w, height = h, units = "in", res = 300, pointsize = 10)
}
