# =============================================================================
# plots.R
# All per-animal figures (plot_fig1 -- plot_fig15) and cross-animal combined
# figures (plot_cross_animal_R2, plot_cross_animal_RMSE,
# plot_best_model_overlay).
# All functions are internal.
# =============================================================================

# -----------------------------------------------------------------------------
# FIG 1 -- All fitted models overlaid on observed data
# -----------------------------------------------------------------------------
plot_fig1 <- function(data, model_fits, metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig01_All_Models_Overlay.png"), w = 11, h = 7.5)
  on.exit(dev.off())
  mn_names <- names(model_fits)
  mcols    <- setNames(pal20[seq_along(mn_names)], mn_names)
  y_min <- min(data$y)*0.93; y_max <- max(data$y)*1.13
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(4.5,4.8,3.5,1.5), mgp = c(3,0.7,0), las = 1, cex.axis = 0.82)
  plot(data$x, data$y, xlab = "Fortnight (Days in Milk index)",
       ylab = "Milk Yield (kg/day)",
       main = paste0("Comparison of ", length(mn_names), " Lactation Curve Model(s)"),
       pch = 21, bg = "black", col = "black", cex = 1.4,
       ylim = c(y_min, y_max), xlim = range(data$x) + c(-0.5, 0.5), xaxt = "n")
  axis(1, at = data$x)
  for (mn in mn_names)
    lines(data$x, model_fits[[mn]]$predictions, col = mcols[mn], lwd = 1.8)
  points(data$x, data$y, pch = 21, bg = "white", col = "black", cex = 1.4, lwd = 1.2)
  legend("topright", legend = short_labels[metrics_df$Model],
         col = mcols[metrics_df$Model],
         lwd = 2, cex = 0.52, ncol = 2, bg = "white", y.intersp = 0.88)
  mtext("Observed: filled circles  |  Curves: model predictions",
        side = 1, line = 3.3, cex = 0.72, col = "grey40")
  message("Saved: Fig01_All_Models_Overlay.png")
}

# -----------------------------------------------------------------------------
# FIG 2 -- 4-panel ranked fits (up to 20 models, 5 per panel)
# -----------------------------------------------------------------------------
plot_fig2 <- function(data, model_fits, metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig02_Ranked_Panels.png"), w = 13, h = 10)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mfrow = c(2,2), mar = c(4,4.5,3.2,1.2), oma = c(0,0,2.5,0),
      mgp = c(2.8,0.6,0), las = 1, cex.axis = 0.78, cex.lab = 0.88)
  y_min <- min(data$y)*0.93; y_max <- max(data$y)*1.13
  n_fit  <- nrow(metrics_df)
  ptitles <- c("Rank 1-5  (Best Fit)","Rank 6-10","Rank 11-15","Rank 16-20  (Poorest Fit)")
  for (p in 1:4) {
    idx   <- ((p-1)*5+1):(p*5); idx <- idx[idx <= n_fit]
    if (length(idx) == 0) { plot.new(); next }
    pmdls <- metrics_df$Model[idx]; pcols <- pal20[idx]
    plot(data$x, data$y, xlab = "Fortnight", ylab = "Milk Yield (kg/day)",
         main = ptitles[p], pch = 21, bg = "black", col = "black", cex = 1.1,
         ylim = c(y_min, y_max), xaxt = "n")
    axis(1, at = seq(min(data$x), max(data$x), by = 2))
    for (j in seq_along(pmdls))
      if (pmdls[j] %in% names(model_fits))
        lines(data$x, model_fits[[pmdls[j]]]$predictions, col = pcols[j], lwd = 2.2)
    points(data$x, data$y, pch = 21, bg = "white", col = "black", cex = 1.1, lwd = 1)
    r2v <- round(metrics_df$R2[idx], 4)
    legend("topright",
           legend = paste0(metrics_df$Label[idx], "  R2=", r2v),
           col = pcols, lwd = 2, cex = 0.60, bg = "white", y.intersp = 0.95)
  }
  mtext("Individual Lactation Curve Model Fits - Ranked by R2",
        outer = TRUE, cex = 1.05, font = 2)
  message("Saved: Fig02_Ranked_Panels.png")
}

# -----------------------------------------------------------------------------
# FIG 3 -- Best 3 vs Worst 3 models
# -----------------------------------------------------------------------------
plot_fig3 <- function(data, model_fits, metrics_df, out_dir) {
  n_fit <- nrow(metrics_df)
  if (n_fit < 2) {
    message("  Fig03 skipped: need at least 2 fitted models.")
    return(invisible(NULL))
  }
  open_png(file.path(out_dir, "Fig03_Best_vs_Worst.png"), w = 12, h = 6)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mfrow = c(1,2), mar = c(4.5,4.8,3.5,1.5),
      mgp = c(2.8,0.7,0), las = 1, cex.axis = 0.85, cex.lab = 0.95)
  y_min <- min(data$y)*0.93; y_max <- max(data$y)*1.13
  top_n <- min(3, n_fit); bot_n <- min(3, n_fit)
  for (side in c("best","worst")) {
    if (side == "best") {
      sel <- head(metrics_df$Model, top_n); ttl <- paste0("Top ", top_n, " Models  (Highest R2)")
      pcols <- c("#1F77B4","#2CA02C","#D62728")[seq_len(top_n)]
    } else {
      sel <- tail(metrics_df$Model, bot_n); ttl <- paste0("Bottom ", bot_n, " Models  (Lowest R2)")
      pcols <- c("#FF7F0E","#9467BD","#8C564B")[seq_len(bot_n)]
    }
    plot(data$x, data$y, xlab = "Fortnight", ylab = "Milk Yield (kg/day)",
         main = ttl, pch = 21, bg = "black", col = "black", cex = 1.3,
         ylim = c(y_min, y_max), xaxt = "n")
    axis(1, at = seq(min(data$x), max(data$x), by = 2))
    for (j in seq_along(sel))
      lines(data$x, model_fits[[sel[j]]]$predictions,
            col = pcols[j], lwd = 2.5, lty = j)
    points(data$x, data$y, pch = 21, bg = "white", col = "black", cex = 1.3, lwd = 1.2)
    r2v <- round(metrics_df$R2[match(sel, metrics_df$Model)], 4)
    legend("topright",
           legend = paste0(short_labels[sel], "  R2=", r2v),
           col = pcols, lwd = 2.5, lty = seq_along(sel), cex = 0.78, bg = "white")
  }
  message("Saved: Fig03_Best_vs_Worst.png")
}

# -----------------------------------------------------------------------------
# FIG 4 -- Model family panels
# -----------------------------------------------------------------------------
plot_fig4 <- function(data, model_fits, metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig04_Family_Panels.png"), w = 13, h = 10)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mfrow = c(2,2), mar = c(4,4.5,3.5,1.2), oma = c(0,0,2.8,0),
      mgp = c(2.5,0.6,0), las = 1, cex.axis = 0.80, cex.lab = 0.90)
  y_min <- min(data$y)*0.93; y_max <- max(data$y)*1.13
  fam_lty <- c(1,2,4,5,6)
  for (fam in names(families)) {
    mems <- families[[fam]][families[[fam]] %in% names(model_fits)]
    if (length(mems) == 0) { plot.new(); next }
    fpal <- colorRampPalette(c(fam_cols[fam],"grey25"))(length(mems))
    plot(data$x, data$y, xlab = "Fortnight", ylab = "Milk Yield (kg/day)",
         main = fam, pch = 21, bg = "black", col = "black", cex = 1.2,
         ylim = c(y_min, y_max), xaxt = "n")
    axis(1, at = seq(min(data$x), max(data$x), by = 2))
    for (j in seq_along(mems))
      lines(data$x, model_fits[[mems[j]]]$predictions,
            col = fpal[j], lwd = 2.2, lty = fam_lty[j])
    points(data$x, data$y, pch = 21, bg = "white", col = "black", cex = 1.2, lwd = 1)
    r2v <- round(metrics_df$R2[match(mems, metrics_df$Model)], 4)
    legend("topright",
           legend = paste0(short_labels[mems], "  R2=", r2v),
           col = fpal, lwd = 2, lty = fam_lty[seq_along(mems)],
           cex = 0.63, bg = "white", y.intersp = 0.95)
  }
  mtext("Lactation Curve Models by Mathematical Family", outer = TRUE, cex = 1.05, font = 2)
  message("Saved: Fig04_Family_Panels.png")
}

# -----------------------------------------------------------------------------
# FIG 5 -- Residual diagnostics for top models (up to 4)
# -----------------------------------------------------------------------------
plot_fig5 <- function(model_fits, metrics_df, out_dir) {
  top_n <- head(metrics_df$Model, min(4, nrow(metrics_df)))
  for (mn in top_n) {
    lbl  <- short_labels[mn]
    safe <- gsub("[^A-Za-z0-9]","_", mn)
    open_png(file.path(out_dir, paste0("Fig05_Residuals_", safe, ".png")), w = 10, h = 8.5)
    oldpar5 <- par(no.readonly = TRUE)
    on.exit(par(oldpar5), add = TRUE)
    par(mfrow = c(2,2), mar = c(4.5,4.8,3.5,1.5), oma = c(0,0,2.5,0),
        mgp = c(2.8,0.7,0), las = 1, cex.axis = 0.85, cex.lab = 0.92)
    fit_ <- model_fits[[mn]]$model
    res  <- residuals(fit_)
    fv   <- fitted(fit_)
    r2v  <- round(metrics_df$R2[metrics_df$Model == mn], 4)
    plot(fv, res, xlab = "Fitted Values (kg/day)", ylab = "Residuals (kg/day)",
         main = paste0(lbl," - Residuals vs Fitted"),
         pch = 21, bg = "#1F77B4CC", col = "#1F77B4", cex = 1.3)
    abline(h = 0, lty = 2, col = "red", lwd = 1.5)
    lines(lowess(fv, res), col = "red", lwd = 2)
    qqnorm(res, main = paste0(lbl," - Normal Q-Q"),
           pch = 21, bg = "#D62728CC", col = "#D62728", cex = 1.3,
           xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
    qqline(res, col = "blue", lwd = 2, lty = 2)
    plot(fv, sqrt(abs(res)), xlab = "Fitted Values",
         ylab = "sqrt(|Residuals|)", main = paste0(lbl," - Scale-Location"),
         pch = 21, bg = "#2CA02CCC", col = "#2CA02C", cex = 1.3)
    lines(lowess(fv, sqrt(abs(res))), col = "red", lwd = 2)
    plot(seq_along(res), res, xlab = "Observation Index (Fortnight)",
         ylab = "Residuals (kg/day)", main = paste0(lbl," - Residuals vs Time Order"),
         pch = 21, bg = "#9467BDCC", col = "#9467BD", cex = 1.3, type = "b")
    abline(h = 0, lty = 2, col = "red", lwd = 1.5)
    lines(lowess(seq_along(res), res), col = "red", lwd = 2)
    mtext(paste0("Residual Diagnostics - ", lbl, "  (R2 = ", r2v,")"),
          outer = TRUE, cex = 0.95, font = 2, line = 0.8)
    dev.off()
    message("Saved: Fig05_Residuals_", safe, ".png")
  }
}

# -----------------------------------------------------------------------------
# FIG 6 -- Residual bubble chart
# -----------------------------------------------------------------------------
plot_fig6 <- function(data, model_fits, metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig06_Residual_BubbleChart.png"), w = 13, h = 7.5)
  on.exit(dev.off())
  n_fit   <- nrow(metrics_df)
  n_obs   <- length(data$x)
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(5,9.5,3.5,2.5), mgp = c(3,0.6,0), las = 1, cex.axis = 0.72, cex.lab = 0.88)
  rmat    <- do.call(rbind, lapply(names(model_fits), function(mn)
               model_fits[[mn]]$predictions - data$y))
  max_abs <- max(abs(rmat), na.rm = TRUE)
  plot(NA, xlim = c(0.5, n_obs + 0.5), ylim = c(0.5, n_fit + 0.5),
       xlab = "Fortnight", ylab = "",
       main = paste0("Residuals (Predicted - Actual) Across ", n_fit, " Model(s)"),
       xaxt = "n", yaxt = "n")
  axis(1, at = data$x, cex.axis = 0.72)
  axis(2, at = 1:n_fit, labels = rev(metrics_df$Label), cex.axis = 0.70, las = 2)
  abline(v = data$x,  col = "grey93", lwd = 0.5)
  abline(h = 1:n_fit, col = "grey88", lwd = 0.6)
  for (i in seq_len(n_fit)) {
    mn  <- metrics_df$Model[n_fit + 1 - i]
    res <- model_fits[[mn]]$predictions - data$y
    bg_ <- ifelse(res >= 0, "#2CA02C80","#D6272880")
    fg_ <- ifelse(res >= 0, "#2CA02C",  "#D62728")
    symbols(data$x, rep(i, n_obs), circles = sqrt(abs(res)/max_abs)*0.40,
            inches = FALSE, add = TRUE, bg = bg_, fg = fg_)
  }
  legend("topright",
         legend = c("Over-predicted (+)","Under-predicted (-)"),
         pch = 21, pt.bg = c("#2CA02C80","#D6272880"),
         col = c("#2CA02C","#D62728"), pt.cex = 1.8, cex = 0.75, bg = "white")
  mtext("Circle area proportional to |residual|", side = 1, line = 3.8, cex = 0.70, col = "grey40")
  message("Saved: Fig06_Residual_BubbleChart.png")
}

# -----------------------------------------------------------------------------
# FIG 7 -- R2 and Adjusted-R2 bar chart
# -----------------------------------------------------------------------------
plot_fig7 <- function(metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig07_R2_AdjR2.png"), w = 13, h = 6.5)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(7,4.8,3.5,1.5), mgp = c(3,0.7,0), las = 2, cex.axis = 0.72, cex.lab = 0.92)
  bx <- barplot(rbind(metrics_df$R2, metrics_df$AdjR2), beside = TRUE,
                col = c("#1F77B4CC","#FF7F0ECC"), border = c("#1F77B4","#FF7F0E"),
                ylim = c(0,1.15), names.arg = rep("", nrow(metrics_df)),
                ylab = "Coefficient of Determination",
                main = paste0("R2 and Adjusted R2 for ", nrow(metrics_df), " Lactation Curve Model(s)"))
  text(colMeans(bx), -0.055, labels = metrics_df$Label,
       srt = 45, adj = 1, xpd = TRUE, cex = 0.70)
  abline(h = c(0.90,0.95,1.00), lty = 3, col = "grey70", lwd = 0.8)
  legend("topleft", legend = c("R2","Adjusted R2"),
         fill = c("#1F77B4CC","#FF7F0ECC"), border = c("#1F77B4","#FF7F0E"),
         cex = 0.82, bg = "white")
  message("Saved: Fig07_R2_AdjR2.png")
}

# -----------------------------------------------------------------------------
# FIG 8 -- RMSE bar chart
# -----------------------------------------------------------------------------
plot_fig8 <- function(metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig08_RMSE.png"), w = 13, h = 6.5)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(7,4.8,3.5,1.5), mgp = c(3,0.7,0), las = 2, cex.axis = 0.72, cex.lab = 0.92)
  bcols <- colorRampPalette(c("#2CA02C","#FFBB78","#D62728"))(nrow(metrics_df))
  bp <- barplot(metrics_df$RMSE, col = bcols, border = NA,
                ylim = c(0, max(metrics_df$RMSE)*1.25),
                names.arg = rep("", nrow(metrics_df)),
                ylab = "RMSE (kg/day)",
                main = paste0("Root Mean Square Error (RMSE) - ", nrow(metrics_df), " Lactation Model(s)"))
  text(bp, -max(metrics_df$RMSE)*0.06, labels = metrics_df$Label,
       srt = 45, adj = 1, xpd = TRUE, cex = 0.70)
  text(bp, metrics_df$RMSE + max(metrics_df$RMSE)*0.03,
       labels = round(metrics_df$RMSE,4), cex = 0.58, col = "grey20")
  abline(h = min(metrics_df$RMSE), lty = 2, col = "navy", lwd = 1.2)
  mtext(paste0("Best RMSE: ", round(min(metrics_df$RMSE),4),
               " - ", metrics_df$Label[which.min(metrics_df$RMSE)]),
        side = 3, line = 0.2, cex = 0.72, col = "navy")
  message("Saved: Fig08_RMSE.png")
}

# -----------------------------------------------------------------------------
# FIG 9 -- AIC and BIC bar chart
# -----------------------------------------------------------------------------
plot_fig9 <- function(metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig09_AIC_BIC.png"), w = 13, h = 6.5)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(7,4.8,3.5,1.5), mgp = c(3,0.7,0), las = 2, cex.axis = 0.72, cex.lab = 0.92)
  ylo <- min(c(metrics_df$AIC, metrics_df$BIC))
  yhi <- max(c(metrics_df$AIC, metrics_df$BIC))
  pad <- (yhi - ylo) * 0.15
  ylo <- ylo - pad; yhi <- yhi + pad
  bx2 <- barplot(rbind(metrics_df$AIC, metrics_df$BIC), beside = TRUE,
                 col = c("#17BECFCC","#BCBD22CC"), border = c("#17BECF","#BCBD22"),
                 ylim = c(ylo, yhi), names.arg = rep("", nrow(metrics_df)),
                 ylab = "Information Criterion Value",
                 main = paste0("AIC and BIC - ", nrow(metrics_df), " Lactation Curve Model(s)"))
  text(colMeans(bx2), ylo - pad*0.3, labels = metrics_df$Label,
       srt = 45, adj = 1, xpd = TRUE, cex = 0.70)
  abline(h = 0, lty = 1, col = "grey50", lwd = 0.6)
  legend("bottomleft", legend = c("AIC","BIC"),
         fill = c("#17BECFCC","#BCBD22CC"), border = c("#17BECF","#BCBD22"),
         cex = 0.82, bg = "white")
  mtext("Lower values = better fit", side = 3, line = 0.1, cex = 0.72, col = "grey40")
  message("Saved: Fig09_AIC_BIC.png")
}

# -----------------------------------------------------------------------------
# FIG 10 -- Durbin-Watson statistic bar chart
# -----------------------------------------------------------------------------
plot_fig10 <- function(metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig10_DurbinWatson.png"), w = 13, h = 6.5)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(7,4.8,3.5,1.5), mgp = c(3,0.7,0), las = 2, cex.axis = 0.72, cex.lab = 0.92)
  dw_col <- ifelse(metrics_df$DW >= 1.5 & metrics_df$DW <= 2.5, "#2CA02C99",
            ifelse(metrics_df$DW < 1.5, "#D6272899","#FF7F0E99"))
  bp3 <- barplot(metrics_df$DW, col = dw_col, border = gsub("99$","", dw_col),
                 ylim = c(0, max(metrics_df$DW)*1.22),
                 names.arg = rep("", nrow(metrics_df)),
                 ylab = "Durbin-Watson Statistic",
                 main = "Durbin-Watson Statistic - Serial Autocorrelation Diagnostic")
  text(bp3, -max(metrics_df$DW)*0.06, labels = metrics_df$Label,
       srt = 45, adj = 1, xpd = TRUE, cex = 0.70)
  rect(par("usr")[1], 1.5, par("usr")[2], 2.5, col = "#2CA02C12", border = NA)
  abline(h = 2.0,        lty = 1, col = "black",   lwd = 1.5)
  abline(h = c(1.5,2.5), lty = 2, col = "#D62728", lwd = 1.2)
  legend("topright",
         legend = c("Acceptable (1.5-2.5)","DW=2 ideal",
                    "Positive autocorr (<1.5)","Negative autocorr (>2.5)"),
         fill   = c("#2CA02C20",NA,"#D6272899","#FF7F0E99"),
         border = c("#2CA02C",NA,"#D62728","#FF7F0E"),
         lty = c(NA,1,NA,NA), lwd = c(NA,1.5,NA,NA), col = c(NA,"black",NA,NA),
         cex = 0.72, bg = "white", merge = FALSE)
  message("Saved: Fig10_DurbinWatson.png")
}

# -----------------------------------------------------------------------------
# FIG 11 -- R2 vs RMSE bubble chart coloured by model family
# -----------------------------------------------------------------------------
plot_fig11 <- function(metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig11_R2_RMSE_Bubble.png"), w = 10, h = 7.5)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(5,5.2,3.5,1.5), mgp = c(3,0.7,0), las = 1, cex.axis = 0.85, cex.lab = 0.95)
  fam_assign <- rep("Other", nrow(metrics_df))
  for (fam in names(families))
    fam_assign[metrics_df$Model %in% families[[fam]]] <- fam
  pt_cols <- fam_cols[fam_assign]; pt_cols[is.na(pt_cols)] <- "grey50"
  plot(metrics_df$RMSE, metrics_df$R2, type = "n",
       xlab = "RMSE (kg/day)", ylab = "R2",
       main = "Model Performance: R2 vs RMSE\n(bubble size = number of parameters)")
  abline(v = mean(metrics_df$RMSE), lty = 3, col = "grey65")
  abline(h = mean(metrics_df$R2),   lty = 3, col = "grey65")
  symbols(metrics_df$RMSE, metrics_df$R2,
          circles = sqrt(metrics_df$npar)*0.009,
          inches = FALSE, add = TRUE,
          bg = paste0(pt_cols,"99"), fg = pt_cols, lwd = 1.5)
  text(metrics_df$RMSE, metrics_df$R2, labels = metrics_df$Label, cex = 0.58,
       pos = ifelse(metrics_df$RMSE > mean(metrics_df$RMSE), 2, 4), col = "grey20")
  legend("bottomleft", legend = names(fam_cols),
         fill = paste0(fam_cols,"99"), border = fam_cols,
         title = "Model Family", cex = 0.72, bg = "white")
  message("Saved: Fig11_R2_RMSE_Bubble.png")
}

# -----------------------------------------------------------------------------
# FIG 12 -- Multi-metric ranking dot-plot
# -----------------------------------------------------------------------------
plot_fig12 <- function(metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig12_ModelRanking.png"), w = 12, h = 8)
  on.exit(dev.off())
  n_fit <- nrow(metrics_df)
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(4.5,8.5,3.5,1.5), mgp = c(3,0.7,0), las = 1, cex.axis = 0.78, cex.lab = 0.90)
  rk <- data.frame(
    R2    = rank(-metrics_df$R2,    ties.method = "min"),
    AdjR2 = rank(-metrics_df$AdjR2, ties.method = "min"),
    RMSE  = rank( metrics_df$RMSE,  ties.method = "min"),
    AIC   = rank( metrics_df$AIC,   ties.method = "min"),
    BIC   = rank( metrics_df$BIC,   ties.method = "min"),
    DW    = rank(-abs(metrics_df$DW - 2), ties.method = "min")
  )
  ord    <- order(rowMeans(as.matrix(rk)))
  rk_mat <- as.matrix(rk)[ord, , drop = FALSE]
  plabels <- metrics_df$Label[ord]
  mnames  <- c("R2","Adj-R2","RMSE","AIC","BIC","D-W")
  rcols   <- c("#1F77B4","#FF7F0E","#2CA02C","#D62728","#9467BD","#8C564B")
  plot(NA, xlim = c(0.5, n_fit+0.5), ylim = c(0.5, 6.5),
       xlab = "Rank  (1 = best)", ylab = "",
       main = "Model Ranking Across Six Performance Metrics",
       xaxt = "n", yaxt = "n")
  axis(1, at = 1:n_fit, cex.axis = 0.72)
  axis(2, at = 1:6, labels = rev(mnames), cex.axis = 0.82, las = 2)
  abline(v = 1:n_fit, col = "grey93", lwd = 0.4)
  abline(h = 1:6,     col = "grey88", lwd = 0.6)
  for (met in 1:6) {
    yp <- 7 - met
    for (i in 1:n_fit) {
      points(rk_mat[i, met], yp, pch = 21, col = rcols[met],
             bg = paste0(rcols[met],"88"), cex = 1.8)
      text(rk_mat[i, met], yp, labels = substr(plabels[i],1,4),
           cex = 0.38, col = "white", font = 2)
    }
  }
  mtext("Left-to-right = best to poorest average rank across all 6 metrics",
        side = 1, line = 3.2, cex = 0.70, col = "grey35")
  message("Saved: Fig12_ModelRanking.png")
}

# -----------------------------------------------------------------------------
# FIG 13 -- Predicted vs actual scatter (one panel per model)
# -----------------------------------------------------------------------------
plot_fig13 <- function(data, model_fits, metrics_df, out_dir) {
  n_fit    <- length(model_fits)
  n_cols   <- min(5, n_fit)
  n_rows   <- ceiling(n_fit / n_cols)
  open_png(file.path(out_dir, "Fig13_Pred_vs_Actual.png"),
           w = 3 * n_cols, h = 3 * n_rows + 1)
  on.exit(dev.off())
  mn_names <- names(model_fits)
  mcols    <- setNames(pal20[seq_along(mn_names)], mn_names)
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mfrow = c(n_rows, n_cols), mar = c(3.2,3.5,2.8,0.8), oma = c(2.5,2.5,3,0),
      mgp = c(1.8,0.45,0), las = 1, cex.axis = 0.72, cex.lab = 0.80)
  all_vals <- c(data$y, unlist(lapply(model_fits, `[[`, "predictions")))
  ax_lim   <- c(floor(min(all_vals))-0.3, ceiling(max(all_vals))+0.3)
  for (mn in mn_names) {
    pred <- model_fits[[mn]]$predictions
    r2v  <- round(metrics_df$R2[metrics_df$Model == mn], 4)
    rv   <- round(metrics_df$RMSE[metrics_df$Model == mn], 4)
    plot(data$y, pred, xlab = "", ylab = "", main = short_labels[mn],
         xlim = ax_lim, ylim = ax_lim,
         pch = 21, bg = paste0(mcols[mn],"CC"), col = mcols[mn], cex = 1.1,
         cex.main = 0.82)
    abline(0, 1, lty = 2, col = "grey50", lwd = 1.0)
    lines(lowess(data$y, pred), col = "red", lwd = 1.3)
    legend("topleft", legend = c(paste0("R2=",r2v), paste0("RMSE=",rv)),
           cex = 0.58, bty = "n", text.col = "grey20")
  }
  mtext("Actual Milk Yield (kg/day)",    outer=TRUE, side=1, cex=0.88, line=0.8)
  mtext("Predicted Milk Yield (kg/day)", outer=TRUE, side=2, cex=0.88, line=0.8)
  mtext("Predicted vs Actual Values - Lactation Curve Models",
        outer=TRUE, cex=1.0, font=2, line=1.2)
  message("Saved: Fig13_Pred_vs_Actual.png")
}

# -----------------------------------------------------------------------------
# FIG 14 -- Prediction correlation heatmap
# -----------------------------------------------------------------------------
plot_fig14 <- function(model_fits, out_dir) {
  if (length(model_fits) < 2) {
    message("  Fig14 skipped: need at least 2 fitted models for correlation heatmap.")
    return(invisible(NULL))
  }
  open_png(file.path(out_dir, "Fig14_Correlation_Heatmap.png"), w = 10, h = 9)
  on.exit(dev.off())
  mn_names <- names(model_fits)
  pred_mat <- do.call(cbind, lapply(mn_names, function(mn)
    model_fits[[mn]]$predictions))
  colnames(pred_mat) <- short_labels[mn_names]
  cor_mat <- cor(pred_mat)
  n_m     <- ncol(cor_mat)
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(8,8,3.5,5), mgp = c(2.5,0.6,0), cex.axis = 0.62)
  image(1:n_m, 1:n_m, t(cor_mat[n_m:1, ]),
        col  = colorRampPalette(c("#D62728","white","#1F77B4"))(100),
        zlim = c(-1,1), xaxt = "n", yaxt = "n", xlab = "", ylab = "",
        main = paste0("Pearson Correlation of Predictions Among ", n_m, " Models"))
  axis(1, at = 1:n_m, labels = colnames(cor_mat),      las = 2, cex.axis = 0.60)
  axis(2, at = 1:n_m, labels = rev(rownames(cor_mat)), las = 2, cex.axis = 0.60)
  for (i in 1:n_m) for (j in 1:n_m)
    text(j, n_m+1-i, sprintf("%.2f", cor_mat[i,j]),
         cex = 0.40, col = ifelse(abs(cor_mat[i,j]) > 0.80,"white","black"))
  usr <- par("usr")
  bar_x0 <- usr[2] + (usr[2]-usr[1])*0.02
  bar_x1 <- usr[2] + (usr[2]-usr[1])*0.07
  bar_y   <- seq(usr[3], usr[4], length.out = 101)
  bar_cols <- colorRampPalette(c("#D62728","white","#1F77B4"))(100)
  for (k in 1:100)
    rect(bar_x0, bar_y[k], bar_x1, bar_y[k+1], col = bar_cols[k], border = NA, xpd = TRUE)
  rect(bar_x0, usr[3], bar_x1, usr[4], border = "grey50", xpd = TRUE)
  text(bar_x1 + (usr[2]-usr[1])*0.025,
       c(usr[3], (usr[3]+usr[4])/2, usr[4]),
       labels = c("-1","0","1"), cex = 0.65, xpd = TRUE)
  message("Saved: Fig14_Correlation_Heatmap.png")
}

# -----------------------------------------------------------------------------
# FIG 15 -- Peak yield and time-to-peak bar charts
# -----------------------------------------------------------------------------
plot_fig15 <- function(data, model_fits, metrics_df, out_dir) {
  open_png(file.path(out_dir, "Fig15_Peak_Yield_Time.png"), w = 13, h = 6.5)
  on.exit(dev.off())
  x_fine  <- seq(min(data$x), max(data$x), length.out = 500)
  pk_yld  <- numeric(nrow(metrics_df))
  pk_time <- numeric(nrow(metrics_df))
  for (i in seq_len(nrow(metrics_df))) {
    mn  <- metrics_df$Model[i]
    pf  <- approx(data$x, model_fits[[mn]]$predictions, xout = x_fine)$y
    pk  <- which.max(pf)
    pk_yld[i]  <- pf[pk]
    pk_time[i] <- x_fine[pk]
  }
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mfrow = c(1,2), mar = c(7,4.8,3.5,1.5), oma = c(0,0,2.5,0),
      mgp = c(3,0.7,0), las = 2, cex.axis = 0.70, cex.lab = 0.90)
  bcols <- pal20[seq_len(nrow(metrics_df))]
  bpy <- barplot(pk_yld, col = bcols, border = NA,
                 ylim = c(0, max(pk_yld)*1.25),
                 names.arg = rep("", nrow(metrics_df)),
                 ylab = "Peak Milk Yield (kg/day)", main = "Predicted Peak Yield")
  text(bpy, -max(pk_yld)*0.06, labels = metrics_df$Label,
       srt = 45, adj = 1, xpd = TRUE, cex = 0.68)
  abline(h = max(data$y), lty = 2, col = "red", lwd = 1.2)
  text(bpy, pk_yld + max(pk_yld)*0.025,
       labels = round(pk_yld,2), cex = 0.52, col = "grey20")
  mtext(paste0("Observed max: ", max(data$y), " kg/day"),
        side = 3, line = -1.5, cex = 0.65, col = "red", adj = 0.98)
  bpt <- barplot(pk_time, col = bcols, border = NA,
                 ylim = c(0, max(pk_time)*1.25),
                 names.arg = rep("", nrow(metrics_df)),
                 ylab = "Time to Peak (fortnight)", main = "Predicted Time to Peak")
  text(bpt, -max(pk_time)*0.06, labels = metrics_df$Label,
       srt = 45, adj = 1, xpd = TRUE, cex = 0.68)
  abline(h = data$x[which.max(data$y)], lty = 2, col = "red", lwd = 1.2)
  text(bpt, pk_time + max(pk_time)*0.025,
       labels = round(pk_time,2), cex = 0.52, col = "grey20")
  mtext(paste0("Observed peak: fortnight ", data$x[which.max(data$y)]),
        side = 3, line = -1.5, cex = 0.65, col = "red", adj = 0.98)
  mtext("Peak Yield and Time to Peak - Derived from Lactation Curve Models",
        outer = TRUE, cex = 1.0, font = 2)
  message("Saved: Fig15_Peak_Yield_Time.png")
}

# =============================================================================
# COMBINED CROSS-ANIMAL FIGURES
# =============================================================================

# -----------------------------------------------------------------------------
# Combined Fig A -- R2 comparison across all animals
# -----------------------------------------------------------------------------
plot_cross_animal_R2 <- function(all_animal_results, base_out_dir) {
  animals   <- names(all_animal_results)
  n_animals <- length(animals)
  ref_order <- all_animal_results[[1]]$metrics_df$Label
  r2_matrix <- do.call(cbind, lapply(all_animal_results, function(res) {
    r2 <- setNames(res$metrics_df$R2, res$metrics_df$Label)
    r2[ref_order]
  }))
  rownames(r2_matrix) <- ref_order; colnames(r2_matrix) <- animals
  n_models <- nrow(r2_matrix)
  pal_anim <- colorRampPalette(c("#1F77B4","#D62728","#2CA02C","#9467BD",
                                  "#FF7F0E","#8C564B","#E377C2","#17BECF"))(n_animals)
  fname <- normalizePath(file.path(base_out_dir, "COMBINED_Fig_R2_CrossAnimal.png"),
                         mustWork = FALSE)
  open_png(fname, w = max(12, n_models * 0.65), h = 7)
  on.exit(dev.off())
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(8,5,4,1.5), mgp = c(3.2,0.7,0), las = 2, cex.axis = 0.72, cex.lab = 0.90)
  bx <- barplot(t(r2_matrix), beside = TRUE, col = rep(pal_anim, each = 1),
                border = NA, ylim = c(0,1.18),
                names.arg = rep("", n_models),
                ylab = "R2",
                main = paste0("R2 Comparison Across Animals - ", n_models, " Model(s)"))
  group_centers <- colMeans(matrix(bx, nrow = n_animals))
  text(group_centers, -0.07, labels = rownames(r2_matrix),
       srt = 45, adj = 1, xpd = TRUE, cex = 0.68)
  abline(h = c(0.90,0.95,1.00), lty = 3, col = "grey70", lwd = 0.8)
  legend("topright", legend = animals, fill = pal_anim, border = NA,
         cex = 0.78, bg = "white", title = "Animal")
  message("Saved: COMBINED_Fig_R2_CrossAnimal.png")
}

# -----------------------------------------------------------------------------
# Combined Fig B -- RMSE comparison across all animals
# -----------------------------------------------------------------------------
plot_cross_animal_RMSE <- function(all_animal_results, base_out_dir) {
  animals   <- names(all_animal_results)
  n_animals <- length(animals)
  ref_order <- all_animal_results[[1]]$metrics_df$Label
  rmse_matrix <- do.call(cbind, lapply(all_animal_results, function(res) {
    rmse <- setNames(res$metrics_df$RMSE, res$metrics_df$Label)
    rmse[ref_order]
  }))
  rownames(rmse_matrix) <- ref_order; colnames(rmse_matrix) <- animals
  n_models <- nrow(rmse_matrix)
  pal_anim <- colorRampPalette(c("#1F77B4","#D62728","#2CA02C","#9467BD",
                                  "#FF7F0E","#8C564B","#E377C2","#17BECF"))(n_animals)
  fname <- normalizePath(file.path(base_out_dir, "COMBINED_Fig_RMSE_CrossAnimal.png"),
                         mustWork = FALSE)
  open_png(fname, w = max(12, n_models * 0.65), h = 7)
  on.exit(dev.off())
  y_max <- max(rmse_matrix, na.rm = TRUE)
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(8,5,4,1.5), mgp = c(3.2,0.7,0), las = 2, cex.axis = 0.72, cex.lab = 0.90)
  bx <- barplot(t(rmse_matrix), beside = TRUE, col = rep(pal_anim, each = 1),
                border = NA, ylim = c(0, y_max*1.25),
                names.arg = rep("", n_models),
                ylab = "RMSE (kg/day)",
                main = paste0("RMSE Comparison Across Animals - ", n_models, " Model(s)"))
  group_centers <- colMeans(matrix(bx, nrow = n_animals))
  text(group_centers, -y_max*0.06, labels = rownames(rmse_matrix),
       srt = 45, adj = 1, xpd = TRUE, cex = 0.68)
  legend("topright", legend = animals, fill = pal_anim, border = NA,
         cex = 0.78, bg = "white", title = "Animal")
  message("Saved: COMBINED_Fig_RMSE_CrossAnimal.png")
}

# -----------------------------------------------------------------------------
# Combined Fig C -- Best-model overlay across all animals
# -----------------------------------------------------------------------------
plot_best_model_overlay <- function(animal_data_list, all_animal_results, base_out_dir) {
  animals   <- names(all_animal_results)
  n_animals <- length(animals)
  pal_anim  <- colorRampPalette(c("#1F77B4","#D62728","#2CA02C","#9467BD",
                                   "#FF7F0E","#8C564B","#E377C2","#17BECF"))(n_animals)
  fname <- normalizePath(file.path(base_out_dir, "COMBINED_Fig_BestModel_Overlay.png"),
                         mustWork = FALSE)
  open_png(fname, w = 11, h = 7)
  on.exit(dev.off())
  all_y <- unlist(lapply(animal_data_list, `[[`, "y"))
  all_x <- unlist(lapply(animal_data_list, `[[`, "x"))
  y_min <- min(all_y)*0.90; y_max <- max(all_y)*1.12
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)
  par(mar = c(4.5,4.8,3.5,1.5), mgp = c(3,0.7,0), las = 1, cex.axis = 0.85)
  plot(NA, xlim = range(all_x) + c(-0.3,0.3), ylim = c(y_min, y_max),
       xlab = "Fortnight (Days in Milk index)", ylab = "Milk Yield (kg/day)",
       main = "Best-Fit Model per Animal - Overlay", xaxt = "n")
  axis(1, at = sort(unique(all_x)))
  leg_txt <- character(n_animals)
  for (j in seq_along(animals)) {
    id      <- animals[j]
    res     <- all_animal_results[[id]]
    anim    <- animal_data_list[[id]]
    best_m  <- res$metrics_df$Model[1]
    best_l  <- res$metrics_df$Label[1]
    best_r2 <- round(res$metrics_df$R2[1], 4)
    pred    <- res$model_fits[[best_m]]$predictions
    col_j   <- pal_anim[j]
    points(anim$x, anim$y, pch = 21, bg = col_j, col = col_j, cex = 1.2)
    lines(anim$x, pred, col = col_j, lwd = 2.2)
    leg_txt[j] <- sprintf("%s  [%s, R2=%.4f]", id, best_l, best_r2)
  }
  legend("topright", legend = leg_txt, col = pal_anim, lwd = 2.2,
         pch = 21, pt.bg = pal_anim, cex = 0.70, bg = "white",
         title = "Animal  [Best model, R2]")
  mtext("Points = observed; Lines = best-fitting model per animal",
        side = 1, line = 3.3, cex = 0.72, col = "grey40")
  message("Saved: COMBINED_Fig_BestModel_Overlay.png")
}
