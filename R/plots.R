# Base-R graphics: no extra dependencies.
plot_benchmark <- function(summary, confusions, output) {
  palette <- c("#345B83", "#16877B", "#C47D46")
  metrics <- c("accuracy", "macro_precision", "macro_recall", "macro_f1")
  x <- t(as.matrix(summary[metrics])) * 100
  colnames(x) <- summary$model
  png(file.path(output, "comparison.png"), width = 1280, height = 780, res = 145)
  par(mar = c(5, 5, 5, 2), bg = "#FFFFFF", las = 1)
  pos <- barplot(t(x), beside = TRUE, col = palette[seq_len(nrow(summary))],
                 names.arg = c("Accuracy", "Macro precision", "Macro recall", "Macro F1"),
                 ylim = c(0, 115), ylab = "Score (%)", border = NA, axes = FALSE,
                 main = "Iris classification: out-of-fold results")
  axis(2, at = seq(0, 100, 20)); abline(h = 100, col = "#D5DCE4", lty = 2)
  text(pos, t(x) + 2.5, sprintf("%.1f", t(x)), cex = .7)
  legend("top", legend = summary$model, fill = palette[seq_len(nrow(summary))],
         horiz = TRUE, bty = "n", xpd = TRUE, cex = .84)
  mtext("Stratified 5-fold cross-validation | 150 held-out predictions per model", side = 3, line = .25, cex = .86)
  dev.off()

  models <- summary$model
  png(file.path(output, "confusion_matrices.png"), width = 560 * length(models), height = 620, res = 115)
  par(mfrow = c(1, length(models)), mar = c(5, 6, 4, 1), oma = c(0,2,2,0), bg = "white")
  shades <- colorRampPalette(c("#F2F7FC", "#205F82"))(51)
  for (model in models) {
    part <- confusions[confusions$model == model, ]
    cm <- xtabs(Freq ~ actual + predicted, part)
    n <- nrow(cm)
    plot.new(); plot.window(xlim = c(.5, n+.5), ylim = c(n+.5,.5), asp = 1)
    for (i in seq_len(n)) for (j in seq_len(n)) {
      count <- cm[i,j]
      rect(j-.5,i-.5,j+.5,i+.5,col=shades[count+1],border="white",lwd=2)
      text(j,i,count,col=if(count>25) "white" else "#16364A",cex=1.3,font=2)
    }
    axis(1, at = seq_len(n), labels = colnames(cm), tick = FALSE, cex.axis=1.0)
    axis(2, at = seq_len(n), labels = rownames(cm), tick = FALSE, las = 2, cex.axis=1.0)
    title(main=model, xlab="Predicted species")
  }
  mtext("Actual species", side=2, outer=TRUE, line=.5, font=2)
  mtext("Confusion matrices | all out-of-fold predictions", side=3, outer=TRUE, font=2, line=.2)
  dev.off()
}
