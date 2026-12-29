# Show the main results in RStudio

# Data
cat("\n===== DATA =====\n")
cat("Ads before cleaning:", nrow(data_raw), "\n")
cat("Ads after cleaning: ", nrow(data), "\n")
cat("Fake ads:           ", sum(data$class == "Fake"),
    "(", class_table$Percent[2], "% )\n")

# Warning signs
cat("\n===== WARNING SIGNS (% fake) =====\n")
print(warning_signs, row.names = FALSE)

# K-means
cat("\n===== K-MEANS =====\n")
print(kmeans_comparison[c("k", "Silhouette", "Highest_fake_percent")], row.names = FALSE)

# Classification
cat("\n===== CLASSIFICATION =====\n")
print(results, row.names = FALSE)

# Best algorithm
best <- results[which.max(results$F_Measure), ]
cat("\nBEST ALGORITHM:", best$Algorithm, "\n")
cat("F-Measure:", best$F_Measure, " Precision:", best$Precision,
    " Recall:", best$Recall, "\n\n")
print(confusion_matrices[[best$Algorithm]])

# Graphs in the Plots tab
show_bars <- function(values, names, title, xlab) {
  par(mar = c(4, 11, 3, 2))
  barplot(rev(values), names.arg = rev(names), horiz = TRUE, las = 1, border = NA,
          col = ifelse(rev(values) == max(values), class_colors["Fake"], "#CDC8BC"),
          main = title, xlab = xlab, cex.names = 0.8)
}
graphs <- try({
  show_bars(warning_signs$With, warning_signs$Sign, "Warning signs", "Fake ads (%)")
  show_bars(results$F_Measure, results$Algorithm, "Best algorithm", "F-Measure")
}, silent = TRUE)
if (inherits(graphs, "try-error")) cat("\nMake the Plots tab bigger to see the graphs.\n")
