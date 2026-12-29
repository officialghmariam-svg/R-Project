# 03_explore_data.R - statistics, graphs and correlation (needs 01 and 02 first)
library(corrplot)
library(car)

# ---- Class distribution ----
class_table <- data.frame(
  Class   = levels(data$class),
  Count   = as.vector(table(data$class)),
  Percent = as.vector(round(prop.table(table(data$class)) * 100, 2)))
save_table(class_table, "class_distribution")
print(class_table)

# ---- Attribute statistics (sapply runs describe_column on every column) ----
statistics <- as.data.frame(t(sapply(features[numeric_columns], describe_column)))
statistics <- cbind(Variable = rownames(statistics), round(statistics, 2))
save_table(statistics, "statistics")
print(statistics, row.names = FALSE)

# Average of every variable inside each class
class_averages <- as.data.frame(t(
  sapply(features[c(numeric_columns, yes_no_columns)],
         function(x) tapply(x, features$class, mean))))
class_averages <- cbind(Variable = rownames(class_averages), round(class_averages, 2))
save_table(class_averages, "class_averages")

# ---- Labels used on the graphs ----
axis_labels <- c(
  title_words = "Words in the title", profile_words = "Words in the company profile",
  description_words = "Words in the description",
  requirements_words = "Words in the requirements",
  benefits_words = "Words in the benefits", exclamation_marks = "Exclamation marks",
  dollar_signs = "Dollar signs", capital_words = "Words in capital letters",
  contact_links = "Emails, links and phones", empty_fields = "Empty fields")

histogram_titles <- c(
  title_words = "Most titles have 2 to 4 words",
  profile_words = "Many ads have no profile",
  description_words = "Most have under 250 words",
  requirements_words = "Requirements are often short",
  benefits_words = "Benefits are often empty",
  exclamation_marks = "Most ads have no ! at all",
  dollar_signs = "Few ads mention dollars",
  capital_words = "Capital words are rare",
  contact_links = "Most ads have no contacts",
  empty_fields = "Empty fields are common")

boxplot_titles <- c(
  title_words = "Titles are the same length",
  profile_words = "Fake ads often hide the company",
  description_words = "Fake descriptions are shorter",
  requirements_words = "Fake ads ask for less",
  benefits_words = "Benefits differ a little",
  exclamation_marks = "Real ads use more !",
  dollar_signs = "Dollar signs are rare in both",
  capital_words = "Fake ads use more capitals",
  contact_links = "The medians are equal",
  empty_fields = "Fake ads leave more empty")

# ---- Histograms ----
# The highest 1% of values are left out of the graph so the rest can be seen
save_plot("histograms", width = 10, height = 6, draw = function() {
  par(mfrow = c(3, 4), mar = c(4.5, 4.2, 3, 1))
  for (column in numeric_columns) {
    x <- features[[column]]
    x <- x[x <= quantile(x, 0.99)]
    # Small counts get one bar for each number
    bars <- if (max(x) <= 15) seq(-0.5, max(x) + 0.5) else 25
    hist(x, breaks = bars, col = "#4A4945", border = "white",
         main = histogram_titles[column], xlab = axis_labels[column], ylab = "Ads")
  }
})

# ---- Two-variable histograms ----
# Draws two histograms on the same axes; see-through colors show the overlap
two_histograms <- function(x1, x2, names, colors, title, xlab, limit) {
  breaks <- seq(0, limit, length.out = 26)
  h1 <- hist(x1[x1 <= limit], breaks = breaks, plot = FALSE)
  h2 <- hist(x2[x2 <= limit], breaks = breaks, plot = FALSE)
  fills <- adjustcolor(colors, alpha.f = 0.55)
  plot(h1, freq = FALSE, col = fills[1], border = "white", main = title,
       xlab = xlab, ylab = "Density", ylim = c(0, max(h1$density, h2$density)))
  plot(h2, freq = FALSE, col = fills[2], border = "white", add = TRUE)
  legend("topright", legend = names, fill = fills, border = NA, bty = "n")
}

save_plot("two_variable_histograms", width = 11, height = 5, draw = function() {
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
  is_fake <- features$class == "Fake"
  two_histograms(features$profile_words[!is_fake], features$profile_words[is_fake],
                 c("Real", "Fake"), class_colors,
                 "Most fake ads have an empty company profile",
                 "Words in the company profile", limit = 300)
  two_histograms(features$description_words, features$requirements_words,
                 c("Description", "Requirements"), c("#D9A33B", "#6C6A9C"),
                 "Descriptions are longer than requirements",
                 "Words", limit = 500)
})

# ---- Box plots by class (extreme values are not drawn) ----
save_plot("boxplots", width = 10, height = 6, draw = function() {
  par(mfrow = c(3, 4), mar = c(4.5, 4.2, 3, 1))
  for (column in numeric_columns) {
    boxplot(features[[column]] ~ features$class, col = class_colors,
            outline = FALSE, main = boxplot_titles[column], xlab = "",
            ylab = axis_labels[column])
  }
})

# ---- Pie charts ----
draw_pie <- function(counts, labels, colors, title) {
  percent <- round(100 * counts / sum(counts), 1)
  pie(counts, labels = paste0(labels, "\n", percent, "%"), col = colors,
      border = "white", main = title)
}

save_plot("pie_charts", width = 13, height = 4.8, draw = function() {
  par(mfrow = c(1, 3), mar = c(1, 3, 3, 3), cex = 1)
  draw_pie(table(features$class), names(class_colors), class_colors,
           "Only a few ads are fake")
  logo_colors <- c("#CDC8BC", "#D9A33B")
  logo_counts <- table(features$class, features$has_logo)
  draw_pie(logo_counts["Real", ], c("No logo", "Logo"), logo_colors,
           "Most real ads have a logo")
  draw_pie(logo_counts["Fake", ], c("No logo", "Logo"), logo_colors,
           "Most fake ads do not")
})

# ---- Percentile plots, one line for each class ----
percentile_titles <- c(
  title_words = "Titles: almost no difference",
  profile_words = "Fake profiles are shorter",
  description_words = "Fake descriptions are shorter",
  requirements_words = "Fake requirements are shorter",
  benefits_words = "Benefits: small difference",
  exclamation_marks = "Real ads use more !",
  dollar_signs = "Fake ads mention $ more",
  capital_words = "Fake ads use more capitals",
  contact_links = "Fake ads give more contacts",
  empty_fields = "Fake ads leave more empty")

save_plot("percentile_plots", width = 10, height = 6, draw = function() {
  par(mfrow = c(3, 4), mar = c(4.5, 4.2, 3, 1))
  percentiles <- seq(0, 0.99, by = 0.01)
  for (column in numeric_columns) {
    values <- tapply(features[[column]], features$class, quantile, percentiles)
    plot(percentiles * 100, values$Real, type = "l", lwd = 2,
         col = class_colors["Real"], ylim = range(values),
         xlab = "Percentile", ylab = axis_labels[column],
         main = percentile_titles[column])
    lines(percentiles * 100, values$Fake, lwd = 2, col = class_colors["Fake"])
    legend("topleft", names(class_colors), col = class_colors, lwd = 2, bty = "n")
  }
})

# ---- Warning signs: how many ads are fake with and without each sign ----
fake_percent <- function(sign) {
  c(With = 100 * mean(features$class[sign] == "Fake"),
    Without = 100 * mean(features$class[!sign] == "Fake"))
}
warning_signs <- as.data.frame(t(sapply(list(
  "No company profile"       = features$profile_words == 0,
  "No company logo"          = features$has_logo == 0,
  "Salary is given"          = features$has_salary == 1,
  "Located in the US"        = features$in_us == 1,
  "No screening questions"   = features$has_questions == 0,
  "Remote work"              = features$remote_work == 1,
  "Has an exclamation mark"  = features$exclamation_marks > 0), fake_percent)))
warning_signs <- cbind(Sign = rownames(warning_signs), round(warning_signs, 1))
save_table(warning_signs, "warning_signs")
print(warning_signs, row.names = FALSE)

save_plot("warning_signs", width = 10, height = 5.5, draw = function() {
  par(mar = c(4.5, 12, 3, 2))
  values <- t(as.matrix(warning_signs[nrow(warning_signs):1, c("Without", "With")]))
  bars <- barplot(values, beside = TRUE, horiz = TRUE, las = 1, border = NA,
                  names.arg = rev(warning_signs$Sign), xlim = c(0, 17),
                  col = c("#CDC8BC", class_colors["Fake"]),
                  xlab = "Fake ads (%)",
                  main = "A missing profile or logo is the strongest warning sign")
  text(values, bars, paste0(format(values, nsmall = 1), "%"), pos = 4, cex = 0.85)
  legend("bottomright", c("Ads with the sign", "Other ads"), border = NA, bty = "n",
         fill = c(class_colors["Fake"], "#CDC8BC"))
})

# ---- Words that are more common in fake ads ----
# For each ad, take its different words, then find the percent of ads of each
# class that contain the word
word_percent <- function(texts) {
  texts <- gsub("#[A-Z]+_[0-9a-f]+#?", " ", texts)   # remove the contact codes
  words <- strsplit(tolower(texts), "[^a-z]+")
  words <- lapply(words, unique)
  100 * table(unlist(words)) / length(texts)
}
real_words <- word_percent(ad_text[data$class == "Real"])
fake_words <- word_percent(ad_text[data$class == "Fake"])
common <- intersect(names(real_words), names(fake_words))
common <- common[nchar(common) > 3]
word_table <- data.frame(Word = common,
                         Real = as.vector(real_words[common]),
                         Fake = as.vector(fake_words[common]))
word_table$Difference <- word_table$Fake - word_table$Real
word_table <- word_table[order(-word_table$Difference), ][1:12, ]
word_table[-1] <- round(word_table[-1], 1)
save_table(word_table, "fake_words")
print(word_table, row.names = FALSE)

save_plot("fake_words", width = 9, height = 6, draw = function() {
  par(mar = c(4.5, 8, 3, 2))
  values <- t(as.matrix(word_table[nrow(word_table):1, c("Real", "Fake")]))
  barplot(values, beside = TRUE, horiz = TRUE, las = 1, border = NA,
          names.arg = rev(word_table$Word), col = class_colors,
          xlab = "Ads that contain the word (%)",
          main = "Words that appear more often in fake ads")
  legend("bottomright", c("Fake", "Real"), fill = rev(class_colors),
         border = NA, bty = "n")
})

# ---- Correlation matrix ----
correlations <- cor(features[numeric_columns])
save_table(cbind(Variable = rownames(correlations),
                 as.data.frame(round(correlations, 2))), "correlations")

save_plot("correlation_matrix", width = 8, height = 8, draw = function() {
  corrplot(correlations, method = "color", type = "upper", diag = FALSE,
           col = colorRampPalette(c("#D2432E", "white", "#1F5557"))(200),
           addCoef.col = "black", number.cex = 0.8, tl.col = "black",
           mar = c(0, 0, 2, 0),
           title = "The text variables are only weakly correlated")
})

# ---- Matrix scatterplots ----
# 300 ads of each class, because thousands of points would cover each other
set.seed(123)
plot_rows <- unlist(lapply(split(seq_len(nrow(features)), features$class),
                           sample, size = 300))
draw_scatter_matrix <- function(columns, title) {
  scatterplotMatrix(model_data[plot_rows, columns],
                    groups = model_data$class[plot_rows], col = class_colors,
                    pch = c(1, 17), cex = 0.7, smooth = FALSE, regLine = FALSE,
                    main = title)
}
save_plot("scatter_matrix_1", width = 9, height = 9, draw = function() {
  draw_scatter_matrix(c("profile_words", "description_words",
                        "requirements_words", "empty_fields"),
                      "Fake ads gather where the profile is empty (log scale)")
})
save_plot("scatter_matrix_2", width = 9, height = 9, draw = function() {
  draw_scatter_matrix(c("title_words", "exclamation_marks", "capital_words",
                        "contact_links"),
                      "Writing style does not separate the classes (log scale)")
})
