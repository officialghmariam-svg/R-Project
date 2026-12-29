# Helper functions

# Graph colors
class_colors <- c(Real = "#1F5557", Fake = "#D2432E")

# Clean text
clean_text <- function(x) {
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  trimws(gsub("[[:space:]]+", " ", x))
}

# Count a pattern
count_pattern <- function(x, pattern) {
  x[is.na(x)] <- ""
  matches <- gregexpr(pattern, x, perl = TRUE)
  sapply(matches, function(m) sum(m > 0))
}

# Count words
count_words <- function(x) {
  count_pattern(x, "\\S+")
}

# Mode
get_mode <- function(x) {
  counts <- table(x)
  as.numeric(names(counts)[which.max(counts)])
}

# Count outliers
count_outliers <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  iqr <- q[2] - q[1]
  sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
}

# Statistics for one column
describe_column <- function(x) {
  c(Min     = min(x),
    Q1      = unname(quantile(x, 0.25)),
    Median  = median(x),
    Average = mean(x),
    Mode    = get_mode(x),
    Q3      = unname(quantile(x, 0.75)),
    Max     = max(x),
    Std.Dev = sd(x),
    Skewness = mean((x - mean(x))^3) / sd(x)^3,
    Outliers = count_outliers(x))
}

# Save a graph
save_plot <- function(name, draw, width = 9, height = 6) {
  png(file.path("output", "figures", paste0(name, ".png")),
      width = width, height = height, units = "in", res = 150)
  on.exit(dev.off())
  draw()
}

save_table <- function(table_data, name) {
  write.csv(table_data, file.path("output", "tables", paste0(name, ".csv")),
            row.names = FALSE)
}

# Random split
split_random <- function(classes, share = 0.7) {
  rows_by_class <- split(seq_along(classes), classes)
  unlist(lapply(rows_by_class, function(rows) {
    sample(rows, round(share * length(rows)))
  }), use.names = FALSE)
}

# Split by company
split_by_company <- function(company, share = 0.7) {
  companies <- unique(company)
  which(company %in% sample(companies, round(share * length(companies))))
}

# Balance training data
balance_training <- function(train, ratio) {
  fake_rows <- which(train$class == "Fake")
  real_rows <- which(train$class == "Real")
  train[c(fake_rows, sample(real_rows, ratio * length(fake_rows))), ]
}

# Model scores (Fake class)
get_metrics <- function(actual, predicted) {
  found      <- sum(actual == "Fake" & predicted == "Fake")
  called     <- sum(predicted == "Fake")
  accuracy   <- mean(actual == predicted)
  precision  <- if (called == 0) 0 else found / called
  recall     <- found / sum(actual == "Fake")
  f_measure  <- if (found == 0) 0 else 2 * precision * recall / (precision + recall)
  c(Accuracy = accuracy, Error = 1 - accuracy, Precision = precision,
    Recall = recall, F_Measure = f_measure)
}
