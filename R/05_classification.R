# 05_classification.R - predict Real or Fake with four algorithms
# (needs 01 and 02 first)
library(e1071)   # naiveBayes and svm
library(rpart)   # decision tree
library(class)   # knn

variable_names <- c(numeric_columns, yes_no_columns)

# Choose the best k for KNN with leave-one-out on the training data only
choose_k <- function(train_x, train_y) {
  k_values <- seq(1, 15, by = 2)
  f_values <- sapply(k_values, function(k) {
    get_metrics(train_y, knn.cv(train_x, train_y, k = k))["F_Measure"]
  })
  k_values[which.max(f_values)]
}

# Train the four algorithms and return their predictions for the test data
predict_all <- function(train, test) {
  # KNN uses distances, so its variables are scaled.
  # The test data is scaled with the mean and sd of the training data.
  train_x <- scale(train[variable_names])
  test_x <- scale(test[variable_names], center = attr(train_x, "scaled:center"),
                  scale = attr(train_x, "scaled:scale"))
  list(
    "Naive Bayes" = predict(naiveBayes(class ~ ., data = train), test),
    "Decision Tree" = predict(rpart(class ~ ., data = train, method = "class"),
                              test, type = "class"),
    "KNN" = knn(train_x, test_x, train$class, k = choose_k(train_x, train$class)),
    "Support Vector Machine" = predict(svm(class ~ ., data = train), test))
}

# ---- One split: 70% training, 30% test ----
# Only the training data is balanced (3 real ads for each fake ad).
# The test data keeps the true share of fake ads, like in real life.
real_per_fake <- 3
set.seed(123)
train_rows <- split_random(model_data$class)
train_all <- model_data[train_rows, ]
test      <- model_data[-train_rows, ]
train     <- balance_training(train_all, real_per_fake)
best_k <- choose_k(scale(train[variable_names]), train$class)

predictions <- predict_all(train, test)
results <- as.data.frame(t(sapply(predictions, get_metrics, actual = test$class)))
results <- cbind(Algorithm = rownames(results), round(results, 3))
save_table(results, "results")
print(results, row.names = FALSE)

# Accuracy of always answering "Real": high, but it finds no fake ads
baseline_accuracy <- mean(test$class == "Real")
cat("Baseline accuracy:", round(baseline_accuracy, 3), " KNN k:", best_k, "\n")

confusion_matrices <- lapply(predictions, function(p) {
  table(Predicted = p, Actual = test$class)
})
print(confusion_matrices)

# ---- Repeat with 20 random splits, then with 20 splits by company ----
# In the second test, the companies in the test data are new to the model
repeat_splits <- function(make_split) {
  runs <- lapply(1:20, function(seed) {
    set.seed(seed)
    rows <- make_split()
    test_part <- model_data[-rows, ]
    train_part <- balance_training(model_data[rows, ], real_per_fake)
    sapply(predict_all(train_part, test_part), get_metrics, actual = test_part$class)
  })
  simplify2array(runs)   # measure x algorithm x split
}
by_random  <- repeat_splits(function() split_random(model_data$class))
by_company <- repeat_splits(function() split_by_company(company))

average_of <- function(runs, measure) round(rowMeans(runs[measure, , ]), 3)
sd_of <- function(runs, measure) round(apply(runs[measure, , ], 1, sd), 3)
repeated_table <- data.frame(
  Algorithm = results$Algorithm,
  Precision = average_of(by_random, "Precision"),
  Recall    = average_of(by_random, "Recall"),
  F_random  = average_of(by_random, "F_Measure"),
  F_random_sd = sd_of(by_random, "F_Measure"),
  F_new_companies = average_of(by_company, "F_Measure"),
  F_new_companies_sd = sd_of(by_company, "F_Measure"))
save_table(repeated_table, "repeated_splits")
print(repeated_table, row.names = FALSE)

# ---- What balancing changes (decision tree on the same test data) ----
set.seed(123)
training_versions <- list(balance_training(train_all, 1), train, train_all)
balance_table <- as.data.frame(t(sapply(training_versions, function(part) {
  tree <- rpart(class ~ ., data = part, method = "class")
  get_metrics(test$class, predict(tree, test, type = "class"))
})))
balance_table <- cbind(Training_data = c("1 real ad for each fake ad",
                                         "3 real ads for each fake ad",
                                         "All real ads (not balanced)"),
                       round(balance_table, 3))
save_table(balance_table, "balance_comparison")
print(balance_table, row.names = FALSE)

# ---- Graphs ----
save_plot("model_comparison", width = 10, height = 5.5, draw = function() {
  par(mar = c(4, 4.5, 3, 1))
  values <- t(as.matrix(results[c("Accuracy", "Precision", "Recall")]))
  colors <- c("#CDC8BC", "#D9A33B", "#D2432E")
  bars <- barplot(values, beside = TRUE, names.arg = results$Algorithm,
                  ylim = c(0, 1.15), yaxt = "n", col = colors, border = NA,
                  ylab = "Score",
                  main = "High accuracy hides low precision on fake ads")
  axis(2, at = seq(0, 1, 0.2), las = 1)
  text(bars, values + 0.035, sprintf("%.2f", values), cex = 0.9)
  legend("top", rownames(values), fill = colors, horiz = TRUE, bty = "n", border = NA)
})

tree <- rpart(class ~ ., data = train, method = "class")
# Percent of the total importance that each variable has in the tree
importance <- round(100 * tree$variable.importance / sum(tree$variable.importance), 1)
print(importance)

# For the graph, the same tree is built from the original counts instead of the
# log values, so the questions are easy to read. prune() keeps the main branches.
readable_tree <- rpart(class ~ ., data = features[rownames(train), ], method = "class")
readable_tree <- prune(readable_tree, cp = 0.02)
save_plot("decision_tree", width = 11, height = 7, draw = function() {
  par(mar = c(1, 1, 3, 1), xpd = NA)
  plot(readable_tree, uniform = TRUE, branch = 0.4, margin = 0.08,
       main = "The tree first asks if the ad has a company profile")
  text(readable_tree, use.n = TRUE, fancy = TRUE, all = TRUE, bg = "#F4F1EA",
       fwidth = 0.75, fheight = 0.98, cex = 0.85, pretty = 0)
})
print(readable_tree)
