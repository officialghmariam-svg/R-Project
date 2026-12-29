# Run the whole project

# Install missing packages
packages <- c("corrplot", "car", "cluster", "e1071", "rpart", "class",
              "knitr", "rmarkdown")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

# Build the documentation
rmarkdown::render("documentation.Rmd", quiet = TRUE, envir = globalenv())
# Show the main results
source("R/06_show_results.R")
cat("\nDone. Open documentation.html\n")
