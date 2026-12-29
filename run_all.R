# run_all.R - runs the whole project and builds documentation.html
# Open R_Project_Fake_Jobs.Rproj first, then run: source("run_all.R")

# Install only the packages that are missing
packages <- c("corrplot", "car", "cluster", "e1071", "rpart", "class",
              "knitr", "rmarkdown")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

# documentation.Rmd runs the scripts in the R folder in order, saves the graphs and
# tables in the output folder, and writes the documentation around the results
rmarkdown::render("documentation.Rmd", quiet = TRUE, envir = globalenv())
cat("Done. Open documentation.html\n")
