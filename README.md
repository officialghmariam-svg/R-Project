# Real or Fake? Detecting Fake Job Ads

R Programming Project (908302), Al al-Bayt University
Student: Mariam Ghazzawi

## How to run it

1. Install R and RStudio.
2. Open `R_Project_Fake_Jobs.Rproj`.
3. In the console, run:

```r
source("run_all.R")
```

This installs any missing packages, runs every script and creates `documentation.html`, a web version of the documentation. It takes a few minutes.
Internet is needed only if packages are missing.

To open all the code files in RStudio, run:

```r
for (f in list.files("R", full.names = TRUE)) file.edit(f)
```

## Files

| File | What it does |
|---|---|
| `data/fake_job_postings.csv` | Raw data |
| `data/features.csv` | The numbers made from the text, created by the code |
| `R/functions.R` | Helper functions |
| `R/01_clean_data.R` | Reads and cleans the data |
| `R/02_make_features.R` | Changes the text into numbers |
| `R/03_explore_data.R` | Statistics, graphs, correlation |
| `R/04_kmeans.R` | K-means with 2, 3, 4 and 5 clusters |
| `R/05_classification.R` | Naive Bayes, decision tree, KNN, SVM |
| `R/06_show_results.R` | Shows the main results in RStudio |
| `documentation.Rmd` | Runs the scripts and writes the documentation |
| `documentation.pdf` | The final documentation |
| `documentation.html` | The web version, created by `run_all.R` |
| `presentation.pdf` | The presentation slides |
| `output/` | Graphs and tables, created by the code |

## Data source

Employment Scam Aegean Dataset (EMSCAD), University of the Aegean. Version from Kaggle:
https://www.kaggle.com/datasets/shivamb/real-or-fake-fake-jobposting-prediction


## How AI was used

Claude (an AI assistant) was used to write the R code and the documentation, and to design the presentation.
