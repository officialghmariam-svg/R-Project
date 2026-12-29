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

This installs any missing packages, runs every script and creates `documentation.html`. It takes a few minutes.
Internet is needed only if packages are missing.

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
| `documentation.Rmd` | Runs the scripts and writes the documentation |
| `documentation.html` | The final documentation |
| `documentation.pdf` | The same documentation, designed for printing (not created by `run_all.R`) |
| `output/` | Graphs and tables, created by the code |

## Data source

Employment Scam Aegean Dataset (EMSCAD), University of the Aegean. Version from Kaggle:
https://www.kaggle.com/datasets/shivamb/real-or-fake-fake-jobposting-prediction

The CSV file was downloaded from a public copy of it on GitHub: https://github.com/abbylmm/fake_job_posting

## How AI was used

Claude (an AI assistant by Anthropic) was used to suggest the topic and to write the R code and the text of
the documentation, based on the project instructions.

What the author did: _write here what you checked, changed or added before submitting._
