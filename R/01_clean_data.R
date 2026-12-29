# Clean the data
source("R/functions.R")

# Read data
data_raw <- read.csv("data/fake_job_postings.csv", stringsAsFactors = FALSE,
                     encoding = "UTF-8", na.strings = c("", "NA"))
names(data_raw)[names(data_raw) == "function."] <- "job_function"
data <- data_raw

# Missing values
missing_table <- data.frame(
  Variable = names(data_raw),
  Missing  = colSums(is.na(data_raw)),
  Percent_real = round(100 * colMeans(is.na(data_raw[data_raw$fraudulent == 0, ])), 1),
  Percent_fake = round(100 * colMeans(is.na(data_raw[data_raw$fraudulent == 1, ])), 1),
  row.names = NULL)
save_table(missing_table, "missing_values")

# Clean text
text_columns <- names(data)[sapply(data, is.character)]
data[text_columns] <- lapply(data[text_columns], clean_text)

# Remove repeated ads
data <- data[!is.na(data$description), ]
rows_with_text <- nrow(data)
data <- data[!duplicated(tolower(data$description)), ]
rows_repeated <- rows_with_text - nrow(data)

# Fix salary
salary_given  <- !is.na(data$salary_range)
salary_format <- grepl("^[0-9]+-[0-9]+$", data$salary_range)
bad_salary    <- salary_given & (!salary_format | data$salary_range == "0-0")
data$salary_range[bad_salary] <- NA

# Get country
data$country <- trimws(sub(",.*", "", data$location))
data$country[is.na(data$country) | data$country == ""] <- "Not given"

# Name empty categories
data$employment_type[is.na(data$employment_type)] <- "Not given"
unknown_education <- is.na(data$required_education) |
  data$required_education == "Unspecified"
data$required_education[unknown_education] <- "Not given"

# Class: Real / Fake
data$class <- factor(ifelse(data$fraudulent == 1, "Fake", "Real"),
                     levels = c("Real", "Fake"))
rownames(data) <- NULL

# Check the data
stopifnot(!any(is.na(data$description)),
          !any(duplicated(tolower(data$description))),
          !any(is.na(data$class)),
          all(data$has_company_logo %in% c(0, 1)))

cleaning_log <- data.frame(
  Step = c("Ads in the raw file", "Removed: no description",
           "Removed: same description as another ad", "Ads after cleaning",
           "Salary values changed to missing (dates and 0-0)"),
  Count = c(nrow(data_raw), nrow(data_raw) - rows_with_text, rows_repeated,
            nrow(data), sum(bad_salary)))
save_table(cleaning_log, "cleaning_log")
print(cleaning_log)
