# 01_clean_data.R - read the raw data and clean it
source("R/functions.R")

# ---- Read ("" means the field was left empty, so it becomes NA) ----
data_raw <- read.csv("data/fake_job_postings.csv", stringsAsFactors = FALSE,
                     encoding = "UTF-8", na.strings = c("", "NA"))
names(data_raw)[names(data_raw) == "function."] <- "job_function"
data <- data_raw

# Missing values in each column, for real and for fake ads
missing_table <- data.frame(
  Variable = names(data_raw),
  Missing  = colSums(is.na(data_raw)),
  Percent_real = round(100 * colMeans(is.na(data_raw[data_raw$fraudulent == 0, ])), 1),
  Percent_fake = round(100 * colMeans(is.na(data_raw[data_raw$fraudulent == 1, ])), 1),
  row.names = NULL)
save_table(missing_table, "missing_values")

# ---- 1. Clean the text columns ----
text_columns <- names(data)[sapply(data, is.character)]
data[text_columns] <- lapply(data[text_columns], clean_text)

# ---- 2. Remove repeated ads ----
# The same ad is often posted again for another city. Two ads are the same
# when their description is the same (ignoring capital letters).
data <- data[!is.na(data$description), ]
rows_with_text <- nrow(data)
data <- data[!duplicated(tolower(data$description)), ]
rows_repeated <- rows_with_text - nrow(data)

# ---- 3. Repair the salary column ----
# A good value looks like "40000-50000". Excel changed some values to dates
# ("9-Dec"), and "0-0" is not a real salary. These become missing.
salary_given  <- !is.na(data$salary_range)
salary_format <- grepl("^[0-9]+-[0-9]+$", data$salary_range)
bad_salary    <- salary_given & (!salary_format | data$salary_range == "0-0")
data$salary_range[bad_salary] <- NA

# ---- 4. Country = the first part of location ("US, NY, New York" -> "US") ----
data$country <- trimws(sub(",.*", "", data$location))
data$country[is.na(data$country) | data$country == ""] <- "Not given"

# ---- 5. Missing categories get their own name ----
# They are not filled with the most common value, because an empty field can
# itself be a warning sign.
data$employment_type[is.na(data$employment_type)] <- "Not given"
unknown_education <- is.na(data$required_education) |
  data$required_education == "Unspecified"
data$required_education[unknown_education] <- "Not given"

# ---- 6. The class ----
data$class <- factor(ifelse(data$fraudulent == 1, "Fake", "Real"),
                     levels = c("Real", "Fake"))
rownames(data) <- NULL

# ---- 7. Validate: the script stops here if something is wrong ----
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
