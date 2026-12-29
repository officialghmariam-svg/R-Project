# Text to numbers

# Full ad text
ad_text <- paste(data$title, data$description,
                 ifelse(is.na(data$requirements), "", data$requirements),
                 ifelse(is.na(data$benefits), "", data$benefits))

# Optional fields
optional_fields <- c("location", "department", "company_profile", "requirements",
                     "benefits", "industry", "job_function",
                     "required_experience")

features <- data.frame(
  # Counts
  title_words        = count_words(data$title),
  profile_words      = count_words(data$company_profile),
  description_words  = count_words(data$description),
  requirements_words = count_words(data$requirements),
  benefits_words     = count_words(data$benefits),
  exclamation_marks  = count_pattern(ad_text, "!"),
  dollar_signs       = count_pattern(ad_text, "\\$"),
  capital_words      = count_pattern(ad_text, "\\b[A-Z]{4,}\\b"),
  contact_links      = count_pattern(ad_text, "#(EMAIL|URL|PHONE)_"),
  empty_fields       = rowSums(is.na(data[optional_fields])),
  # Yes / no (1 / 0)
  has_logo      = data$has_company_logo,
  has_questions = data$has_questions,
  has_salary    = as.numeric(!is.na(data$salary_range)),
  remote_work   = data$telecommuting,
  in_us         = as.numeric(data$country == "US"),
  class         = data$class)

numeric_columns <- names(features)[1:10]
yes_no_columns  <- names(features)[11:15]

# Company of each ad
company <- ifelse(is.na(data$company_profile),
                  paste("no profile", seq_len(nrow(data))), data$company_profile)

# Reduce very large values
model_data <- features
model_data[numeric_columns] <- log1p(features[numeric_columns])

stopifnot(!any(is.na(features)), nrow(features) == nrow(data))
write.csv(features, "data/features.csv", row.names = FALSE)
