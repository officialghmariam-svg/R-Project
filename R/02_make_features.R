# 02_make_features.R - turn the text into numbers (needs 01 first)

# Everything written in the ad, except the company profile
ad_text <- paste(data$title, data$description,
                 ifelse(is.na(data$requirements), "", data$requirements),
                 ifelse(is.na(data$benefits), "", data$benefits))

# Fields that a company can leave empty in the form
optional_fields <- c("location", "department", "company_profile", "requirements",
                     "benefits", "industry", "job_function",
                     "required_experience")

features <- data.frame(
  # Ten numeric variables
  title_words        = count_words(data$title),
  profile_words      = count_words(data$company_profile),
  description_words  = count_words(data$description),
  requirements_words = count_words(data$requirements),
  benefits_words     = count_words(data$benefits),
  exclamation_marks  = count_pattern(ad_text, "!"),
  dollar_signs       = count_pattern(ad_text, "\\$"),
  capital_words      = count_pattern(ad_text, "\\b[A-Z]{4,}\\b"),
  # The authors of the data replaced emails, links and phones with codes
  contact_links      = count_pattern(ad_text, "#(EMAIL|URL|PHONE)_"),
  empty_fields       = rowSums(is.na(data[optional_fields])),
  # Five yes/no variables (1 = yes, 0 = no)
  has_logo      = data$has_company_logo,
  has_questions = data$has_questions,
  has_salary    = as.numeric(!is.na(data$salary_range)),
  remote_work   = data$telecommuting,
  in_us         = as.numeric(data$country == "US"),
  class         = data$class)

numeric_columns <- names(features)[1:10]
yes_no_columns  <- names(features)[11:15]

# Ads with the same company profile belong to the same company.
# Ads without a profile are treated as separate companies.
company <- ifelse(is.na(data$company_profile),
                  paste("no profile", seq_len(nrow(data))), data$company_profile)

# Most counts have many small values and a few huge ones. log1p(x) = log(1 + x)
# pulls the huge values closer, so they do not control the distances in
# K-means and KNN.
model_data <- features
model_data[numeric_columns] <- log1p(features[numeric_columns])

stopifnot(!any(is.na(features)), nrow(features) == nrow(data))
write.csv(features, "data/features.csv", row.names = FALSE)
