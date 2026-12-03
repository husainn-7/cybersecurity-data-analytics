# ==================================================
# CYBERSECURITY DATA ANALYTICS
# Stage 07 - Machine Learning Dataset Preparation
# ==================================================

library(tidyverse)
library(lubridate)

df <- readRDS(
  "data/processed/merged_cybersecurity_data.rds"
)

# ================= MODERN DATASETS =================

modern <- df |>
  filter(Source %in% c("part2", "part3"))

cat("Modern source records:", nrow(modern), "\n")

# ================= NUMERICAL QUALITY =================

modern <- modern |>
  mutate(
    
    Ambiguous_Ransom = str_detect(
      coalesce(Ransom_Raw, ""),
      regex("\\$|USD|[kK]$", ignore_case = TRUE)
    ),
    
    Ransom = if_else(
      Ambiguous_Ransom,
      NA_real_,
      Ransom
    ),
    
    DownTime = if_else(
      Extreme_DownTime,
      NA_real_,
      DownTime
    )
  )

# Require a valid regression target.
# Never impute missing target values.

modern <- modern |>
  filter(
    !is.na(Loss),
    is.finite(Loss),
    Loss >= 0,
    !Extreme_Loss,
    !is.na(Date)
  )

# ================= FEATURE SELECTION =================

# Explicit feature selection prevents accidental
# leakage through raw values or quality flags.

early_prediction <- modern |>
  select(
    Incident_ID,
    Source,
    Date,
    Country,
    Server_Family,
    Encoding,
    Year,
    Month,
    Quarter,
    Day,
    DayOfWeek,
    Weekend,
    Loss
  )

# ================= POST-INCIDENT DATASET =================

post_incident <- modern |>
  filter(
    !is.na(Ransom),
    !is.na(DownTime),
    is.finite(Ransom),
    is.finite(DownTime)
  ) |>
  select(
    Incident_ID,
    Source,
    Date,
    Country,
    Server_Family,
    Encoding,
    Year,
    Month,
    Quarter,
    Day,
    DayOfWeek,
    Weekend,
    Ransom,
    DownTime,
    Loss
  )

# ================= VALIDATION =================

stopifnot(
  !anyNA(early_prediction$Loss),
  !anyNA(post_incident$Loss),
  !anyNA(post_incident$Ransom),
  !anyNA(post_incident$DownTime),
  all(post_incident$Loss >= 0),
  all(post_incident$Ransom >= 0),
  all(post_incident$DownTime >= 0)
)

# ================= FAIR COMPARISON COHORT =================

# Both experiments can later be evaluated
# using exactly the same incident records.

comparison_cohort <- early_prediction |>
  semi_join(
    post_incident |>
      select(Incident_ID),
    by = "Incident_ID"
  )

stopifnot(
  nrow(comparison_cohort) == nrow(post_incident)
)

# ================= DATASET SUMMARY =================

ml_report <- tibble(
  
  Dataset = c(
    "Early Prediction",
    "Post-Incident Estimation",
    "Matched Comparison Cohort"
  ),
  
  Records = c(
    nrow(early_prediction),
    nrow(post_incident),
    nrow(comparison_cohort)
  ),
  
  Columns = c(
    ncol(early_prediction),
    ncol(post_incident),
    ncol(comparison_cohort)
  )
)

cat("\n========================================\n")
cat("MACHINE LEARNING DATASET REPORT\n")
cat("========================================\n")

print(ml_report, width = Inf)

# ================= TEMPORAL COVERAGE =================

temporal_report <- post_incident |>
  count(Source, Year, name = "Records")

cat("\nTEMPORAL COVERAGE\n")

print(temporal_report, n = Inf)

# ================= EXPORT =================

write_csv(
  early_prediction,
  "data/processed/ml_early_prediction.csv"
)

write_csv(
  post_incident,
  "data/processed/ml_post_incident.csv"
)

write_csv(
  comparison_cohort,
  "data/processed/ml_comparison_cohort.csv"
)

write_csv(
  ml_report,
  "reports/ml_dataset_summary.csv"
)

write_csv(
  temporal_report,
  "reports/ml_temporal_coverage.csv"
)

cat("\n========================================\n")
cat("ML DATASET PREPARATION COMPLETE\n")
cat("========================================\n")

cat("\nEarly prediction records:",
    nrow(early_prediction), "\n")

cat("Post-incident records:",
    nrow(post_incident), "\n")

cat("Matched comparison records:",
    nrow(comparison_cohort), "\n")

cat("\nExported machine learning datasets:\n")

print(
  list.files(
    "data/processed",
    pattern = "^ml_"
  )
)