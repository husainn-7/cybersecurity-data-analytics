# ==================================================
# CYBERSECURITY DATA ANALYTICS
# Stage 04 - Dataset Integration
# ==================================================

library(tidyverse)
library(lubridate)

# ================= LOAD CLEANED DATA =================

cleaned_datasets <- readRDS(
  "data/processed/cleaned_parts.rds"
)

# ================= VERIFY SCHEMA =================

reference_columns <- names(cleaned_datasets[[1]])

schema_valid <- all(
  map_lgl(
    cleaned_datasets,
    function(df) {
      identical(names(df), reference_columns)
    }
  )
)

stopifnot(schema_valid)

cat("Schema verification: PASSED\n")

# ================= MERGE DATASETS =================

merged_data <- bind_rows(cleaned_datasets)

expected_rows <- sum(
  map_int(cleaned_datasets, nrow)
)

stopifnot(nrow(merged_data) == expected_rows)

cat("Dataset integration: PASSED\n")

# ================= FEATURE ENGINEERING =================

merged_data <- merged_data |>
  mutate(
    
    Incident_ID = row_number(),
    
    Year = year(Date),
    
    Month = month(Date),
    
    Quarter = quarter(Date),
    
    Day = day(Date),
    
    DayOfWeek = wday(
      Date,
      label = TRUE,
      abbr = FALSE,
      week_start = 1
    ),
    
    Weekend = wday(
      Date,
      week_start = 1
    ) >= 6,
    
    Server_Family = case_when(
      
      str_detect(WebServer, "^apache") ~ "Apache",
      
      str_detect(WebServer, "^iis") ~ "Microsoft IIS",
      
      str_detect(WebServer, "nginx") ~ "Nginx",
      
      str_detect(WebServer, "^litespeed") ~ "LiteSpeed",
      
      str_detect(WebServer, "^openresty") ~ "OpenResty",
      
      is.na(WebServer) ~ NA_character_,
      
      TRUE ~ "Other"
    ),
    
    Ransom_Missing = is.na(Ransom),
    
    DownTime_Missing = is.na(DownTime),
    
    Loss_Missing = is.na(Loss),
    
    Quality_Flag =
      Invalid_Date |
      Ransom_Unresolved |
      DownTime_Unresolved |
      Loss_Unresolved |
      Extreme_DownTime |
      Extreme_Loss
  ) |>
  relocate(Incident_ID, Source, Date)

# ================= INTEGRATION VERIFICATION =================

stopifnot(
  nrow(merged_data) == expected_rows,
  !anyDuplicated(merged_data$Incident_ID),
  inherits(merged_data$Date, "Date"),
  is.numeric(merged_data$Ransom),
  is.numeric(merged_data$DownTime),
  is.numeric(merged_data$Loss)
)

# ================= DUPLICATE INVESTIGATION =================

# Compare standardised records without source identifiers.
# Do not automatically remove them, as they may represent
# separate incidents or incomplete records.

incident_columns <- c(
  "Date",
  "Notify",
  "URL",
  "IP",
  "Country",
  "WebServer",
  "Encoding",
  "Ransom",
  "DownTime",
  "Loss"
)

duplicate_report <- merged_data |>
  group_by(across(all_of(incident_columns))) |>
  summarise(
    Record_Count = n(),
    Source_Count = n_distinct(Source),
    .groups = "drop"
  ) |>
  filter(Record_Count > 1)

cat("\nPotential duplicate groups:",
    nrow(duplicate_report), "\n")

cat("Groups appearing across multiple sources:",
    sum(duplicate_report$Source_Count > 1), "\n")

# ================= MISSING VALUE REPORT =================

final_missing_report <- tibble(
  
  Column = names(merged_data),
  
  Missing = map_int(
    merged_data,
    function(x) sum(is.na(x))
  )
  
) |>
  mutate(
    Missing_Percentage = round(
      Missing / nrow(merged_data) * 100,
      2
    )
  ) |>
  arrange(desc(Missing_Percentage))

# ================= SOURCE SUMMARY =================

source_summary <- merged_data |>
  group_by(Source) |>
  summarise(
    
    Records = n(),
    
    Earliest_Date = min(Date, na.rm = TRUE),
    
    Latest_Date = max(Date, na.rm = TRUE),
    
    Unique_Countries = n_distinct(
      Country,
      na.rm = TRUE
    ),
    
    Unique_WebServers = n_distinct(
      WebServer,
      na.rm = TRUE
    ),
    
    Missing_Ransom = sum(is.na(Ransom)),
    
    Missing_DownTime = sum(is.na(DownTime)),
    
    Missing_Loss = sum(is.na(Loss)),
    
    Flagged_Records = sum(Quality_Flag),
    
    .groups = "drop"
  )

# ================= ANNUAL INCIDENT REPORT =================

annual_report <- merged_data |>
  count(
    Source,
    Year,
    name = "Incident_Records"
  ) |>
  arrange(Year, Source)

# ================= QUALITY SUMMARY =================

quality_summary <- tibble(
  
  Total_Records = nrow(merged_data),
  
  Total_Columns = ncol(merged_data),
  
  Unique_Countries = n_distinct(
    merged_data$Country,
    na.rm = TRUE
  ),
  
  Unique_WebServers = n_distinct(
    merged_data$WebServer,
    na.rm = TRUE
  ),
  
  Invalid_Dates = sum(is.na(merged_data$Date)),
  
  Flagged_Records = sum(merged_data$Quality_Flag),
  
  Complete_Numerical_Records = sum(
    complete.cases(
      merged_data[
        c("Ransom", "DownTime", "Loss")
      ]
    )
  ),
  
  Potential_Duplicate_Groups =
    nrow(duplicate_report),
  
  Cross_Source_Duplicate_Groups =
    sum(duplicate_report$Source_Count > 1)
)

# ================= PRINT RESULTS =================

cat("\n========================================\n")
cat("CYBERSECURITY DATA INTEGRATION REPORT\n")
cat("========================================\n")

print(quality_summary, width = Inf)

cat("\nSOURCE SUMMARY\n")

print(source_summary, width = Inf)

cat("\nFINAL MISSING VALUE REPORT\n")

print(final_missing_report, n = Inf)

cat("\nANNUAL INCIDENT RECORDS\n")

print(annual_report, n = Inf)

cat("\nSERVER FAMILY DISTRIBUTION\n")

print(
  merged_data |>
    count(Server_Family, sort = TRUE),
  n = Inf
)

# ================= EXPORT DATA =================

saveRDS(
  merged_data,
  "data/processed/merged_cybersecurity_data.rds"
)

write_csv(
  merged_data,
  "data/processed/merged_cybersecurity_data.csv"
)

write_csv(
  final_missing_report,
  "reports/final_missing_value_report.csv"
)

write_csv(
  source_summary,
  "reports/integrated_source_summary.csv"
)

write_csv(
  annual_report,
  "reports/annual_incident_report.csv"
)

write_csv(
  quality_summary,
  "reports/integration_quality_summary.csv"
)

write_csv(
  duplicate_report,
  "reports/potential_duplicate_groups.csv"
)

cat("\n========================================\n")
cat("DATA INTEGRATION COMPLETE\n")
cat("========================================\n")

cat("Records:", nrow(merged_data), "\n")
cat("Columns:", ncol(merged_data), "\n")

cat("\nGenerated datasets:\n")

print(list.files("data/processed"))