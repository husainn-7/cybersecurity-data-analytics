# ==================================================
# CYBERSECURITY DATA ANALYTICS
# Stage 03 - Data Cleaning
# ==================================================

library(tidyverse)
library(lubridate)

datasets <- readRDS(
  "data/processed/raw_import.rds"
)

# ================= MISSING VALUES =================

clean_missing <- function(x) {
  
  x <- str_trim(as.character(x))
  
  indicators <- c(
    "", "na", "n/a", "null", "unknown",
    "none", "nan", "-", "not available"
  )
  
  x[tolower(x) %in% indicators] <- NA_character_
  
  return(x)
}

# ================= DATE CLEANING =================

clean_date <- function(x, source) {
  
  if (source == "part2") {
    
    return(
      as.Date(
        suppressWarnings(as.numeric(x)),
        origin = "1899-12-30"
      )
    )
    
  }
  
  return(
    dmy(x, quiet = TRUE)
  )
}

# ================= COUNTRY CLEANING =================

clean_country <- function(x) {
  
  x <- str_to_title(str_squish(x))
  
  x <- case_when(
    
    x %in% c(
      "Usa", "Us", "United State",
      "United States", "United States Of America"
    ) ~ "United States",
    
    x %in% c(
      "Uk", "U.k.", "United Kingdom"
    ) ~ "United Kingdom",
    
    TRUE ~ x
  )
  
  return(x)
}

# ================= WEB SERVER CLEANING =================

clean_server <- function(x) {
  
  x <- str_to_lower(str_squish(x))
  
  invalid <- str_detect(
    x,
    "<script|</script|\\?\\.\\?|iis/hello"
  )
  
  x[which(invalid)] <- NA_character_
  
  x <- str_replace(
    x,
    "^microsoft-iis",
    "iis"
  )
  
  x <- str_replace(
    x,
    "^iis\\s+",
    "iis/"
  )
  
  return(x)
}

# ================= ENCODING CLEANING =================

clean_encoding <- function(x) {
  
  x <- str_to_upper(str_squish(x))
  
  x <- str_replace_all(x, "_", "-")
  
  x <- case_when(
    x == "UTF8" ~ "UTF-8",
    x == "UTF16" ~ "UTF-16",
    x == "UTF7" ~ "UTF-7",
    TRUE ~ x
  )
  
  invalid <- str_detect(
    x,
    "UNKNOWN-ENCODING|LITESPEED|\\\\X"
  )
  
  x[which(invalid | x == "N")] <- NA_character_
  
  return(x)
}

# ================= NUMERICAL CLEANING =================

clean_numeric <- function(x) {
  
  x <- str_trim(x)
  
  # Remove recognised currency prefixes
  
  x <- str_remove(
    x,
    regex("^(USD|\\$)\\s*", ignore_case = TRUE)
  )
  
  # Validate numeric format before removing commas
  
  valid_format <- str_detect(
    x,
    "^[+-]?(\\d+|\\d{1,3}(,\\d{3})+)(\\.\\d+)?$"
  )
  
  x[which(!valid_format)] <- NA_character_
  
  x <- str_remove_all(x, ",")
  
  values <- suppressWarnings(
    as.numeric(x)
  )
  
  # Invalid and negative values become NA
  
  values[!is.finite(values)] <- NA_real_
  
  values[which(values < 0)] <- NA_real_
  
  return(values)
}

# ================= CLEAN EACH DATASET =================

clean_dataset <- function(df, source_name) {
  
  original_rows <- nrow(df)
  
  # Remove exact duplicates before standardisation
  
  df <- distinct(df)
  
  duplicates_removed <- original_rows - nrow(df)
  
  # Preserve original numerical values
  
  df <- df |>
    mutate(
      Ransom_Raw = Ransom,
      DownTime_Raw = DownTime,
      Loss_Raw = Loss,
      Date_Raw = Date
    )
  
  # Standardise missing values in original columns
  
  original_columns <- c(
    "Date", "Notify", "URL", "IP",
    "Country", "WebServer", "Encoding",
    "Ransom", "DownTime", "Loss"
  )
  
  df <- df |>
    mutate(
      across(
        all_of(original_columns),
        clean_missing
      )
    )
  
  # Clean individual variables
  
  df <- df |>
    mutate(
      
      Date = clean_date(Date, source_name),
      
      Country = clean_country(Country),
      
      WebServer = clean_server(WebServer),
      
      Encoding = clean_encoding(Encoding),
      
      Ransom = clean_numeric(Ransom),
      
      DownTime = if_else(
        str_to_lower(DownTime) == "two",
        "2",
        DownTime
      ),
      
      DownTime = clean_numeric(DownTime),
      
      Loss = clean_numeric(Loss),
      
      Source = source_name
    )
  
  # Flag suspicious values without deleting records
  
  df <- df |>
    mutate(
      
      Invalid_Date = is.na(Date),
      
      Ransom_Unresolved =
        !is.na(clean_missing(Ransom_Raw)) &
        is.na(Ransom),
      
      DownTime_Unresolved =
        !is.na(clean_missing(DownTime_Raw)) &
        is.na(DownTime),
      
      Loss_Unresolved =
        !is.na(clean_missing(Loss_Raw)) &
        is.na(Loss),
      
      Extreme_DownTime =
        !is.na(DownTime) & DownTime >= 9999,
      
      Extreme_Loss =
        !is.na(Loss) & Loss >= 100000000
    )
  
  cat("\n----------------------------------------\n")
  cat("Dataset:", source_name, "\n")
  cat("Original rows:", original_rows, "\n")
  cat("Duplicates removed:", duplicates_removed, "\n")
  cat("Remaining rows:", nrow(df), "\n")
  cat("Invalid dates:", sum(df$Invalid_Date), "\n")
  cat("Unresolved ransom:", sum(df$Ransom_Unresolved), "\n")
  cat("Unresolved downtime:", sum(df$DownTime_Unresolved), "\n")
  cat("Unresolved loss:", sum(df$Loss_Unresolved), "\n")
  cat("Extreme downtime:", sum(df$Extreme_DownTime), "\n")
  cat("Extreme loss:", sum(df$Extreme_Loss), "\n")
  
  return(df)
}

# ================= EXECUTE CLEANING =================

cat("\n========================================\n")
cat("CYBERSECURITY DATA CLEANING\n")
cat("========================================\n")

cleaned_datasets <- imap(
  datasets,
  clean_dataset
)

# ================= CLEANING SUMMARY =================

cleaning_summary <- imap_dfr(
  cleaned_datasets,
  function(df, source_name) {
    
    tibble(
      
      Dataset = source_name,
      
      Original_Rows =
        nrow(datasets[[source_name]]),
      
      Cleaned_Rows = nrow(df),
      
      Removed_Rows =
        nrow(datasets[[source_name]]) - nrow(df),
      
      Missing_Date = sum(is.na(df$Date)),
      
      Missing_Ransom = sum(is.na(df$Ransom)),
      
      Missing_DownTime = sum(is.na(df$DownTime)),
      
      Missing_Loss = sum(is.na(df$Loss)),
      
      Extreme_DownTime = sum(df$Extreme_DownTime),
      
      Extreme_Loss = sum(df$Extreme_Loss)
    )
    
  }
)

cat("\n========================================\n")
cat("CLEANING SUMMARY\n")
cat("========================================\n")

print(cleaning_summary, width = Inf)

# ================= DATE RANGE VERIFICATION =================

date_report <- imap_dfr(
  cleaned_datasets,
  function(df, source_name) {
    
    valid_dates <- df$Date[!is.na(df$Date)]
    
    tibble(
      
      Dataset = source_name,
      
      Earliest_Date = if (length(valid_dates))
        min(valid_dates) else as.Date(NA),
      
      Latest_Date = if (length(valid_dates))
        max(valid_dates) else as.Date(NA),
      
      Invalid_Dates = sum(is.na(df$Date))
    )
    
  }
)

cat("\nDATE RANGE VERIFICATION\n")

print(date_report)

# ================= EXPORT =================

saveRDS(
  cleaned_datasets,
  "data/processed/cleaned_parts.rds"
)

write_csv(
  cleaning_summary,
  "reports/cleaning_summary.csv"
)

write_csv(
  date_report,
  "reports/date_range_report.csv"
)

cat("\n========================================\n")
cat("DATA CLEANING COMPLETE\n")
cat("========================================\n")

cat(
  "Original records:",
  sum(map_int(datasets, nrow)),
  "\n"
)

cat(
  "Remaining records:",
  sum(map_int(cleaned_datasets, nrow)),
  "\n"
)

cat(
  "\nSaved: data/processed/cleaned_parts.rds\n"
)