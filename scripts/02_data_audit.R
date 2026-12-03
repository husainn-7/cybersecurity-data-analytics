# ==================================================
# CYBERSECURITY DATA ANALYTICS
# Stage 02 - Data Quality Audit
# ==================================================

library(tidyverse)

# ================= LOAD DATA =================

datasets <- readRDS(
  "data/processed/raw_import.rds"
)

dir.create("reports", showWarnings = FALSE)

# ================= MISSING VALUE INDICATORS =================

missing_indicators <- c(
  "",
  "na",
  "n/a",
  "null",
  "unknown",
  "none",
  "nan",
  "-",
  "not available"
)

is_missing <- function(x) {
  
  is.na(x) |
    tolower(trimws(as.character(x))) %in%
    missing_indicators
  
}

# ================= DATASET OVERVIEW =================

overview <- imap_dfr(
  datasets,
  function(df, dataset_name) {
    
    tibble(
      Dataset = dataset_name,
      Records = nrow(df),
      Columns = ncol(df),
      Duplicate_Rows = sum(duplicated(df)),
      Unique_Rows = nrow(df) - sum(duplicated(df))
    )
    
  }
)

cat("\n========================================\n")
cat("DATASET OVERVIEW\n")
cat("========================================\n")

print(overview)

# ================= MISSING VALUE AUDIT =================

missing_report <- imap_dfr(
  datasets,
  function(df, dataset_name) {
    
    map_dfr(names(df), function(column) {
      
      missing_count <- sum(
        is_missing(df[[column]])
      )
      
      tibble(
        Dataset = dataset_name,
        Column = column,
        Total_Records = nrow(df),
        Missing = missing_count,
        Missing_Percentage = round(
          missing_count / nrow(df) * 100,
          2
        )
      )
      
    })
    
  }
)

cat("\n========================================\n")
cat("MISSING VALUE REPORT\n")
cat("========================================\n")

print(missing_report, n = Inf)

# ================= NUMERICAL AUDIT =================

numeric_columns <- c(
  "Ransom",
  "DownTime",
  "Loss"
)

numeric_report <- imap_dfr(
  datasets,
  function(df, dataset_name) {
    
    map_dfr(numeric_columns, function(column) {
      
      raw_values <- df[[column]]
      
      missing <- is_missing(raw_values)
      
      values <- suppressWarnings(
        as.numeric(trimws(raw_values))
      )
      
      valid <- values[
        is.finite(values) & !missing
      ]
      
      tibble(
        Dataset = dataset_name,
        Column = column,
        
        Valid_Values = length(valid),
        
        Missing_Values = sum(missing),
        
        Invalid_Values = sum(
          !missing & !is.finite(values)
        ),
        
        Negative_Values = sum(valid < 0),
        
        Zero_Values = sum(valid == 0),
        
        Minimum = if (length(valid) > 0)
          min(valid) else NA_real_,
        
        Maximum = if (length(valid) > 0)
          max(valid) else NA_real_,
        
        Mean = if (length(valid) > 0)
          mean(valid) else NA_real_,
        
        Median = if (length(valid) > 0)
          median(valid) else NA_real_,
        
        P99 = if (length(valid) > 0)
          as.numeric(quantile(valid, 0.99))
        else NA_real_
      )
      
    })
    
  }
)

cat("\n========================================\n")
cat("NUMERICAL QUALITY REPORT\n")
cat("========================================\n")

print(numeric_report, n = Inf, width = Inf)

# ================= CATEGORICAL AUDIT =================

categorical_columns <- c(
  "Country",
  "WebServer",
  "Encoding"
)

category_report <- imap_dfr(
  datasets,
  function(df, dataset_name) {
    
    map_dfr(
      categorical_columns,
      function(column) {
        
        values <- df[[column]]
        
        tibble(
          Value = values[!is_missing(values)]
        ) |>
          count(Value, sort = TRUE) |>
          slice_head(n = 15) |>
          mutate(
            Dataset = dataset_name,
            Column = column,
            .before = 1
          )
        
      }
    )
    
  }
)

cat("\n========================================\n")
cat("CATEGORICAL VALUE AUDIT\n")
cat("========================================\n")

print(category_report, n = Inf)

# ================= DATE FORMAT INSPECTION =================

cat("\n========================================\n")
cat("DATE FORMAT INSPECTION\n")
cat("========================================\n")

for (dataset_name in names(datasets)) {
  
  cat("\nDATASET:", dataset_name, "\n")
  
  dates <- datasets[[dataset_name]]$Date
  
  dates <- dates[!is_missing(dates)]
  
  print(head(unique(dates), 15))
  
}

# ================= INVALID NUMERICAL EXAMPLES =================

cat("\n========================================\n")
cat("INVALID NUMERICAL VALUE EXAMPLES\n")
cat("========================================\n")

for (dataset_name in names(datasets)) {
  
  for (column in numeric_columns) {
    
    values <- datasets[[dataset_name]][[column]]
    
    parsed <- suppressWarnings(
      as.numeric(trimws(values))
    )
    
    invalid <- unique(
      values[
        !is_missing(values) &
          !is.finite(parsed)
      ]
    )
    
    cat("\n", dataset_name, "-", column, "\n")
    
    print(head(invalid, 20))
    
  }
  
}

# ================= EXPORT REPORTS =================

write_csv(
  overview,
  "reports/dataset_overview.csv"
)

write_csv(
  missing_report,
  "reports/missing_value_audit.csv"
)

write_csv(
  numeric_report,
  "reports/numerical_quality_audit.csv"
)

write_csv(
  category_report,
  "reports/categorical_value_audit.csv"
)

cat("\n========================================\n")
cat("DATA QUALITY AUDIT COMPLETE\n")
cat("========================================\n")

cat("\nReports generated:\n")

print(list.files("reports"))