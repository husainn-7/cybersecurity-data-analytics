# ==================================================
# CYBERSECURITY DATA ANALYTICS
# Stage 01 - Raw Data Import
# ==================================================

library(tidyverse)
library(readxl)

# Locate original files

raw_files <- list.files(
  "data/raw",
  recursive = TRUE,
  full.names = TRUE
)

print(raw_files)

# Identify datasets

csv_path <- raw_files[
  grepl("HackingData_Part1.csv$", raw_files)
]

excel_path <- raw_files[
  grepl("HackingData_Part2.xlsx$", raw_files)
]

txt_path <- raw_files[
  grepl("HackingData_Part3.txt$", raw_files)
]

stopifnot(
  length(csv_path) == 1,
  length(excel_path) == 1,
  length(txt_path) == 1
)

# Import CSV

part1 <- read_csv(
  csv_path,
  col_types = cols(.default = col_character()),
  locale = locale(encoding = "Windows-1252"),
  na = c(""),
  show_col_types = FALSE
)

# Import Excel

part2 <- read_excel(
  excel_path,
  col_types = "text"
)

# Import tab-separated text

part3 <- read_tsv(
  txt_path,
  col_types = cols(.default = col_character()),
  na = c(""),
  show_col_types = FALSE
)

# Dataset overview

cat("\n========================================\n")
cat("CYBERSECURITY DATA IMPORT REPORT\n")
cat("========================================\n")

summary_table <- tibble(
  Dataset = c("Part 1", "Part 2", "Part 3"),
  Format = c("CSV", "Excel", "TXT"),
  Records = c(
    nrow(part1),
    nrow(part2),
    nrow(part3)
  ),
  Columns = c(
    ncol(part1),
    ncol(part2),
    ncol(part3)
  )
)

print(summary_table)

cat(
  "\nTotal records:",
  sum(summary_table$Records),
  "\n"
)

# Inspect column names

cat("\nPART 1 COLUMNS\n")
print(names(part1))

cat("\nPART 2 COLUMNS\n")
print(names(part2))

cat("\nPART 3 COLUMNS\n")
print(names(part3))

# Inspect parsing problems

cat("\nPART 1 PARSING PROBLEMS\n")
print(problems(part1))

cat("\nPART 3 PARSING PROBLEMS\n")
print(problems(part3))

# Save imported datasets

saveRDS(
  list(
    part1 = part1,
    part2 = part2,
    part3 = part3
  ),
  "data/processed/raw_import.rds"
)

cat("\nDATA IMPORT COMPLETE\n")

