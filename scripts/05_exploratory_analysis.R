# ==================================================
# CYBERSECURITY DATA ANALYTICS
# Stage 05 - Exploratory Data Analysis
# ==================================================

library(tidyverse)
library(scales)
library(patchwork)

# ================= LOAD DATA =================

df <- readRDS(
  "data/processed/merged_cybersecurity_data.rds"
)

dir.create("visualizations", showWarnings = FALSE)

# ================= STATISTICAL SUMMARY =================

numeric_summary <- df |>
  group_by(Source) |>
  summarise(
    Records = n(),
    
    Median_Ransom = median(Ransom, na.rm = TRUE),
    
    Median_DownTime = median(DownTime, na.rm = TRUE),
    
    Median_Loss = median(Loss, na.rm = TRUE),
    
    Q1_DownTime = quantile(
      DownTime, 0.25, na.rm = TRUE
    ),
    
    Q3_DownTime = quantile(
      DownTime, 0.75, na.rm = TRUE
    ),
    
    Flagged_Records = sum(Quality_Flag),
    
    .groups = "drop"
  )

cat("\nNUMERICAL SUMMARY\n")

print(numeric_summary, width = Inf)

write_csv(
  numeric_summary,
  "reports/exploratory_statistics.csv"
)

# ================= VISUAL THEME =================

gold <- "#C5A36A"
blue <- "#6899CC"
green <- "#729C85"
background <- "#090909"

source_colors <- c(
  part1 = gold,
  part2 = blue,
  part3 = green
)

theme_cyber <- function() {
  
  theme_minimal(base_size = 13) +
    
    theme(
      plot.background = element_rect(
        fill = background,
        colour = NA
      ),
      
      panel.background = element_rect(
        fill = background,
        colour = NA
      ),
      
      plot.title = element_text(
        colour = "#FFFFFF",
        face = "bold",
        size = 19
      ),
      
      plot.subtitle = element_text(
        colour = "#AAAAAA",
        size = 11
      ),
      
      plot.caption = element_text(
        colour = "#888888"
      ),
      
      axis.text = element_text(
        colour = "#CCCCCC"
      ),
      
      axis.title = element_text(
        colour = "#AAAAAA"
      ),
      
      panel.grid.major = element_line(
        colour = "#242424"
      ),
      
      panel.grid.minor = element_blank(),
      
      legend.background = element_blank(),
      
      legend.key = element_blank(),
      
      legend.text = element_text(
        colour = "#CCCCCC"
      ),
      
      legend.title = element_text(
        colour = "#CCCCCC"
      ),
      
      strip.text = element_text(
        colour = gold,
        face = "bold"
      ),
      
      plot.margin = margin(20, 20, 20, 20)
    )
}

save_chart <- function(
    plot, filename, width = 12, height = 7) {
  
  ggsave(
    filename = file.path(
      "visualizations", filename
    ),
    plot = plot,
    width = width,
    height = height,
    dpi = 200,
    bg = background
  )
  
  cat("Generated:", filename, "\n")
}

# ================= 01 - ANNUAL RECORDS =================

annual <- df |>
  count(Source, Year)

p1 <- ggplot(
  annual,
  aes(x = Year, y = n, fill = Source)
) +
  
  geom_col(position = "dodge") +
  
  scale_fill_manual(values = source_colors) +
  
  scale_y_continuous(labels = comma) +
  
  scale_x_continuous(
    breaks = seq(1998, 2025, 3)
  ) +
  
  labs(
    title = "Historical Incident Records",
    subtitle = "Observed records by year and dataset",
    x = "Year",
    y = "Recorded incidents",
    caption = "Missing years indicate unavailable records."
  ) +
  
  theme_cyber()

save_chart(p1, "01_historical_incidents.png")

# ================= 02 - COUNTRY DISTRIBUTION =================

countries <- df |>
  filter(!is.na(Country)) |>
  count(Country, sort = TRUE) |>
  slice_head(n = 15)

p2 <- ggplot(
  countries,
  aes(x = reorder(Country, n), y = n)
) +
  
  geom_col(fill = gold, width = 0.7) +
  
  coord_flip() +
  
  scale_y_continuous(labels = comma) +
  
  labs(
    title = "Top 15 Recorded Country Labels",
    subtitle = "Distribution of recorded incident locations",
    x = NULL,
    y = "Incident records",
    caption = "Counts do not represent national cyberattack rates."
  ) +
  
  theme_cyber()

save_chart(p2, "02_country_distribution.png")

# ================= 03 - WEB SERVER DISTRIBUTION =================

servers <- df |>
  mutate(
    Server_Family = replace_na(
      Server_Family, "Missing"
    )
  ) |>
  count(Server_Family, sort = TRUE)

p3 <- ggplot(
  servers,
  aes(
    x = reorder(Server_Family, n),
    y = n
  )
) +
  
  geom_col(fill = gold, width = 0.65) +
  
  coord_flip() +
  
  scale_y_continuous(labels = comma) +
  
  labs(
    title = "Web Server Distribution",
    subtitle = "Recorded incidents by server family",
    x = NULL,
    y = "Incident records"
  ) +
  
  theme_cyber()

save_chart(p3, "03_webserver_distribution.png")

# ================= 04 - MISSING VALUE HEATMAP =================

audit_columns <- c(
  "Date", "Notify", "URL", "IP",
  "Country", "WebServer", "Encoding",
  "Ransom", "DownTime", "Loss"
)

missing_data <- df |>
  group_by(Source) |>
  summarise(
    across(
      all_of(audit_columns),
      ~ mean(is.na(.x)) * 100
    ),
    .groups = "drop"
  ) |>
  pivot_longer(
    cols = -Source,
    names_to = "Variable",
    values_to = "Missing_Percentage"
  )

p4 <- ggplot(
  missing_data,
  aes(
    x = Source,
    y = Variable,
    fill = Missing_Percentage
  )
) +
  
  geom_tile(colour = "#222222") +
  
  geom_text(
    aes(
      label = sprintf(
        "%.1f%%", Missing_Percentage
      )
    ),
    colour = "white",
    size = 3.5
  ) +
  
  scale_fill_gradient(
    low = "#202020",
    high = "#A34A35"
  ) +
  
  labs(
    title = "Missing Value Intelligence",
    subtitle = "Missingness after data standardisation",
    x = "Dataset",
    y = NULL,
    fill = "Missing %"
  ) +
  
  theme_cyber()

save_chart(p4, "04_missing_value_heatmap.png")

# ================= 05 - DOWNTIME DISTRIBUTION =================

downtime_data <- df |>
  filter(
    !is.na(DownTime),
    !Extreme_DownTime
  )

p5 <- ggplot(
  downtime_data,
  aes(x = DownTime, fill = Source)
) +
  
  geom_histogram(
    binwidth = 1,
    colour = background
  ) +
  
  facet_wrap(
    ~ Source,
    ncol = 1,
    scales = "free_y"
  ) +
  
  scale_fill_manual(values = source_colors) +
  
  scale_y_continuous(labels = comma) +
  
  labs(
    title = "System Downtime Distribution",
    subtitle = "Comparison of operational disruption across datasets",
    x = "Downtime in days",
    y = "Incident records",
    caption = "Missing and flagged extreme downtime values excluded."
  ) +
  
  theme_cyber() +
  
  theme(legend.position = "none")

save_chart(
  p5,
  "05_downtime_distribution.png",
  height = 10
)

# ================= 06 - DATA QUALITY =================

quality <- df |>
  group_by(Source) |>
  summarise(
    Flagged = sum(Quality_Flag),
    Unflagged = sum(!Quality_Flag),
    .groups = "drop"
  ) |>
  pivot_longer(
    cols = c(Flagged, Unflagged),
    names_to = "Status",
    values_to = "Records"
  )

p6 <- ggplot(
  quality,
  aes(
    x = Source,
    y = Records,
    fill = Status
  )
) +
  
  geom_col(position = "fill") +
  
  scale_fill_manual(
    values = c(
      Flagged = "#B34D3D",
      Unflagged = gold
    )
  ) +
  
  scale_y_continuous(labels = percent) +
  
  labs(
    title = "Data Quality Assessment",
    subtitle = "Proportion of records carrying numerical or date flags",
    x = "Dataset",
    y = "Proportion",
    caption = "Unflagged records may still contain missing values."
  ) +
  
  theme_cyber()

save_chart(p6, "06_data_quality.png")

# ================= 07 - DOWNTIME BY SERVER =================

server_downtime <- downtime_data |>
  filter(!is.na(Server_Family)) |>
  group_by(Source, Server_Family) |>
  summarise(
    Records = n(),
    Median_DownTime = median(DownTime),
    .groups = "drop"
  ) |>
  filter(Records >= 100)

p7 <- ggplot(
  server_downtime,
  aes(
    x = Server_Family,
    y = Median_DownTime,
    fill = Source
  )
) +
  
  geom_col(position = "dodge") +
  
  coord_flip() +
  
  scale_fill_manual(values = source_colors) +
  
  labs(
    title = "Operational Disruption by Server Family",
    subtitle = "Median downtime across data sources",
    x = NULL,
    y = "Median downtime (days)",
    caption = "Only groups with at least 100 valid observations."
  ) +
  
  theme_cyber()

save_chart(p7, "07_server_downtime.png")

# ================= 08 - CLEANING PERFORMANCE =================

cleaning <- read_csv(
  "reports/cleaning_summary.csv",
  show_col_types = FALSE
) |>
  mutate(
    Retention = Cleaned_Rows / Original_Rows
  )

p8 <- ggplot(
  cleaning,
  aes(x = Dataset, y = Retention)
) +
  
  geom_col(fill = gold, width = 0.5) +
  
  geom_text(
    aes(label = percent(Retention, accuracy = 0.01)),
    colour = "white",
    vjust = -0.5
  ) +
  
  scale_y_continuous(
    labels = percent,
    limits = c(0, 1.1)
  ) +
  
  labs(
    title = "Data Cleaning Performance",
    subtitle = "Record retention following exact duplicate removal",
    x = "Dataset",
    y = "Record retention"
  ) +
  
  theme_cyber()

save_chart(p8, "08_cleaning_performance.png")

# ================= ANALYTICAL DASHBOARD =================

dashboard <- (
  (p1 | p3) /
    (p4 | p6)
) +
  
  plot_annotation(
    title = "CYBERSECURITY DATA INTELLIGENCE",
    subtitle = "Integrated analytical overview",
    theme = theme(
      plot.background = element_rect(
        fill = background,
        colour = NA
      ),
      plot.title = element_text(
        colour = gold,
        size = 25,
        face = "bold"
      ),
      plot.subtitle = element_text(
        colour = "#AAAAAA",
        size = 13
      )
    )
  )

save_chart(
  dashboard,
  "09_analytical_dashboard.png",
  width = 20,
  height = 14
)

# ================= COMPLETE =================

cat("\n========================================\n")
cat("EXPLORATORY DATA ANALYSIS COMPLETE\n")
cat("========================================\n")

cat("Records analysed:", nrow(df), "\n")

cat("\nVisualizations generated:\n")

print(list.files("visualizations"))