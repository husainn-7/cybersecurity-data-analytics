# ==================================================
# CYBERSECURITY DATA ANALYTICS
# Stage 06 - Statistical and Financial Analysis
# ==================================================

library(tidyverse)
library(scales)

df <- readRDS(
  "data/processed/merged_cybersecurity_data.rds"
)

# ================= ANALYTICAL SUBSET =================

# Exclude flagged extreme observations.
# Preserve the original integrated dataset.

analysis_data <- df |>
  filter(
    !Extreme_DownTime,
    !Extreme_Loss
  ) |>
  mutate(
    
    # Currency prefixes and suffixes may indicate
    # ambiguous measurement units.
    
    Ambiguous_Ransom = str_detect(
      coalesce(Ransom_Raw, ""),
      regex("\\$|USD|[kK]$", ignore_case = TRUE)
    ),
    
    Ransom = if_else(
      Ambiguous_Ransom,
      NA_real_,
      Ransom
    )
  )

cat("\nSTATISTICAL ANALYSIS SUBSET\n")

cat("Integrated records:", nrow(df), "\n")
cat("Analytical records:", nrow(analysis_data), "\n")

cat(
  "Excluded extreme records:",
  nrow(df) - nrow(analysis_data),
  "\n"
)

cat(
  "Ambiguous ransom units:",
  sum(analysis_data$Ambiguous_Ransom),
  "\n"
)

# ================= VISUAL THEME =================

gold <- "#C5A36A"
background <- "#090909"

source_colors <- c(
  part1 = "#C5A36A",
  part2 = "#6899CC",
  part3 = "#729C85"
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
        colour = "white",
        face = "bold",
        size = 19
      ),
      
      plot.subtitle = element_text(
        colour = "#AAAAAA"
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
        colour = "#252525"
      ),
      
      panel.grid.minor = element_blank(),
      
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
    file.path("visualizations", filename),
    plot = plot,
    width = width,
    height = height,
    dpi = 200,
    bg = background
  )
  
  cat("Generated:", filename, "\n")
}

# ================= DESCRIPTIVE STATISTICS =================

statistics <- analysis_data |>
  group_by(Source) |>
  summarise(
    
    Records = n(),
    
    across(
      c(Ransom, DownTime, Loss),
      
      list(
        Valid = ~ sum(!is.na(.x)),
        Mean = ~ mean(.x, na.rm = TRUE),
        Median = ~ median(.x, na.rm = TRUE),
        SD = ~ sd(.x, na.rm = TRUE),
        Q1 = ~ quantile(.x, 0.25, na.rm = TRUE),
        Q3 = ~ quantile(.x, 0.75, na.rm = TRUE),
        P95 = ~ quantile(.x, 0.95, na.rm = TRUE),
        P99 = ~ quantile(.x, 0.99, na.rm = TRUE)
      )
    ),
    
    .groups = "drop"
  )

write_csv(
  statistics,
  "reports/descriptive_statistics.csv"
)

# ================= CORRELATION ANALYSIS =================

variables <- c(
  "Ransom",
  "DownTime",
  "Loss"
)

correlation_report <- map_dfr(
  
  unique(analysis_data$Source),
  
  function(source_name) {
    
    subset <- analysis_data |>
      filter(Source == source_name)
    
    expand_grid(
      Variable_X = variables,
      Variable_Y = variables
    ) |>
      
      mutate(
        
        Source = source_name,
        
        Observations = map2_int(
          Variable_X,
          Variable_Y,
          
          function(x, y) {
            
            sum(complete.cases(
              subset[[x]],
              subset[[y]]
            ))
            
          }
        ),
        
        Pearson = map2_dbl(
          Variable_X,
          Variable_Y,
          
          function(x, y) {
            
            cor(
              subset[[x]],
              subset[[y]],
              use = "pairwise.complete.obs",
              method = "pearson"
            )
            
          }
        ),
        
        Spearman = map2_dbl(
          Variable_X,
          Variable_Y,
          
          function(x, y) {
            
            cor(
              subset[[x]],
              subset[[y]],
              use = "pairwise.complete.obs",
              method = "spearman"
            )
            
          }
        )
      )
  }
)

cat("\nCORRELATION ANALYSIS\n")

print(
  correlation_report |>
    filter(Variable_X != Variable_Y),
  n = Inf,
  width = Inf
)

write_csv(
  correlation_report,
  "reports/correlation_analysis.csv"
)

# ================= 10 - FINANCIAL LOSS DISTRIBUTION =================

loss_data <- analysis_data |>
  filter(
    !is.na(Loss),
    Loss > 0
  )

p10 <- ggplot(
  loss_data,
  aes(x = Loss, fill = Source)
) +
  
  geom_histogram(
    bins = 60,
    colour = background
  ) +
  
  scale_x_log10(
    labels = label_comma()
  ) +
  
  scale_y_continuous(
    labels = label_comma()
  ) +
  
  scale_fill_manual(
    values = source_colors
  ) +
  
  facet_wrap(
    ~ Source,
    ncol = 1,
    scales = "free_y"
  ) +
  
  labs(
    title = "Financial Loss Distribution",
    subtitle = "Source-specific revenue loss distributions",
    x = "Reported revenue loss (log scale)",
    y = "Incident records",
    caption = "Missing, non-positive and flagged extreme values excluded."
  ) +
  
  theme_cyber() +
  
  theme(legend.position = "none")

save_chart(
  p10,
  "10_financial_loss_distribution.png",
  height = 10
)

# ================= 11 - CORRELATION HEATMAP =================

p11 <- ggplot(
  correlation_report,
  
  aes(
    x = Variable_X,
    y = Variable_Y,
    fill = Spearman
  )
) +
  
  geom_tile(colour = background) +
  
  geom_text(
    aes(label = sprintf("%.2f", Spearman)),
    colour = "white",
    size = 5
  ) +
  
  scale_fill_gradient2(
    low = "#A34040",
    mid = "#252525",
    high = gold,
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  
  facet_wrap(~ Source) +
  
  labs(
    title = "Numerical Correlation Matrix",
    subtitle = "Spearman rank correlation by dataset",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  
  theme_cyber() +
  
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

save_chart(
  p11,
  "11_correlation_heatmap.png",
  width = 15
)

# ================= 12 - RANSOM COMPARISON =================

p12 <- analysis_data |>
  
  filter(
    !is.na(Ransom),
    Ransom > 0
  ) |>
  
  ggplot(
    aes(
      x = Source,
      y = Ransom,
      fill = Source
    )
  ) +
  
  geom_boxplot(
    outlier.alpha = 0.1,
    outlier.size = 0.5
  ) +
  
  scale_y_log10(labels = label_comma()) +
  
  scale_fill_manual(values = source_colors) +
  
  labs(
    title = "Ransom Distribution Across Sources",
    subtitle = "Comparison of reported ransom amounts",
    x = "Dataset",
    y = "Ransom in reported thousands (log scale)",
    caption = "Entries with ambiguous currency formatting excluded."
  ) +
  
  theme_cyber() +
  
  theme(legend.position = "none")

save_chart(
  p12,
  "12_ransom_comparison.png"
)

# ================= 13 - DOWNTIME VS LOSS =================

relationship_data <- analysis_data |>
  
  filter(
    Source %in% c("part2", "part3"),
    !is.na(DownTime),
    !is.na(Loss),
    Loss > 0
  )

p13 <- ggplot(
  relationship_data,
  aes(
    x = DownTime,
    y = Loss
  )
) +
  
  geom_bin2d(bins = 40) +
  
  scale_y_log10(
    labels = label_comma()
  ) +
  
  scale_fill_gradient(
    low = "#30271A",
    high = gold,
    trans = "log10"
  ) +
  
  facet_wrap(~ Source) +
  
  labs(
    title = "Downtime and Financial Impact",
    subtitle = "Relationship within modern incident datasets",
    x = "Downtime in days",
    y = "Reported revenue loss (log scale)",
    fill = "Records"
  ) +
  
  theme_cyber()

save_chart(
  p13,
  "13_downtime_vs_loss.png"
)

# ================= 14 - RANSOM VS LOSS =================

p14 <- relationship_data |>
  
  filter(
    !is.na(Ransom),
    Ransom > 0
  ) |>
  
  ggplot(
    aes(
      x = Ransom,
      y = Loss
    )
  ) +
  
  geom_bin2d(bins = 50) +
  
  scale_x_log10(
    labels = label_comma()
  ) +
  
  scale_y_log10(
    labels = label_comma()
  ) +
  
  scale_fill_gradient(
    low = "#30271A",
    high = gold,
    trans = "log10"
  ) +
  
  facet_wrap(~ Source) +
  
  labs(
    title = "Ransom and Financial Impact",
    subtitle = "Density of recorded financial relationships",
    x = "Ransom in reported thousands (log scale)",
    y = "Reported revenue loss (log scale)",
    fill = "Records"
  ) +
  
  theme_cyber()

save_chart(
  p14,
  "14_ransom_vs_loss.png"
)

# ================= ML FEASIBILITY =================

ml_summary <- analysis_data |>
  
  filter(
    Source %in% c("part2", "part3")
  ) |>
  
  group_by(Source) |>
  
  summarise(
    
    Records = n(),
    
    Valid_Ransom = sum(!is.na(Ransom)),
    
    Valid_DownTime = sum(!is.na(DownTime)),
    
    Valid_Loss = sum(!is.na(Loss)),
    
    Complete_Numerical = sum(
      complete.cases(Ransom, DownTime, Loss)
    ),
    
    .groups = "drop"
  )

cat("\nMACHINE LEARNING FEASIBILITY\n")

print(
  ml_summary,
  width = Inf
)

write_csv(
  ml_summary,
  "reports/ml_feasibility.csv"
)

cat("\n========================================\n")
cat("STATISTICAL ANALYSIS COMPLETE\n")
cat("========================================\n")

cat("\nVisualizations available:\n")

print(list.files("visualizations"))