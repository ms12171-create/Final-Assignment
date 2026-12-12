library(tidyverse)
library(janitor)

# 1. Load merged QGIS summary dataset (works on any computer via .Rproj) 
df <- read_csv("data/output/nyc_nta_gentrification_env_summary.csv") %>%
  clean_names() %>%
  rename(gent_status = gentrification_status_by_nta_gentrification_status)

# 2. Summary statistics across all 194 residential NTAs 
gent_summary <- df %>%
  filter(!is.na(gent_status)) %>%
  group_by(gent_status) %>%
  summarize(
    n_ntas = n(),
    mean_trees_acre = round(mean(trees_per_acre, na.rm = TRUE), 2),
    median_trees_acre = round(median(trees_per_acre, na.rm = TRUE), 2),
    mean_canopy_pct = round(mean(canopy_pct, na.rm = TRUE), 2),
    median_canopy_pct = round(median(canopy_pct, na.rm = TRUE), 2),
    mean_temp_f = round(mean(temp_mean, na.rm = TRUE), 2),
    median_temp_f = round(median(temp_mean, na.rm = TRUE), 2)
  )

print(gent_summary, width = Inf)
write_csv(gent_summary, "data/output/gentrification_env_summary_table.csv")

# 3. Clean & order levels (excluding Insufficient Data, n = 182) 
df_clean <- df %>%
  filter(!is.na(gent_status), gent_status != "Insufficient Data") %>%
  mutate(gent_status = factor(gent_status, levels = c(
    "No Significant Gentrification",
    "At Risk of Gentrification",
    "Gentrifying",
    "Advanced Gentrification",
    "Experiencing Market Appreciation"
  )))

# 4. Statistical tests (Kruskal-Wallis & Pearson correlation) 
kruskal.test(trees_per_acre ~ gent_status, data = df_clean)
kruskal.test(canopy_pct ~ gent_status, data = df_clean)
kruskal.test(temp_mean ~ gent_status, data = df_clean)

cor.test(df_clean$canopy_pct, df_clean$temp_mean)
cor.test(df_clean$trees_per_acre, df_clean$temp_mean)

# 5. Charts 
p1_trees <- ggplot(df_clean, aes(x = gent_status, y = trees_per_acre, fill = gent_status)) +
  geom_boxplot(alpha = 0.85, show.legend = FALSE) +
  labs(
    title = "Active Street Tree Density by NYC Gentrification Status (2020–2024)",
    subtitle = "Kruskal-Wallis p = 0.044 | Residential 2020 NTAs (n = 182)",
    x = NULL,
    y = "Active Street Trees per Acre"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

p2_canopy <- ggplot(df_clean, aes(x = gent_status, y = canopy_pct, fill = gent_status)) +
  geom_boxplot(alpha = 0.85, show.legend = FALSE) +
  labs(
    title = "2021 Total Tree Canopy Coverage by NYC Gentrification Status",
    subtitle = "Kruskal-Wallis p = 0.787 | Residential 2020 NTAs (n = 182)",
    x = NULL,
    y = "Total Tree Canopy (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

p3_temp_canopy <- ggplot(df_clean, aes(x = canopy_pct, y = temp_mean, color = gent_status)) +
  geom_point(size = 2.6, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed") +
  labs(
    title = "Total Tree Canopy vs. Mean Summer Surface Temperature in NYC",
    subtitle = "Pearson r = -0.57 (p < 0.0001) | Residential 2020 NTAs (n = 182)",
    x = "2021 Total Tree Canopy (%)",
    y = "Mean Summer Surface Temperature (°F)",
    color = "Gentrification Status"
  ) +
  theme_minimal(base_size = 12)

print(p1_trees)
print(p2_canopy)
print(p3_temp_canopy)

# 6. Export high-res PNGs 
ggsave("data/output/plot_trees_by_gentrification.png", p1_trees, width = 8, height = 5, dpi = 300)
ggsave("data/output/plot_canopy_by_gentrification.png", p2_canopy, width = 8, height = 5, dpi = 300)
ggsave("data/output/plot_temp_vs_canopy.png", p3_temp_canopy, width = 9, height = 5.5, dpi = 300)

# Step 1: Create df_clean
df_clean <- df %>%
  mutate(
    gent_status = recode(
      gent_status,
      "Less Significant Gentrification"  = "Less Significant Change",
      "No Significant Gentrification"    = "Less Significant Change",
      "Experiencing Market Appreciation" = "Experiencing Market Appreciation or Demographic Change"
    ),
    gent_status = factor(gent_status, levels = gent_levels)
  ) %>%
  filter(!is.na(gent_status))

# Step 2: count rows in df_clean
n_ntas <- nrow(df_clean)
print(paste("Clean sample size (n):", n_ntas))

library(ggplot2)
library(dplyr)

# 1. Helper function to wrap long x-axis labels cleanly
wrap_labels <- function(x, width = 18) {
  sapply(strwrap(x, width = width, simplify = FALSE), paste, collapse = "\n")
}

# 2. Define exact updated category order & matching QGIS purple palette
gent_levels <- c(
  "Less Significant Change",
  "At Risk of Gentrification",
  "Experiencing Market Appreciation or Demographic Change",
  "Gentrifying",
  "Advanced Gentrification"
)

gent_colors <- c(
  "Less Significant Change"                              = "#DCD8EB",
  "At Risk of Gentrification"                            = "#BFC7F8",
  "Experiencing Market Appreciation or Demographic Change" = "#7F64EA",
  "Gentrifying"                                          = "#5654E2",
  "Advanced Gentrification"                              = "#3A32C2"
)

# 3. Standardize label and drop NA / Insufficient Data
df_clean <- df %>%
  mutate(
    gent_status = recode(
      as.character(gent_status),
      "Less Significant Gentrification"  = "Less Significant Change",
      "No Significant Gentrification"    = "Less Significant Change",
      "Experiencing Market Appreciation" = "Experiencing Market Appreciation or Demographic Change"
    ),
    gent_status = factor(gent_status, levels = gent_levels)
  ) %>%
  filter(!is.na(gent_status))

# 4. Calculate exact sample size (n) creating df_clean
n_ntas <- nrow(df_clean)
print(paste("Clean sample size (n):", n_ntas))

# 5. Active Street Tree Density (Kruskal-Wallis p = 0.044)
p_street <- ggplot(df_clean, aes(x = gent_status, y = trees_per_acre, fill = gent_status)) +
  geom_boxplot(color = "#2B2B2B", outlier.shape = 16, outlier.size = 2, width = 0.6) +
  scale_fill_manual(values = gent_colors) +
  scale_x_discrete(labels = function(x) wrap_labels(x, width = 18)) +
  labs(
    title = "Active Street Tree Density by NYC Gentrification Status (2020–2024)",
    subtitle = paste0("Kruskal-Wallis p = 0.044 | Residential 2020 NTAs (n = ", n_ntas, ")"),
    x = NULL,
    y = "Active Street Trees per Acre"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    axis.text.x = element_text(color = "#1F1F1F", size = 10.5, lineheight = 1.1)
  )

print(p_street)
ggsave("plot_trees_by_gentrification.png", plot = p_street, width = 10, height = 5.6, dpi = 300, bg = "white")

# 6. 2021 Total Tree Canopy Coverage (Kruskal-Wallis p = 0.787)
p_canopy <- ggplot(df_clean, aes(x = gent_status, y = canopy_pct, fill = gent_status)) +
  geom_boxplot(color = "#2B2B2B", outlier.shape = 16, outlier.size = 2, width = 0.6) +
  scale_fill_manual(values = gent_colors) +
  scale_x_discrete(labels = function(x) wrap_labels(x, width = 18)) +
  labs(
    title = "2021 Total Tree Canopy Coverage by NYC Gentrification Status",
    subtitle = paste0("Kruskal-Wallis p = 0.787 | Residential 2020 NTAs (n = ", n_ntas, ")"),
    x = NULL,
    y = "Total Tree Canopy (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    axis.text.x = element_text(color = "#1F1F1F", size = 10.5, lineheight = 1.1)
  )

print(p_canopy)
ggsave("plot_canopy_by_gentrification.png", plot = p_canopy, width = 10, height = 5.6, dpi = 300, bg = "white")

# 7. Total Tree Canopy vs. Mean Summer Surface Temp (r = -0.57)
p_temp <- ggplot(df_clean, aes(x = canopy_pct, y = temp_mean, color = gent_status)) +
  geom_point(size = 2.8, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, color = "#1F1F1F", linetype = "dashed") +
  scale_color_manual(values = gent_colors, name = "Gentrification Status") +
  labs(
    title = "Total Tree Canopy vs. Mean Summer Surface Temperature in NYC",
    subtitle = paste0("Pearson r = -0.57 (p < 0.0001) | Residential 2020 NTAs (n = ", n_ntas, ")"),
    x = "2021 Total Tree Canopy (%)",
    y = "Mean Summer Surface Temperature (°F)"
  ) +
  theme_minimal(base_size = 13)

print(p_temp)
ggsave("plot_canopy_vs_temp.png", plot = p_temp, width = 10, height = 5.6, dpi = 300, bg = "white")