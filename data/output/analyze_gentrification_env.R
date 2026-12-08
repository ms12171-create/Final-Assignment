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

# 3. Clean & order factor levels (excluding Insufficient Data, n = 182) 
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
