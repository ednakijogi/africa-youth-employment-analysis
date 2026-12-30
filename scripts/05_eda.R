library(tidyverse)
library(janitor)

panel <- readRDS("data/processed/africa_youth_panel_2000_2024.rds")
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# 1. Inspect largest WDI vs. ILOSTAT discrepancies
discrepancies <- panel |>
  filter(!is.na(wdi_ilo_unemp_diff)) |>
  slice_max(order_by = abs(wdi_ilo_unemp_diff), n = 10) |>
  select(country, iso3c, year, youth_unemp_1524, ilo_youth_unemp_1524, wdi_ilo_unemp_diff)

cat("=== Top 10 WDI vs. ILOSTAT Discrepancies ===\n")
print(discrepancies)

# 2. Subregional summary (latest 5-year average: 2020-2024)
subregion_summary <- panel |>
  filter(between(year, 2020, 2024)) |>
  group_by(un_subregion) |>
  summarise(
    countries = n_distinct(iso3c),
    mean_youth_unemp = mean(youth_unemp_1524, na.rm = TRUE),
    median_youth_unemp = median(youth_unemp_1524, na.rm = TRUE),
    mean_youth_lfpr = mean(youth_lfpr_1524, na.rm = TRUE),
    mean_gdp_growth = mean(gdp_growth, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(mean_youth_unemp))

cat("\n=== Subregional Summary (2020-2024) ===\n")
print(subregion_summary)
write_csv(subregion_summary, "outputs/tables/subregion_summary_2020_2024.csv")

# 3. Trend plot: Youth Unemployment by UN Subregion (2000-2024)
p_trends <- panel |>
  group_by(un_subregion, year) |>
  summarise(
    mean_youth_unemp = mean(youth_unemp_1524, na.rm = TRUE),
    .groups = "drop"
  ) |>
  ggplot(aes(x = year, y = mean_youth_unemp, color = un_subregion)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::label_percent(scale = 1)) +
  labs(
    title = "Youth Unemployment Rate (Ages 15-24) by African Subregion",
    subtitle = "Unweighted country averages, 2000-2024 (World Bank WDI)",
    x = NULL,
    y = "Youth Unemployment Rate",
    color = "UN Subregion",
    caption = "Source: World Bank WDI (SL.UEM.1524.ZS)"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave("outputs/figures/01_youth_unemp_trends_subregion.png", p_trends, width = 9, height = 5.5, dpi = 300)

# 4. Distribution plot: Latest available year (2024) across countries
p_latest <- panel |>
  filter(year == 2024, !is.na(youth_unemp_1524)) |>
  ggplot(aes(x = reorder(un_subregion, youth_unemp_1524, FUN = median), y = youth_unemp_1524, fill = un_subregion)) +
  geom_boxplot(alpha = 0.75, show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = scales::label_percent(scale = 1)) +
  labs(
    title = "Distribution of Youth Unemployment Across African Subregions (2024)",
    x = NULL,
    y = "Youth Unemployment Rate (%)",
    caption = "Source: World Bank WDI (SL.UEM.1524.ZS)"
  ) +
  theme_minimal(base_size = 11)

ggsave("outputs/figures/02_youth_unemp_boxplot_2024.png", p_latest, width = 8.5, height = 5, dpi = 300)

cat("\nSaved tables and figures to outputs/tables/ and outputs/figures/\n")