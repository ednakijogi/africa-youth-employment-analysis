library(tidyverse)
library(countrycode)
library(fixest)

panel <- readRDS("data/processed/africa_youth_panel_2000_2024.rds") |>
  mutate(
    # Build 5 standard UN African subregions
    subregion_5 = countrycode(iso3c, "iso3c", "un.regionintermediate.name"),
    subregion_5 = coalesce(subregion_5, un_subregion),
    log_gdp_pc_ppp = log(gdp_pc_ppp)
  )

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# 1. 5-Subregion Summary (2020-2024)
sub5_summary <- panel |>
  filter(between(year, 2020, 2024)) |>
  group_by(subregion_5) |>
  summarise(
    countries = n_distinct(iso3c),
    mean_youth_unemp = mean(youth_unemp_1524, na.rm = TRUE),
    median_youth_unemp = median(youth_unemp_1524, na.rm = TRUE),
    mean_youth_lfpr = mean(youth_lfpr_1524, na.rm = TRUE),
    mean_gdp_growth = mean(gdp_growth, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(mean_youth_unemp))

cat("=== 5-Subregion Summary (2020-2024) ===\n")
print(sub5_summary)
write_csv(sub5_summary, "outputs/tables/subregion5_summary_2020_2024.csv")

# 2. Correlation matrix (complete cases on core numeric variables)
cor_vars <- panel |>
  select(youth_unemp_1524, youth_lfpr_1524, gdp_growth, log_gdp_pc_ppp) |>
  drop_na()

cat("\n=== Pearson Correlation Matrix ===\n")
print(round(cor(cor_vars), 3))

# 3. Non-parametric test across 5 subregions (2024 cross-section)
latest_2024 <- panel |> filter(year == 2024, !is.na(youth_unemp_1524))
cat("\n=== Kruskal-Wallis Test: Youth Unemployment by 5 Subregions (2024) ===\n")
print(kruskal.test(youth_unemp_1524 ~ subregion_5, data = latest_2024))

# 4. Panel Fixed-Effects Regressions (country + year FE, SE clustered by country)
reg_data <- panel |>
  filter(!is.na(youth_unemp_1524), !is.na(gdp_growth), !is.na(log_gdp_pc_ppp))

m_pooled <- feols(youth_unemp_1524 ~ gdp_growth + log_gdp_pc_ppp, data = reg_data, cluster = ~iso3c)
m_twfe   <- feols(youth_unemp_1524 ~ gdp_growth + log_gdp_pc_ppp | iso3c + year, data = reg_data, cluster = ~iso3c)

# Sensitivity check: exclude extreme GDP growth shocks (|growth| > 25%)
reg_trim <- reg_data |> filter(abs(gdp_growth) <= 25)
m_twfe_trim <- feols(youth_unemp_1524 ~ gdp_growth + log_gdp_pc_ppp | iso3c + year, data = reg_trim, cluster = ~iso3c)

cat("\n=== Panel Regression Results ===\n")
print(etable(m_pooled, m_twfe, m_twfe_trim, headers = c("Pooled OLS", "Two-Way FE", "TWFE (Trimmed)")))