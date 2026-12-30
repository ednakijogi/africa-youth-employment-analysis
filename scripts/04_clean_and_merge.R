library(tidyverse)
library(janitor)
library(countrycode)

# 1. Load raw pulls
wdi_raw <- readRDS("data/raw/wdi_africa_raw.rds")
ilo_raw <- readRDS("data/raw/ilostat_africa_raw.rds")

# 2. Filter ILOSTAT to youth (15-24) and total (15+) and pivot wide
ilo_clean <- ilo_raw |>
  filter(
    (indicator == "UNE_2EAP_SEX_AGE_RT" & classif1 %in% c("AGE_YTHADULT_Y15-24", "AGE_YTHADULT_YGE15")) |
      (indicator == "EIP_2WAP_SEX_AGE_RT" & classif1 == "AGE_YTHADULT_Y15-24")
  ) |>
  mutate(
    var_name = case_when(
      indicator == "UNE_2EAP_SEX_AGE_RT" & classif1 == "AGE_YTHADULT_Y15-24" ~ "ilo_youth_unemp_1524",
      indicator == "UNE_2EAP_SEX_AGE_RT" & classif1 == "AGE_YTHADULT_YGE15"  ~ "ilo_total_unemp_15p",
      indicator == "EIP_2WAP_SEX_AGE_RT" & classif1 == "AGE_YTHADULT_Y15-24" ~ "ilo_youth_inactivity_1524"
    )
  ) |>
  select(iso3c = ref_area, year = time, var_name, obs_value) |>
  distinct(iso3c, year, var_name, .keep_all = TRUE) |>
  pivot_wider(names_from = var_name, values_from = obs_value)

# 3. Clean WDI and join ILOSTAT
africa_panel <- wdi_raw |>
  select(
    country, iso3c, iso2c, year,
    region, income,
    youth_unemp_1524, youth_lfpr_1524, neet_rate,
    gdp_growth, gdp_pc_ppp
  ) |>
  mutate(
    un_subregion = countrycode(iso3c, "iso3c", "un.regionsub.name"),
    in_ilostat = iso3c %in% unique(ilo_clean$iso3c)
  ) |>
  left_join(ilo_clean, by = c("iso3c", "year")) |>
  mutate(
    wdi_ilo_unemp_diff = youth_unemp_1524 - ilo_youth_unemp_1524
  ) |>
  arrange(iso3c, year)

# 4. Save processed analytical dataset
saveRDS(africa_panel, "data/processed/africa_youth_panel_2000_2024.rds")
write_csv(africa_panel, "data/processed/africa_youth_panel_2000_2024.csv")

# 5. Print QA checks
cat("Panel dimensions:", nrow(africa_panel), "rows x", ncol(africa_panel), "cols\n")
cat("Unique countries:", n_distinct(africa_panel$iso3c), "\n")
cat("Year range:", min(africa_panel$year), "to", max(africa_panel$year), "\n\n")

print(summary(select(
  africa_panel,
  youth_unemp_1524, ilo_youth_unemp_1524, wdi_ilo_unemp_diff,
  youth_lfpr_1524, ilo_youth_inactivity_1524, neet_rate,
  gdp_growth, gdp_pc_ppp
)))