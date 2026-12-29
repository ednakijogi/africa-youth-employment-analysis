library(Rilostat)
library(tidyverse)
library(janitor)
library(countrycode)

options(timeout = 180)

africa_iso3 <- codelist |>
  filter(continent == "Africa", !is.na(iso3c)) |>
  pull(iso3c) |>
  unique()

ilo_indicators <- c(
  ilo_youth_unemp = "UNE_2EAP_SEX_AGE_RT_A",
  ilo_neet = "EIP_2WAP_SEX_AGE_RT_A"
)

# Pull unfiltered first so we don't miss rows due to exact classif1 code names
ilo_raw <- get_ilostat(
  id = unname(ilo_indicators),
  time_format = "num"
) |>
  clean_names()

ilo_africa <- ilo_raw |>
  filter(
    ref_area %in% africa_iso3,
    between(time, 2000, 2024),
    sex == "SEX_T"
  )

# Print available age classifications so we can filter accurately
print(count(ilo_africa, indicator, classif1))

saveRDS(ilo_africa, "data/raw/ilostat_africa_raw.rds")
write_csv(ilo_africa, "data/raw/ilostat_africa_raw.csv")

meta_ilo <- tibble(
  retrieved_at_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z", tz = "UTC"),
  countries_found = n_distinct(ilo_africa$ref_area),
  rows = nrow(ilo_africa),
  cols = ncol(ilo_africa),
  min_year = min(ilo_africa$time, na.rm = TRUE),
  max_year = max(ilo_africa$time, na.rm = TRUE)
)
write_csv(meta_ilo, "data/metadata/ilostat_africa_metadata.csv")

print(meta_ilo)