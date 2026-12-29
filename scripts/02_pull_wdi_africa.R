library(WDI)
library(tidyverse)
library(janitor)
library(countrycode)

options(timeout = 180)

# Get valid African ISO-3 codes (excluding territories not tracked by World Bank)
africa_iso3 <- codelist |>
  filter(continent == "Africa", !is.na(iso3c)) |>
  pull(iso3c) |>
  unique()

wdi_indicators <- c(
  youth_unemp_1524 = "SL.UEM.1524.ZS",
  youth_lfpr_1524 = "SL.TLF.ACTI.1524.ZS",
  neet_rate = "SL.UEM.NEET.ZS",
  gdp_growth = "NY.GDP.MKTP.KD.ZG",
  gdp_pc_ppp = "NY.GDP.PCAP.PP.KD"
)

# Pull all countries (avoids the 403 Forbidden URL limit), then filter to Africa
wdi_africa <- WDI(
  country = "all",
  indicator = wdi_indicators,
  start = 2000,
  end = 2024,
  extra = TRUE
) |>
  clean_names() |>
  filter(iso3c %in% africa_iso3, region != "Aggregates")

saveRDS(wdi_africa, "data/raw/wdi_africa_raw.rds")
write_csv(wdi_africa, "data/raw/wdi_africa_raw.csv")

meta_africa <- tibble(
  retrieved_at_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z", tz = "UTC"),
  countries_found = n_distinct(wdi_africa$iso3c),
  rows = nrow(wdi_africa),
  cols = ncol(wdi_africa),
  min_year = min(wdi_africa$year, na.rm = TRUE),
  max_year = max(wdi_africa$year, na.rm = TRUE)
)
write_csv(meta_africa, "data/metadata/wdi_africa_metadata.csv")

print(meta_africa)
print(colSums(is.na(wdi_africa[names(wdi_indicators)])))