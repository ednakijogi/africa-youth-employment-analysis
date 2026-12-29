library(WDI)
library(tidyverse)
library(janitor)

sample_countries <- c("KE", "NG", "ZA")
indicators <- c(
  youth_unemp_1524 = "SL.UEM.1524.ZS",
  gdp_growth = "NY.GDP.MKTP.KD.ZG"
)

wdi_test <- WDI(
  country = sample_countries,
  indicator = indicators,
  start = 2015,
  end = 2023,
  extra = TRUE
) |>
  clean_names()

saveRDS(wdi_test, "data/raw/wdi_test_sample.rds")
write_csv(wdi_test, "data/raw/wdi_test_sample.csv")

meta_log <- tibble(
  retrieved_at_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z", tz = "UTC"),
  source = "World Bank WDI via WDI::WDI()",
  indicators = paste(names(indicators), indicators, sep = "=", collapse = "; "),
  countries = paste(sample_countries, collapse = ","),
  start_year = 2015,
  end_year = 2023,
  rows = nrow(wdi_test),
  cols = ncol(wdi_test)
)
write_csv(meta_log, "data/metadata/wdi_test_metadata.csv")

print(glimpse(wdi_test))
print(count(wdi_test, country, iso3c))