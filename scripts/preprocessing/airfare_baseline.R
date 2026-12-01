library(dplyr)
library(readr)
library(readxl)
library(here)

source(here("scripts", "shared", "constants.R"))

if (exists("snakemake")) {
  xlsx_file     <- snakemake@input[["airfare_xlsx"]]
  baseline_file <- snakemake@output[["baseline"]]
} else {
  xlsx_file     <- here("raw-data", "airfare.xlsx")
  baseline_file <- here("data", "airfare_baseline.csv")
}

# Baseline average airfare per country, for converting the %-based WTP
# premiums into USD (scripts/analysis/wtp_usd.R) and for the supplementary
# fare table. From the cost paper's "Input" tab: one example short-haul route
# and airline per country, fares as quoted (July 2026 USD, B4:H9) and deflated
# to constant 2020 USD with the US CPI-U (B44:F49; the price base of the cost
# projections).

quoted <- read_excel(xlsx_file, sheet = "Input", range = "B4:H9", col_names = FALSE)
const  <- read_excel(xlsx_file, sheet = "Input", range = "B44:F49", col_names = FALSE)
stopifnot(identical(quoted[[1]], const[[1]]))

# Route type (not in the spreadsheet): Frankfurt-Barcelona and Sharjah-Riyadh
# cross a border, the other routes are domestic
international <- c("Germany", "UAE")

baseline <- tibble(
  country       = quoted[[1]],
  route         = quoted[[2]],
  aircraft      = quoted[[3]],
  route_type    = if_else(quoted[[1]] %in% international, "International", "Domestic"),
  distance_km   = quoted[[7]],
  fare_usd_2026 = quoted[[6]],
  fare_usd_2020 = const[[5]]
) |>
  filter(country %in% country_levels) |>
  arrange(factor(country, levels = country_levels))

write_csv(baseline, baseline_file)
message("Airfare baseline fares written: ", baseline_file)
