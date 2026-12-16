# The Statisticians
# Education, Age, Sex, and Industry in the US Labor Market
# Parker Bauer and George Winn
# Data prep program.
# Reads the two BigQuery exports and writes the cleaned csv files used by analysis.R.

library(tidyverse)

# adds Year and Month columns from a date
add_year_month = function(df) {
  df |>
    mutate(Date = as.Date(date),
           Year = as.integer(format(Date, "%Y")),
           Month = as.integer(format(Date, "%m")))
}

# series lookups
unemp_series = tribble(
  ~series_id,    ~Grouping,   ~Level,
  "LNS14027659", "Education", "Less than high school",
  "LNS14027660", "Education", "High school graduate",
  "LNS14027689", "Education", "Some college or associate degree",
  "LNS14027662", "Education", "Bachelor's degree or higher",
  "LNS14000036", "Age",       "Ages 20 to 24",
  "LNS14000001", "Sex",       "Men",
  "LNS14000002", "Sex",       "Women"
)

earn_series = tribble(
  ~series_id,      ~Supersector,
  "CES1000000003", "Mining and logging",
  "CES2000000003", "Construction",
  "CES3000000003", "Manufacturing",
  "CES4000000003", "Trade, transportation, and utilities",
  "CES5000000003", "Information",
  "CES5500000003", "Financial activities",
  "CES6000000003", "Professional and business services",
  "CES6500000003", "Education and health services",
  "CES7000000003", "Leisure and hospitality",
  "CES8000000003", "Other services"
)

# unemployment
unemp = read.csv("data/bq_unemployment.csv") |>
  distinct() |>
  inner_join(unemp_series, by = "series_id") |>
  add_year_month() |>
  filter(Date >= as.Date("1992-01-01"), Date <= as.Date("2021-06-01")) |>
  select(Date, Year, Month, Grouping, Level, UnempRate = value) |>
  arrange(Grouping, Level, Date)

# earnings
earn = read.csv("data/bq_earnings.csv") |>
  distinct() |>
  inner_join(earn_series, by = "series_id") |>
  add_year_month() |>
  filter(Date >= as.Date("1992-01-01"), Date <= as.Date("2021-06-01")) |>
  select(Date, Year, Month, Supersector, HourlyEarnings = value) |>
  arrange(Supersector, Date)

# checks
# Every series should have one row per month.
# Expect 354 months per unemployment series and 184 per earnings series.
count(unemp, Level) |> print()
count(earn, Supersector) |> print()
stopifnot(n_distinct(unemp$Level) == 7, n_distinct(earn$Supersector) == 10)
stopifnot(!anyNA(unemp$UnempRate), !anyNA(earn$HourlyEarnings))

# write
# write.csv puts quotes around every text value, as the instructions ask.
write.csv(unemp, "data/unemployment.csv", row.names = FALSE)
write.csv(earn, "data/earnings.csv", row.names = FALSE)