library(tidyverse)

# Pulls actual realized net charge-off rates from the Federal Reserve
# (Board of Governors "Charge-Off and Delinquency Rates on Loans and
# Leases at Commercial Banks" release, via FRED's public CSV endpoint --
# no API key required) and converts them into an expected-loss-based
# periculum sortis risk premium, replacing the illustrative "informed by
# HY OAS" guesses used in the first pass of this analysis.
#
# Risk premium via expected-loss breakeven: a lender needs the spread
# earned on the (1 - charge_off_rate) fraction of principal that survives
# to cover the charge_off_rate fraction that doesn't:
#   s * (1 - CO) = CO  =>  s = CO / (1 - CO)
# This is a pure actuarial breakeven -- real-world spreads usually run a
# bit higher still, since lenders also price for unexpected-loss/capital
# risk on top of the expected-loss breakeven. Treat these as a lower bound.

fred_series <- tribble(
  ~loan_type,        ~fred_id,        ~note,
  "credit_card",     "CORCCACBS",     "Charge-Off Rate on Credit Card Loans, All Commercial Banks",
  "consumer_other",  "CORCACBS",      "Charge-Off Rate on Consumer Loans, All Commercial Banks -- broad category (installment + auto + other); not auto-specific, FRED has no separate bank-reported auto series, so this is used as an imperfect proxy for auto risk and likely overstates it (blends in higher-loss unsecured personal-loan charge-offs)",
  "mortgage",        "CORSFRMACBS",   "Charge-Off Rate on Single Family Residential Mortgages, All Commercial Banks"
)

fetch_fred <- function(id) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id)
  tmp <- tempfile(fileext = ".csv")
  download.file(url, tmp, quiet = TRUE, method = "curl")
  df <- read_csv(tmp, show_col_types = FALSE)
  names(df) <- c("date", "rate")
  df |> filter(rate != ".") |> mutate(rate = as.numeric(rate))
}

chargeoffs <- fred_series |>
  mutate(data = map(fred_id, fetch_fred)) |>
  unnest(data)

# Through-the-cycle average since 2000 -- spans the dot-com downturn, the
# 2008 GFC, and the 2020 pandemic, so it isn't dominated by any single
# cyclical low (e.g. today's near-zero mortgage charge-offs) or spike.
summary_stats <- chargeoffs |>
  filter(date >= as.Date("2000-01-01")) |>
  group_by(loan_type) |>
  summarise(
    avg_charge_off_pct = mean(rate),
    latest_charge_off_pct = rate[which.max(date)],
    latest_date = max(date),
    .groups = "drop"
  ) |>
  mutate(
    risk_premium_pct = avg_charge_off_pct / (1 - avg_charge_off_pct / 100)
  ) |>
  left_join(fred_series, by = "loan_type")

dir.create("data", showWarnings = FALSE)
write_csv(chargeoffs, "data/fred_chargeoffs_raw.csv")
write_csv(summary_stats, "data/computed_risk_premiums.csv")
print(summary_stats)
