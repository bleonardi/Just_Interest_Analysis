library(tidyverse)

# Decomposes a licit ("just") nominal loan rate into the four tituli
# extrinseci recognized by the scholastic usury tradition:
#   - lucrum cessans:   opportunity cost of the lender's capital
#   - periculum sortis: risk premium for chance of losing the principal
#   - damnum emergens:  lender's cost of extending/administering the loan
#   - inflation is not one of the four tituli itself, but is required to
#     translate a *real* just return into the *nominal* rate a modern loan
#     is actually quoted in.
just_rate <- function(expected_inflation, real_risk_free_rate,
                       admin_cost, risk_premium) {
  expected_inflation + real_risk_free_rate + admin_cost + risk_premium
}

modern <- read_csv("data/modern_benchmarks.csv", show_col_types = FALSE)
market <- read_csv("data/market_rates_observed.csv", show_col_types = FALSE)

get_val <- function(name) modern$value_pct[modern$component == name]

products <- tribble(
  ~product,                     ~risk_premium_component,
  "30yr fixed mortgage",        "risk_premium_secured_mortgage",
  "New auto loan (avg)",        "risk_premium_prime_auto",
  "Credit card (avg account)",  "risk_premium_unsecured_revolving"
) |>
  mutate(
    just_nominal_rate_pct = just_rate(
      expected_inflation    = get_val("expected_inflation"),
      real_risk_free_rate   = get_val("real_risk_free_rate"),
      admin_cost            = get_val("admin_cost_damnum_emergens"),
      risk_premium          = map_dbl(risk_premium_component, get_val)
    )
  ) |>
  left_join(market, by = "product") |>
  mutate(gap_pct = apr_pct - just_nominal_rate_pct)

write_csv(products, "data/just_rate_comparison.csv")
print(products)
