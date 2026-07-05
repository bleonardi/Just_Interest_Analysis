library(tidyverse)

# Asks: of the gap between the actual mortgage APR and the tituli-justified
# rate computed in quantify_just_rate.R, how much is explained by government
# channels (GSE credit guarantee, mortgage interest deduction) rather than
# by ordinary market competition/collateral quality?

gov <- read_csv("data/government_channels.csv", show_col_types = FALSE)
get_gov <- function(name) gov$value[gov$channel == name]

mortgage_row <- products |> filter(product == "30yr fixed mortgage")
mortgage_apr <- mortgage_row$apr_pct
mortgage_just <- mortgage_row$just_nominal_rate_pct

# 1. Credit-guarantee channel: add back the estimated implicit subsidy to
#    get a "no GSE backing" counterfactual rate, both for today's
#    (largely fair-value-priced) g-fee regime and the pre-2008 regime.
guarantee_scenarios <- tibble(
  scenario = c("Actual market APR (today, with GSE backing)",
               "Counterfactual: no GSE subsidy (current, ~10bps)",
               "Counterfactual: no GSE subsidy (pre-crisis level, ~25bps)"),
  rate_pct = c(mortgage_apr,
               mortgage_apr + get_gov("gse_implicit_subsidy_current") / 100,
               mortgage_apr + get_gov("gse_implicit_subsidy_precrisis") / 100)
) |>
  mutate(gap_to_just_pct = rate_pct - mortgage_just)

# 2. Tax channel: mortgage interest deduction doesn't touch the quoted APR,
#    it lowers the after-tax cost of borrowing -- but only for the ~14% of
#    filers who itemize.
tax_scenarios <- tibble(
  scenario = c("Actual market APR (pre-tax, all borrowers)",
               sprintf("After-tax effective rate for itemizer (%.0f%% of filers, %.0f%% bracket)",
                       get_gov("mid_itemizer_share_2026"),
                       get_gov("representative_marginal_tax_rate"))),
  rate_pct = c(mortgage_apr,
               mortgage_apr * (1 - get_gov("representative_marginal_tax_rate") / 100))
) |>
  mutate(gap_to_just_pct = rate_pct - mortgage_just)

# 3. Auto loan interest deduction (OBBBA, 2025-2028): unlike the mortgage
#    deduction this is above-the-line (no itemizing required), but is
#    capped at $10k/yr of interest and restricted to new, US-assembled,
#    personally-used vehicles with a MAGI phase-out.
auto_row <- products |> filter(product == "New auto loan (avg)")
auto_apr <- auto_row$apr_pct
auto_just <- auto_row$just_nominal_rate_pct

auto_tax_scenarios <- tibble(
  scenario = c("Actual market APR (pre-tax, all borrowers)",
               sprintf("After-tax effective rate, income-eligible new-US-vehicle buyer (%.0f%% bracket)",
                       get_gov("auto_loan_marginal_tax_rate"))),
  rate_pct = c(auto_apr,
               auto_apr * (1 - get_gov("auto_loan_marginal_tax_rate") / 100))
) |>
  mutate(gap_to_just_pct = rate_pct - auto_just)

write_csv(guarantee_scenarios, "data/guarantee_channel_scenarios.csv")
write_csv(tax_scenarios, "data/tax_channel_scenarios.csv")
write_csv(auto_tax_scenarios, "data/auto_tax_channel_scenarios.csv")

print(guarantee_scenarios)
print(tax_scenarios)
print(auto_tax_scenarios)
