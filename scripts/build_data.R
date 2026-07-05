library(tidyverse)

# Hand-curated benchmark rates from primary/secondary sources on usury law
# and the Catholic tituli extrinseci tradition. Every row is a documented
# historical figure, not an interpolation. See `source` column for citation.
historical_rates <- tribble(
  ~year, ~regime,             ~label,                          ~rate_pct, ~risk_class,       ~source,
   -50L, "Roman Republic",    "Centesima usura (Senate cap)",       12.0, "general",         "Senate decree, 50 BC, capping the pre-existing centesima usura",
   533L, "Byzantine (Justinian)", "Distinguished persons / farmers", 4.0, "safe",            "Codex Justinianus 4.32.26",
   533L, "Byzantine (Justinian)", "Non-business loans",              6.0, "moderate",        "Codex Justinianus 4.32.26",
   533L, "Byzantine (Justinian)", "Business loans",                  8.0, "business",        "Codex Justinianus 4.32.26",
   533L, "Byzantine (Justinian)", "Maritime loans (foenus nauticum)",12.0, "high_risk",       "Codex Justinianus 4.32.26",
  1467L, "Papal States",      "Monte di Pieta (Perugia), floor",     5.0, "secured",         "First monte di pieta, Perugia 1467; Vatican-sanctioned cost-recovery lending",
  1515L, "Catholic Church",   "Monte di Pieta ceiling (Lateran V)",  7.5, "secured",         "Fifth Lateran Council, Inter Multiplices (Leo X, 1515), approving monti di pieta",
  1515L, "Catholic theology", "Eck's licit rate",                    5.0, "safe",            "Johann Eck, De Contractu Quinque de Centum (1515)",
  1545L, "England (statute)", "Statutory ceiling",                  10.0, "legal_ceiling",   "Act Against Usury, 1545 (Henry VIII)",
  1571L, "England (statute)", "Statutory ceiling",                  10.0, "legal_ceiling",   "Act Against Usury, 1571 (Elizabeth I, revived 1545 statute)",
  1600L, "School of Salamanca","Molina's reasonable ceiling",       12.0, "business",        "Luis de Molina, De Iustitia et Iure, on lucrum cessans-justified rates",
  1624L, "England (statute)", "Statutory ceiling",                   8.0, "legal_ceiling",   "Act against Usury, 1624",
  1651L, "England (statute)", "Statutory ceiling",                   6.0, "legal_ceiling",   "Usury reduction, 1651 (ratified 1660)",
  1714L, "England (statute)", "Statutory ceiling",                   5.0, "legal_ceiling",   "Usury reduction, 1713/14 - held until 1854 repeal",
  1745L, "Catholic Church",   "Vix Pervenit reaffirmation",          NA, "doctrinal",        "Benedict XIV, Vix Pervenit - reaffirms mutuum principle, allows tituli extrinseci"
)

# Risk premiums (periculum sortis) are computed from actual realized Fed
# charge-off data rather than assumed -- see fetch_fred_chargeoffs.R, which
# must be run first (pulls live data from FRED). Falls back to the prior
# illustrative estimates only if that fetch hasn't been run yet.
if (file.exists("data/computed_risk_premiums.csv")) {
  rp <- read_csv("data/computed_risk_premiums.csv", show_col_types = FALSE)
  get_rp <- function(x) round(rp$risk_premium_pct[rp$loan_type == x], 2)
  rp_mortgage <- get_rp("mortgage")
  rp_auto     <- get_rp("consumer_other")
  rp_card     <- get_rp("credit_card")
  rp_source_mortgage <- sprintf("Computed from FRED %s (Fed charge-off/delinquency release): expected-loss breakeven premium = avg net charge-off rate since 2000 (%.2f%%, through-cycle) / (1 - that rate)", rp$fred_id[rp$loan_type=="mortgage"], rp$avg_charge_off_pct[rp$loan_type=="mortgage"])
  rp_source_auto <- sprintf("Computed from FRED %s, %s. Avg net charge-off since 2000: %.2f%%", rp$fred_id[rp$loan_type=="consumer_other"], rp$note[rp$loan_type=="consumer_other"], rp$avg_charge_off_pct[rp$loan_type=="consumer_other"])
  rp_source_card <- sprintf("Computed from FRED %s: expected-loss breakeven premium = avg net charge-off rate since 2000 (%.2f%%, through-cycle) / (1 - that rate)", rp$fred_id[rp$loan_type=="credit_card"], rp$avg_charge_off_pct[rp$loan_type=="credit_card"])
} else {
  warning("data/computed_risk_premiums.csv not found -- run scripts/fetch_fred_chargeoffs.R first. Falling back to illustrative estimates.")
  rp_mortgage <- 1.0; rp_auto <- 1.5; rp_card <- 9.0
  rp_source_mortgage <- "FALLBACK (fetch not run): illustrative spread informed by IG-grade OAS"
  rp_source_auto <- "FALLBACK (fetch not run): illustrative spread"
  rp_source_card <- "FALLBACK (fetch not run): illustrative spread informed by HY OAS"
}

modern_benchmarks <- tribble(
  ~component,             ~value_pct, ~source,
  "expected_inflation",         2.20, "10-Year TIPS breakeven inflation, June 30 2026 - the market's forward-looking expectation, consistent with pricing off the same TIPS curve as the risk-free rate below",
  "expected_inflation_trailing_cpi", 4.2, "US CPI-U, all items, trailing 12-month, May 2026 (BLS) - backward-looking reference only, not used in the just-rate calc",
  "expected_inflation_core_cpi", 2.82, "US CPI-U core (ex food/energy), trailing 12-month, May 2026 (BLS) - reference only",
  "real_risk_free_rate",        2.15, "10-Year Treasury Inflation-Protected Security (TIPS) yield, close June 30 2026 (FRED DFII10)",
  "admin_cost_damnum_emergens", 2.0,  "Illustrative consumer-lending operating-cost estimate (underwriting, servicing, collections overhead) -- not yet replaced with primary cost data",
  "risk_premium_secured_mortgage", rp_mortgage, rp_source_mortgage,
  "risk_premium_prime_auto",     rp_auto,       rp_source_auto,
  "risk_premium_unsecured_revolving", rp_card,  rp_source_card
)

market_rates_observed <- tribble(
  ~product,                  ~apr_pct, ~source,
  "30yr fixed mortgage",         6.47, "Freddie Mac PMMS, week of June 25 2026",
  "New auto loan (avg)",         6.92, "Bankrate weekly survey, 60-month new car loan, 2026",
  "New auto loan (super-prime)", 4.66, "Experian State of the Automotive Finance Market, Q4 2025",
  "New auto loan (deep subprime)",16.01,"Experian State of the Automotive Finance Market, Q4 2025",
  "Credit card (avg account)",  21.00, "Federal Reserve G.19, Q1 2026 average APR across all accounts",
  "Credit card (new offers)",   23.79, "LendingTree/Bankrate survey, June 2026"
)

# Channels through which government policy (credit guarantees, tax
# expenditures) narrows the observed gap between the market APR and the
# tituli-justified rate for mortgages specifically. Auto and credit-card
# debt have no comparable government channel and are included only as a
# contrast/null case.
government_channels <- tribble(
  ~channel,                              ~value,   ~unit,          ~source,
  "gse_gfee_current",                       65.2,   "bps",          "FHFA Single-Family Guarantee Fees Report, 2024 average across Fannie Mae/Freddie Mac acquisitions",
  "gse_implicit_subsidy_current",           10,     "bps",          "CBO: raising the g-fee by ~10bps would eliminate most of the GSEs' remaining federal subsidy (post-conservatorship, fair-value pricing)",
  "gse_implicit_subsidy_precrisis",         25,     "bps",          "CBO pre-2008 estimate of the pass-through benefit to conforming borrowers from the (then fully implicit) GSE guarantee; contemporary range cited as 20-50bps",
  "mid_revenue_cost_current",               25.5,   "$ billion/yr", "JCT/CRS estimate of mortgage interest deduction's federal revenue cost, 2024-2025 (current law under OBBBA)",
  "mid_itemizer_share_2026",                14.2,   "% of filers",  "Tax Foundation estimate of the share of filers itemizing in 2026 under the One Big Beautiful Bill Act",
  "representative_marginal_tax_rate",       24,     "%",            "Illustrative marginal federal bracket for a typical itemizing homeowner (itemizers skew toward higher incomes)",
  "auto_loan_deduction_cap",                10000,  "$/yr",         "OBBBA (2025) new above-the-line deduction for interest on loans for new, US-assembled personal vehicles, tax years 2025-2028 (IRS/Treasury guidance)",
  "auto_loan_marginal_tax_rate",            22,     "%",            "Illustrative marginal federal bracket for a representative new-car buyer under the deduction's MAGI phase-out ($100k single / $200k joint)"
)

dir.create("data", showWarnings = FALSE)
write_csv(historical_rates, "data/historical_rate_benchmarks.csv")
write_csv(modern_benchmarks, "data/modern_benchmarks.csv")
write_csv(market_rates_observed, "data/market_rates_observed.csv")
write_csv(government_channels, "data/government_channels.csv")
