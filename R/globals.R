# Column names used through non-standard evaluation (dplyr), declared once to
# suppress R CMD check "no visible binding" notes.
utils::globalVariables(c(
  # calculate_cash_flows() output columns
  "starting_balance", "adjusted_balance", "scheduled_payment",
  "gross_interest", "servicing_fee_amt", "reporting_fee_amt", "total_fees",
  "scheduled_principal", "balloon_principal", "prepayment", "total_principal", "credit_loss",
  "remaining_balance", "net_interest", "total_payment", "investor_principal",
  "investor_interest", "investor_total", "orig_fee", "net_interest_raw",
  "LOAN_ID", "eff_date", "rate", "date", "month", ".",

  # calculate_prepay_speed() snapshot columns and outputs
  "EFFDATE", "ORIGDATE", "TYPECODE", "BAL", "ORIGBAL", "PAYAMT", "CURRINTRATE",
  "INTEREST_BASIS", "LOANID", "MATDATE", "DAYS_IN_MONTH", "MONTHLY_RATE",
  "BEGIN_BAL_LOAN", "SCHEDPRIN", "END_BAL", "BEGIN_BAL", "SCHED_PRIN_TOTAL",
  "FUNDED_BAL", "ACTUAL_PRIN", "PREPAYMENT", "AVAILABLE_TO_PREPAY", "SMM", "CPR",

  # Historical prepayment diagnostics
  "SMM_RAW", "SMM_ADJUSTED", "COHORT_DISAPPEARED",
  "UNRESOLVED_EXITS", "PAYOFF_EXITS", "EXIT_SCHED_PRIN", "MATURITY_EXIT_BAL", "EXCLUDED_EXIT_BAL",
  "LATE_FUNDED_ENTRIES", "NEW_FUNDED_BAL", "UNRESOLVED_ENTRIES", "DIAGNOSTIC",

  # calculate_duration() and calculate_wal() working columns
  "t_months", "t_years", "discount_rate_used", "pv", "pv_weighted_time",
  "loan_pv", "loan_modified_duration", "convexity_term",
  "weighted_principal", "weighted_principal_sum", "principal_sum"
))
