# simulate.R ----------------------------------------------------------------
# Generates SYNTHETIC loan + installment data in the schema a real lender export
# would have. Nothing here is real borrower data.
#   Run:  Rscript simulate.R        -> writes data/loans.csv, data/installments.csv

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(lubridate); library(readr)
})

simulate_book <- function(n_loans = 58, asof = as.Date("2026-11-30"), seed = 2026) {
  set.seed(seed)

  sectors <- tibble(
    sector = c("Solar & clean energy", "Climate-smart agriculture", "Waste & recycling",
               "Water & sanitation", "Circular commerce"),
    share  = c(.28, .30, .14, .10, .18),
    risk   = c(0.8, 1.25, 1.0, 0.9, 1.6)      # relative hazard (latent, not exported)
  )

  # Disbursement dates ramp up over time (density increases with date)
  first_day <- as.Date("2026-03-02")
  span      <- as.integer(asof - first_day) - 3
  disb_date <- sort(first_day + floor(span * sqrt(runif(n_loans))))

  loans <- tibble(
    loan_id     = sprintf("L%03d", seq_len(n_loans)),
    borrower_id = sprintf("B%03d", sample(seq_len(n_loans - 5), n_loans, replace = TRUE)),
    sector      = sample(sectors$sector, n_loans, replace = TRUE, prob = sectors$share),
    region      = sample(c("Nairobi", "Rift Valley", "Central", "Coast", "Western"),
                         n_loans, replace = TRUE, prob = c(.35, .20, .20, .15, .10)),
    disb_date   = disb_date,
    amount      = pmin(pmax(round(rlnorm(n_loans, log(11000), 0.65), -2), 3000), 70000),
    term        = sample(c(3L, 6L, 9L, 12L), n_loans, replace = TRUE,
                         prob = c(.15, .35, .25, .25))
  ) %>%
    left_join(select(sectors, sector, risk), by = "sector") %>%
    mutate(
      monthly_flat_rate = 0.018,
      # loan-level frailty: some borrowers are habitually late
      p_late   = plogis(qlogis(pmin(0.5, 0.18 * risk)) + rnorm(n(), 0, 0.9)),
      goes_bad = runif(n()) < pmin(0.35, 0.11 * risk),
      stop_at  = ifelse(goes_bad, ceiling(runif(n()) * term), NA_real_)
    )

  inst <- loans %>%
    uncount(term, .remove = FALSE) %>%
    group_by(loan_id) %>% mutate(inst_no = row_number()) %>% ungroup() %>%
    mutate(
      due_date   = disb_date %m+% months(inst_no),
      amount_due = round(amount * (1 + monthly_flat_rate * term) / term),
      stopped    = !is.na(stop_at) & inst_no >= stop_at,
      days_late  = if_else(runif(n()) < p_late, 1L + rgeom(n(), 0.09), 0L),
      paid_date  = if_else(stopped, as.Date(NA), due_date + days_late)
    ) %>%
    mutate(
      paid_date   = if_else(!is.na(paid_date) & paid_date > asof, as.Date(NA), paid_date),
      amount_paid = if_else(is.na(paid_date), 0, amount_due)
    ) %>%
    select(loan_id, inst_no, due_date, amount_due, paid_date, amount_paid)

  list(
    loans = select(loans, loan_id, borrower_id, sector, region, disb_date,
                   amount, term, monthly_flat_rate),
    installments = inst
  )
}

write_simulated <- function(dir = "data", ...) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  b <- simulate_book(...)
  write_csv(b$loans, file.path(dir, "loans.csv"))
  write_csv(b$installments, file.path(dir, "installments.csv"))
  message("Wrote ", nrow(b$loans), " loans and ", nrow(b$installments), " installments to ", dir, "/")
  invisible(b)
}

if (sys.nframe() == 0) write_simulated()
