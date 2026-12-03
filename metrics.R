# metrics.R ------------------------------------------------------------------
# All portfolio logic lives here so the dashboard stays thin and the same code
# runs unchanged on a real export with the same columns.

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(lubridate) })

fmt_usd <- function(x) ifelse(abs(x) >= 1e6, sprintf("$%.2fM", x / 1e6), sprintf("$%.0fK", x / 1e3))
fmt_pct <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)

# Wilson score interval for a proportion (behaves well at small n) --------------
wilson <- function(x, n, conf = 0.95) {
  z      <- qnorm(1 - (1 - conf) / 2)
  p      <- x / n
  denom  <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / denom
  half   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / denom
  tibble(lo = pmax(0, centre - half), hi = pmin(1, centre + half))
}

# One row per loan: repayment progress, days past due, outstanding, bucket -------
loan_status <- function(loans, inst, asof) {
  per <- inst %>%
    mutate(dpd_i = if_else(due_date <= asof & is.na(paid_date),
                           as.integer(asof - due_date), 0L)) %>%
    group_by(loan_id) %>%
    summarise(n_due = sum(due_date <= asof), n_paid = sum(!is.na(paid_date)),
              dpd = max(dpd_i), .groups = "drop")

  loans %>%
    left_join(per, by = "loan_id") %>%
    mutate(
      outstanding = pmax(amount - amount * n_paid / term, 0),
      bucket = factor(case_when(
        outstanding < 1 ~ "Closed",
        dpd == 0        ~ "Current",
        dpd < 30        ~ "1-29 DPD",
        dpd < 90        ~ "30-89 DPD",
        TRUE            ~ "90+ DPD"),
        levels = c("Current", "1-29 DPD", "30-89 DPD", "90+ DPD", "Closed"))
    )
}

portfolio_kpis <- function(ls, inst, asof, grace = 5) {
  active  <- filter(ls, outstanding > 0)
  due_all <- filter(inst, due_date <= asof)
  due_g   <- filter(inst, due_date + grace <= asof)
  list(
    disbursed      = sum(ls$amount),
    outstanding    = sum(active$outstanding),
    n_active       = nrow(active),
    par30          = sum(active$outstanding[active$dpd >= 30]) / sum(active$outstanding),
    par30_loans    = c(x = sum(active$dpd >= 30), n = nrow(active)),
    collection_eff = sum(due_all$amount_paid) / sum(due_all$amount_due),
    ontime         = mean(!is.na(due_g$paid_date) & due_g$paid_date <= due_g$due_date + grace)
  )
}

# On-time repayment rate by installment number, per disbursement-quarter cohort --
cohort_curve <- function(inst, loans, asof, grace = 5, min_n = 6) {
  d <- inst %>%
    left_join(select(loans, loan_id, disb_date), by = "loan_id") %>%
    filter(due_date + grace <= asof) %>%
    mutate(ontime = !is.na(paid_date) & paid_date <= due_date + grace,
           cohort = paste0(year(disb_date), " Q", quarter(disb_date))) %>%
    group_by(cohort, inst_no) %>%
    summarise(n = n(), x = sum(ontime), .groups = "drop") %>%
    filter(n >= min_n)
  bind_cols(d, wilson(d$x, d$n)) %>% mutate(rate = x / n)
}

# Sector arrears with Wilson CI + empirical-Bayes shrinkage toward book average ---
sector_risk <- function(ls, prior_strength = 8) {
  active  <- filter(ls, outstanding > 0)
  overall <- mean(active$dpd >= 30)
  s <- active %>%
    group_by(sector) %>%
    summarise(loans = n(), exposure = sum(outstanding), x = sum(dpd >= 30), .groups = "drop")
  s <- bind_cols(s, wilson(s$x, s$loans)) %>%
    mutate(
      rate     = x / loans,
      shrunk   = (x + prior_strength * overall) / (loans + prior_strength),
      evidence = case_when(lo > overall ~ "Elevated",
                           hi < overall ~ "Better than book",
                           TRUE         ~ "Inconclusive")
    ) %>% arrange(desc(rate))
  attr(s, "overall") <- overall
  s
}

concentration <- function(ls) {
  active <- filter(ls, outstanding > 0)
  by_b <- active %>% group_by(borrower_id) %>%
    summarise(outstanding = sum(outstanding), .groups = "drop") %>%
    arrange(desc(outstanding))
  top5 <- slice_head(by_b, n = 5)
  list(top5 = top5, top5_share = sum(top5$outstanding) / sum(active$outstanding),
       sector_share = active %>% group_by(sector) %>%
         summarise(share = sum(outstanding) / sum(active$outstanding), .groups = "drop") %>%
         arrange(desc(share)))
}

# Target tracking on cumulative disbursements ------------------------------------
pace_to_target <- function(loans, asof, target, target_date, window_days = 42) {
  recent    <- filter(loans, disb_date > asof - window_days, disb_date <= asof)
  per_day   <- sum(recent$amount) / window_days
  disbursed <- sum(loans$amount)
  days_left <- as.integer(target_date - asof)
  list(target = target, target_date = target_date, disbursed = disbursed,
       per_day = per_day, days_left = days_left,
       projected = disbursed + per_day * days_left,
       required_per_day = max(target - disbursed, 0) / days_left)
}

# Turns the numbers into ranked, evidence-graded decisions ------------------------
decision_queue <- function(ls, sec, conc, pace, conc_limit = 0.35) {
  active  <- filter(ls, outstanding > 0)
  overall <- attr(sec, "overall")
  rows <- list()
  add <- function(urgency, decision, evidence, action, exposure, confidence) {
    rows[[length(rows) + 1]] <<- tibble(Urgency = urgency, Decision = decision,
      Evidence = evidence, Action = action, Exposure = exposure, Confidence = confidence)
  }

  gap <- pace$target - pace$projected
  if (gap > 0) {
    add("High", "Close or reframe the target gap",
        sprintf("Projected %s by %s vs %s target. Needs %s/day; trailing pace is %s/day.",
                fmt_usd(pace$projected), format(pace$target_date, "%d %b"),
                fmt_usd(pace$target), fmt_usd(pace$required_per_day), fmt_usd(pace$per_day)),
        "Either push pipeline to close the gap, or tell funders the realistic year-end figure now.",
        gap, "Projection: assumes recent pace holds")
  } else {
    add("Low", "Target on track",
        sprintf("Projected %s vs %s target.", fmt_usd(pace$projected), fmt_usd(pace$target)),
        "Hold pace; do not loosen underwriting to chase volume.", 0, "Projection")
  }

  bad <- filter(active, dpd >= 30)
  if (nrow(bad) > 0)
    add("High", "Escalate loans 30+ days past due",
        sprintf("%d loans, %s outstanding (worst: %d DPD).", nrow(bad),
                fmt_usd(sum(bad$outstanding)), max(bad$dpd)),
        "Field visit, restructure or enforcement review; set provisioning for 90+ DPD.",
        sum(bad$outstanding), "Observed fact")

  early <- filter(active, dpd >= 1, dpd < 30)
  if (nrow(early) > 0)
    add("Medium", "Contact early-arrears borrowers this week",
        sprintf("%d loans, %s outstanding, 1-29 DPD.", nrow(early), fmt_usd(sum(early$outstanding))),
        "Reminder + call within 48h. This is the cheapest stage to recover.",
        sum(early$outstanding), "Observed fact")

  el <- filter(sec, evidence == "Elevated")
  for (i in seq_len(nrow(el)))
    add("High", paste("Tighten underwriting:", el$sector[i]),
        sprintf("%s of loans 30+ DPD (95%% CI %s-%s) vs %s book average; n=%d.",
                fmt_pct(el$rate[i]), fmt_pct(el$lo[i]), fmt_pct(el$hi[i]), fmt_pct(overall), el$loans[i]),
        "Cap new disbursements and require stronger data checks before next approvals.",
        el$exposure[i], "Strong: whole interval above book average")

  watch <- filter(sec, evidence == "Inconclusive", x >= 2, rate >= 1.5 * overall)
  for (i in seq_len(nrow(watch)))
    add("Low", paste("Watch:", watch$sector[i]),
        sprintf("%s of loans 30+ DPD on n=%d, but the interval (%s-%s) still includes the book average.",
                fmt_pct(watch$rate[i]), watch$loans[i], fmt_pct(watch$lo[i]), fmt_pct(watch$hi[i])),
        "No action yet. Re-test as more repayments arrive.",
        watch$exposure[i], "Weak: sample too small to call")

  if (conc$top5_share > conc_limit)
    add("Medium", "Set a single-borrower exposure cap",
        sprintf("Top 5 borrowers hold %s of the outstanding book (limit %s).",
                fmt_pct(conc$top5_share), fmt_pct(conc_limit)),
        "Agree a cap per borrower; syndicate or stagger the next large ticket.",
        sum(conc$top5$outstanding), "Observed fact")

  bind_rows(rows) %>%
    mutate(o = match(Urgency, c("High", "Medium", "Low"))) %>%
    arrange(o, desc(Exposure)) %>% select(-o)
}
