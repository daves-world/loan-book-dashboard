# Loan Book Decision Intelligence

An R Shiny dashboard that turns a loan book into a short list of decisions. Each one has the evidence behind it, an owner, a due date, the dollars at stake and an honest confidence level.

**Live app:** https://pd33wd-david-akande.shinyapps.io/loan-book-dashboard/

> The bundled data is **synthetic**. Upload your own loan book on the **Data** tab to analyse real numbers. Files are read for your session only.

## What it does

- **Decisions:** a one-line verdict, five status-coloured KPIs (green, amber or red), a ranked decision queue (owner, due date, $ at stake, confidence), a what-if slider on disbursement pace, and a 12-week PAR30 trend.
- **Portfolio:** cohort repayment, sector arrears with confidence intervals, arrears buckets and borrower concentration. Chart titles state the conclusion.
- **Findings:** situation, evidence, action, owner and expected effect for every decision.
- **Data:** upload two CSVs, get a plain-English data check, preview what is being read, download sample files.
- **Export:** one-click PNGs of the current tab or all tabs, plus a camera icon on each chart.

## Problems identified (synthetic book, 30 Nov 2026)

| # | Problem | Evidence |
|---|---------|----------|
| 1 | Disbursement target will be missed | $824K disbursed (82% of $1.00M). The trailing 6-week pace projects $914K by 31 Dec, a gap of $86K. Hitting target needs about $6K/day against about $3K/day. |
| 2 | Loans seriously past due | 2 loans are 30+ DPD with $20K outstanding, the worst at 132 days. PAR30 is 4.4% by value. |
| 3 | Early arrears building | 3 loans are 1-29 DPD with $36K outstanding. |
| 4 | Borrower concentration near the limit | The top 5 borrowers hold 34.2% of the outstanding book against a 35% limit. |
| 5 | Sector risk cannot be called | No sector's interval sits wholly above the book average. |

## How the analytical problems were solved

| Problem | Solution |
|---|---|
| Small books make raw rates swing wildly | 95% Wilson score intervals on every rate |
| A small sector can look like an outlier by chance | Empirical-Bayes shrinkage toward the book average (prior strength 8) |
| Dashboards overclaim | "Elevated" only if the whole interval is above the book average, and every decision carries a confidence level |
| Too few defaults for a risk model | Deliberately not built |
| Changing the as-of date could leak later payments | Point-in-time view: later loans dropped, later payments ignored |
| Real exports rarely match a template | Tolerant upload: common column names, several date formats, a plain-English report of every dropped row or assumption |
| A snapshot hides direction | PAR30 recomputed weekly for 12 weeks |
| Findings without owners do not get done | Owner, due date and $ at stake on every decision |

## Recommendations

**For the portfolio**
1. Close or reframe the $86K gap now: roughly double the daily pace, or tell funders the realistic year-end figure.
2. Escalate the 2 loans 30+ DPD (field visit, restructure or enforcement review) and provision for the 90+ DPD loan.
3. Contact the 3 early-arrears borrowers within 48 hours, the cheapest stage to recover.
4. Agree a single-borrower exposure cap before the top-5 share crosses 35%.
5. Do not tighten sector underwriting yet. Re-test as more repayments arrive.

**For the project**
1. Run it on a real, anonymised loan book and show one decision it would have changed.
2. Handle partial payments and unequal principal schedules.
3. Add unit tests for `metrics.R` and `prepare_upload()`.
4. Email the three top decisions every Monday.

## Use your own data

Open the **Data** tab and upload both files. Required columns:

- `loans.csv`: loan_id, disb_date, amount, term (months). Optional: borrower_id, sector, region, monthly_flat_rate.
- `installments.csv`: loan_id, due_date, amount_due, paid_date (blank if unpaid). Optional: inst_no, amount_paid.

Names such as `principal`, `tenor`, `customer_id` and `disbursement_date` are recognised, and dates can be YYYY-MM-DD or day/month/year. `test_uploads/` has a deliberately messy pair (different headers, dd/mm/yyyy dates, a duplicate loan and an orphan installment) to try the data check.

## Run it locally

```r
install.packages(c("shiny", "bslib", "bsicons", "dplyr", "tidyr", "lubridate",
                   "readr", "plotly", "reactable", "htmltools", "tibble"))
shiny::runApp()
```

## Deploy to shinyapps.io

Fill in your account details in `deploy.R` (never commit the token), then run it.

## Project structure

```
app.R          # Shiny app (UI, upload checks, charts)
metrics.R      # all portfolio logic
simulate.R     # synthetic data generator
deploy.R       # shinyapps.io deployment
snapshot.R     # optional: capture PNGs of the live app from your machine
test_uploads/  # messy sample CSVs for testing upload
dashboard.qmd, custom.scss, docs/   # earlier static Quarto version
```

## Author

David Akande, Statistician & Data Analyst (R, SQL, Power BI, Python).
