# app.R ---- Loan Book Decision Intelligence (Shiny, v2) --------------------------------
# Run locally:  shiny::runApp()      Deploy: see deploy.R (shinyapps.io)
# Portfolio logic lives in metrics.R. Data is synthetic until a user uploads their own CSVs.

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(bsicons)
  library(dplyr); library(tidyr); library(lubridate); library(readr)
  library(plotly); library(reactable); library(htmltools)
})
options(shiny.maxRequestSize = 30 * 1024^2)
source("metrics.R", local = TRUE)
source("simulate.R", local = TRUE)

TEAL <- "#0f766e"; AMBER <- "#d97706"; RED <- "#dc2626"; SLATE <- "#94a3b8"; BLUE <- "#2563eb"
SAMPLE_ASOF <- as.Date("2026-11-30")

# ---- Styling and export script, embedded so nothing can fail to load ----------------
app_css <- r"---(
body { background: #f4f6f8; }
.card { border: 0; border-radius: 14px; box-shadow: 0 1px 3px rgba(16,24,40,.08); }
.card-header { background: transparent; font-weight: 600; border-bottom: 0; }
.bslib-value-box { border-radius: 14px; min-height: 130px; }
.bslib-value-box .value-box-value { font-size: 1.8rem; font-weight: 700; }
.bslib-value-box .value-box-title { font-size: .9rem; opacity: .9; }
.verdict { border-radius: 14px; padding: 1rem 1.25rem; margin-bottom: 1rem; color: #fff; }
.verdict-red { background: #b91c1c; } .verdict-amber { background: #b45309; } .verdict-green { background: #0f766e; }
.verdict-head { font-size: 1.55rem; font-weight: 700; line-height: 1.25; }
.verdict-sub { opacity: .95; margin-top: .3rem; }
.tag { display: inline-block; background: #fef3c7; color: #92400e; font-size: .72rem; font-weight: 700;
       padding: 2px 8px; border-radius: 999px; margin-left: .6rem; vertical-align: middle; }
.conf-dot { display: inline-block; width: 10px; height: 10px; border-radius: 50%; margin-right: 6px; }
.finding-table td { vertical-align: top; }
)---"

app_js <- r"---(
(function () {
  function pane() { return document.querySelector('.tab-content > .tab-pane.active'); }
  function tabLinks() { return Array.from(document.querySelectorAll('.navbar a.nav-link[data-value]')); }
  function activeLink() { return document.querySelector('.navbar a.nav-link.active[data-value]'); }
  function wait(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
  function capture(fileName) {
    var el = pane();
    if (!el) { return Promise.resolve(); }
    return html2canvas(el, { scale: 2, backgroundColor: '#f4f6f8', useCORS: true, logging: false,
      windowWidth: document.documentElement.clientWidth }).then(function (canvas) {
      var a = document.createElement('a');
      a.download = fileName; a.href = canvas.toDataURL('image/png');
      document.body.appendChild(a); a.click(); document.body.removeChild(a);
    });
  }
  window.snapTab = function () {
    var l = activeLink();
    capture('loan_book_' + (l ? l.getAttribute('data-value').toLowerCase() : 'dashboard') + '.png');
  };
  window.snapAll = async function () {
    var start = activeLink(), links = tabLinks();
    for (var i = 0; i < links.length; i++) {
      links[i].click(); await wait(3000);
      await capture('loan_book_' + links[i].getAttribute('data-value').toLowerCase() + '.png');
      await wait(600);
    }
    if (start) { start.click(); }
  };
})();
)---"

# ---- Small helpers ---------------------------------------------------------------------
fmt_k <- function(x) ifelse(abs(x) >= 1e6, sprintf("$%.2fM", x / 1e6),
                     ifelse(abs(x) >= 1e3, sprintf("$%.1fK", x / 1e3), sprintf("$%.0f", x)))

rag <- function(x, good, ok, higher = TRUE) {
  if (is.na(x)) return("secondary")
  if (higher) { if (x >= good) "success" else if (x >= ok) "warning" else "danger" }
  else        { if (x <= good) "success" else if (x <= ok) "warning" else "danger" }
}

style_plot <- function(p) {
  p %>% layout(
    font = list(family = "Inter, sans-serif", color = "#334155"),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    margin = list(l = 10, r = 10, t = 10, b = 10),
    legend = list(orientation = "h", y = -0.2)
  ) %>% config(displayModeBar = "hover", displaylogo = FALSE,
               modeBarButtons = list(list("toImage")),
               toImageButtonOptions = list(format = "png", filename = "loan_book_chart", scale = 2))
}

check_item <- function(kind, text) {
  ic <- switch(kind,
    ok   = bs_icon("check-circle-fill", class = "text-success"),
    warn = bs_icon("exclamation-triangle-fill", class = "text-warning"),
    err  = bs_icon("x-circle-fill", class = "text-danger"),
    bs_icon("info-circle-fill", class = "text-primary"))
  tags$div(class = "d-flex gap-2 mb-2", ic, tags$span(text))
}

# ---- Bundled sample data ---------------------------------------------------------------
load_bundled <- function() {
  if (file.exists("data/loans.csv") && file.exists("data/installments.csv")) {
    L <- read_csv("data/loans.csv", show_col_types = FALSE)
    I <- read_csv("data/installments.csv", show_col_types = FALSE)
  } else {
    b <- simulate_book(); L <- b$loans; I <- b$installments
  }
  list(
    loans = L %>% mutate(disb_date = as.Date(disb_date)),
    inst  = I %>% mutate(due_date = as.Date(due_date), paid_date = as.Date(paid_date),
                         amount_paid = coalesce(as.numeric(amount_paid), 0))
  )
}
BUNDLED <- load_bundled()

# ---- Upload: tolerant column names, cleaning and a plain-English data check -------------
ALIASES <- c(
  loanid = "loan_id", loan_no = "loan_id", loan_number = "loan_id", id = "loan_id",
  customer_id = "borrower_id", client_id = "borrower_id", borrower = "borrower_id",
  disbursement_date = "disb_date", disbursed_date = "disb_date", date_disbursed = "disb_date",
  disbursed_on = "disb_date", principal = "amount", loan_amount = "amount",
  disbursed_amount = "amount", tenor = "term", tenure = "term", term_months = "term",
  industry = "sector", installment_no = "inst_no", installment_number = "inst_no",
  instalment_no = "inst_no", due = "due_date", payment_date = "paid_date",
  date_paid = "paid_date", paid_on = "paid_date", amount_expected = "amount_due",
  scheduled_amount = "amount_due", installment_amount = "amount_due",
  amount_received = "amount_paid", paid_amount = "amount_paid"
)

apply_aliases <- function(x) {
  nm <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(names(x)))))
  hit <- nm %in% names(ALIASES)
  nm[hit] <- unname(ALIASES[nm[hit]])
  names(x) <- nm
  x[, !duplicated(names(x)), drop = FALSE]
}

to_chr  <- function(x) { x <- trimws(as.character(x)); x[x %in% c("", "NA", "N/A", "null", "NULL", "-")] <- NA; x }
to_num  <- function(x) suppressWarnings(readr::parse_number(to_chr(x)))
to_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  suppressWarnings(as.Date(lubridate::parse_date_time(
    to_chr(x), orders = c("Ymd", "dmY", "mdY", "Ymd HMS", "dmY HMS"), quiet = TRUE)))
}
fail_rate <- function(raw, parsed) {
  filled <- !is.na(to_chr(raw))
  if (!any(filled)) return(1)
  mean(is.na(parsed[filled]))
}

prepare_upload <- function(loans_raw, inst_raw) {
  errors <- character(); warns <- character(); notes <- character()
  L <- apply_aliases(loans_raw); I <- apply_aliases(inst_raw)

  mL <- setdiff(c("loan_id", "disb_date", "amount", "term"), names(L))
  mI <- setdiff(c("loan_id", "due_date", "amount_due", "paid_date"), names(I))
  if (length(mL)) errors <- c(errors, paste0("loans file is missing required column(s): ", paste(mL, collapse = ", "), "."))
  if (length(mI)) errors <- c(errors, paste0("installments file is missing required column(s): ", paste(mI, collapse = ", "), "."))
  if (length(errors)) return(list(ok = FALSE, errors = errors, warns = warns, notes = notes))

  if (!"borrower_id" %in% names(L)) { L$borrower_id <- L$loan_id
    notes <- c(notes, "No borrower_id column: each loan is treated as its own borrower, so concentration shows loans, not borrowers.") }
  if (!"sector" %in% names(L)) { L$sector <- "Unspecified"
    notes <- c(notes, "No sector column: all loans are grouped as 'Unspecified', so the sector chart has one bar.") }
  if (!"region" %in% names(L)) L$region <- NA_character_
  if (!"monthly_flat_rate" %in% names(L)) L$monthly_flat_rate <- NA_real_

  d_disb <- to_date(L$disb_date)
  if (fail_rate(L$disb_date, d_disb) > 0.5)
    errors <- c(errors, "disb_date could not be read as dates. Use YYYY-MM-DD (for example 2026-03-15).")
  d_due <- to_date(I$due_date)
  if (fail_rate(I$due_date, d_due) > 0.5)
    errors <- c(errors, "due_date could not be read as dates. Use YYYY-MM-DD (for example 2026-04-15).")
  if (length(errors)) return(list(ok = FALSE, errors = errors, warns = warns, notes = notes))

  L <- tibble(
    loan_id = to_chr(L$loan_id), borrower_id = to_chr(L$borrower_id),
    sector = ifelse(is.na(to_chr(L$sector)), "Unspecified", to_chr(L$sector)),
    region = to_chr(L$region), disb_date = d_disb, amount = to_num(L$amount),
    term = to_num(L$term), monthly_flat_rate = to_num(L$monthly_flat_rate)
  )
  L$borrower_id[is.na(L$borrower_id)] <- L$loan_id[is.na(L$borrower_id)]
  bad <- is.na(L$loan_id) | is.na(L$disb_date) | is.na(L$amount) | is.na(L$term) |
         (!is.na(L$term) & L$term <= 0) | (!is.na(L$amount) & L$amount <= 0)
  if (any(bad)) { warns <- c(warns, sprintf("%d loan row(s) with a missing or invalid loan_id, disb_date, amount or term were dropped.", sum(bad))); L <- L[!bad, ] }
  dup <- duplicated(L$loan_id)
  if (any(dup)) { warns <- c(warns, sprintf("%d duplicate loan_id row(s) were dropped (first one kept).", sum(dup))); L <- L[!dup, ] }
  L$term <- as.integer(round(L$term))
  if (nrow(L) == 0) return(list(ok = FALSE, errors = "No usable loan rows were found.", warns = warns, notes = notes))

  has_paid_amt <- "amount_paid" %in% names(I)
  I <- tibble(
    loan_id = to_chr(I$loan_id), due_date = d_due, amount_due = to_num(I$amount_due),
    paid_date = to_date(I$paid_date),
    amount_paid = if (has_paid_amt) to_num(I$amount_paid) else NA_real_,
    inst_no = if ("inst_no" %in% names(I)) as.integer(to_num(I$inst_no)) else NA_integer_
  )
  if (!has_paid_amt) notes <- c(notes, "No amount_paid column: it was set to amount_due where a paid_date exists, and 0 otherwise.")
  I$amount_paid <- ifelse(is.na(I$amount_paid), ifelse(is.na(I$paid_date), 0, I$amount_due), I$amount_paid)
  badI <- is.na(I$loan_id) | is.na(I$due_date) | is.na(I$amount_due)
  if (any(badI)) { warns <- c(warns, sprintf("%d installment row(s) with a missing loan_id, due_date or amount_due were dropped.", sum(badI))); I <- I[!badI, ] }
  orphan <- !I$loan_id %in% L$loan_id
  if (any(orphan)) { warns <- c(warns, sprintf("%d installment row(s) belong to loan_ids that are not in the loans file and were dropped.", sum(orphan))); I <- I[!orphan, ] }
  if (any(is.na(I$inst_no))) {
    I <- I %>% arrange(loan_id, due_date) %>% group_by(loan_id) %>% mutate(inst_no = row_number()) %>% ungroup()
    notes <- c(notes, "inst_no was missing or partly empty, so installments were numbered by due date within each loan.")
  }
  noinst <- !L$loan_id %in% I$loan_id
  if (any(noinst)) { warns <- c(warns, sprintf("%d loan(s) have no installments and were dropped, because repayment cannot be measured without them.", sum(noinst))); L <- L[!noinst, ] }
  if (nrow(L) == 0 || nrow(I) == 0) return(list(ok = FALSE, errors = "No loans with matching installments were found.", warns = warns, notes = notes))

  list(ok = TRUE, errors = character(), warns = warns, notes = notes,
       data = list(loans = L, inst = select(I, loan_id, inst_no, due_date, amount_due, paid_date, amount_paid)))
}

# ---- Point-in-time view ------------------------------------------------------------------
snap <- function(d, a) {
  loans <- d$loans %>% filter(disb_date <= a)
  inst <- d$inst %>%
    filter(loan_id %in% loans$loan_id) %>%
    mutate(later = !is.na(paid_date) & paid_date > a,
           paid_date = if_else(later, as.Date(NA), paid_date),
           amount_paid = if_else(later, 0, amount_paid)) %>%
    select(-later)
  list(loans = loans, inst = inst)
}

# ---- Owner, due date, expected effect and confidence level for each decision ----------------
enrich_queue <- function(q, asof) {
  q %>% mutate(
    Owner = case_when(
      grepl("on track", Decision, ignore.case = TRUE) ~ "Head of Sales",
      grepl("target", Decision, ignore.case = TRUE) ~ "Head of Sales",
      grepl("^Escalate|^Contact", Decision) ~ "Head of Collections",
      grepl("underwriting|^Watch", Decision) ~ "Credit Risk",
      grepl("exposure cap", Decision) ~ "CFO / Risk Committee",
      TRUE ~ "Management"),
    Due = case_when(
      grepl("on track", Decision, ignore.case = TRUE) ~ "Monthly",
      grepl("^Escalate|^Contact", Decision) ~ format(asof + 2, "%d %b"),
      grepl("target", Decision, ignore.case = TRUE) ~ format(asof + 7, "%d %b"),
      grepl("underwriting|exposure cap", Decision) ~ format(asof + 14, "%d %b"),
      grepl("^Watch", Decision) ~ format(asof + 28, "%d %b"),
      TRUE ~ "Monthly"),
    Effect = case_when(
      grepl("^Close or reframe", Decision) ~ paste0("Closes or resets a ", fmt_usd(Exposure), " shortfall"),
      grepl("^Escalate", Decision) ~ paste0("Protects ", fmt_usd(Exposure), " outstanding"),
      grepl("^Contact", Decision) ~ paste0("Stops ", fmt_usd(Exposure), " rolling into 30+ DPD"),
      grepl("underwriting", Decision) ~ paste0("Limits new exposure beyond ", fmt_usd(Exposure)),
      grepl("exposure cap", Decision) ~ paste0("Reduces single-name risk on ", fmt_usd(Exposure)),
      grepl("^Watch", Decision) ~ "Avoids acting on noise",
      TRUE ~ "Keeps the current course"),
    Conf = case_when(
      grepl("^Observed|^Strong", Confidence) ~ "High",
      grepl("^Projection", Confidence) ~ "Medium",
      TRUE ~ "Low")
  ) %>% select(Urgency, Decision, Evidence, Action, Owner, Due, Exposure, Confidence, Effect, Conf)
}

solved <- tibble::tribble(
  ~Problem, ~Solution,
  "With a small book, raw arrears rates swing wildly.", "Every rate is shown with a 95% Wilson score interval, which stays valid at small n.",
  "A sector with a handful of loans can look like an outlier by chance.", "Sector rates are also shrunk toward the book average (empirical Bayes, prior strength of 8 loans).",
  "Dashboards tend to overclaim.", "A sector is called Elevated only if its whole interval is above the book average. Otherwise: Inconclusive or Watch. Every decision carries a confidence level.",
  "A default-risk model would be unreliable on so few defaults.", "Deliberately not built.",
  "Changing the as-of date could leak later payments into earlier dates.", "Loans disbursed after the as-of date are dropped and later payments are ignored, so every date is a true point-in-time view.",
  "Real exports rarely match a template exactly.", "Upload accepts common column names, reads several date formats, and reports every dropped row or assumption in plain English.",
  "A snapshot cannot show direction.", "PAR30 is recomputed for each of the last 12 weeks to show whether risk is rising or falling.",
  "Findings without an owner or deadline do not get done.", "Every decision carries an owner, a due date and the dollar amount at stake.",
  "The word target is ambiguous.", "Progress is tracked on cumulative disbursements. Change pace_to_target() in metrics.R if it means outstanding portfolio."
)

# ---- UI --------------------------------------------------------------------------------------
ui <- page_navbar(
  title = "Loan Book Decision Intelligence",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = TEAL,
                   base_font = font_google("Inter", local = FALSE)),
  bg = "#0b1f2a", inverse = TRUE, fillable = FALSE,
  header = tags$head(
    tags$style(HTML(app_css)),
    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/html2canvas/1.4.1/html2canvas.min.js"),
    tags$script(HTML(app_js))
  ),
  sidebar = sidebar(
    title = "Controls", open = "closed", width = 300,
    dateInput("asof", "As-of date", value = SAMPLE_ASOF),
    numericInput("target", "Disbursement target ($)", value = 1e6, min = 1000, step = 50000),
    dateInput("tdate", "Target date", value = as.Date("2026-12-31")),
    numericInput("grace", "Grace days before a payment is late", value = 5, min = 0, max = 30),
    sliderInput("conc_limit", "Top-5 borrower concentration limit", min = 0.2, max = 0.6, value = 0.35, step = 0.01),
    sliderInput("par_limit", "PAR30 watch level (red at double)", min = 0.01, max = 0.15, value = 0.05, step = 0.005)
  ),
  nav_panel("Decisions",
    uiOutput("verdict"),
    uiOutput("valueboxes"),
    card(
      card_header(div(class = "d-flex justify-content-between align-items-center",
        span("Decision queue: what to do, who owns it, by when"),
        downloadButton("dl_queue", "CSV", class = "btn-sm btn-outline-primary"))),
      reactableOutput("queue")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Will we hit the target? Try a different pace"),
           sliderInput("whatif", "Daily disbursement pace vs today's trailing 6-week pace",
                       min = 0.5, max = 3, value = 1, step = 0.1, post = "x", ticks = FALSE, width = "100%"),
           uiOutput("whatif_txt"),
           plotlyOutput("p_progress", height = "320px")),
      card(card_header("Is risk rising or falling? PAR30, weekly"),
           uiOutput("par_note"),
           plotlyOutput("p_par", height = "400px"))
    )
  ),
  nav_panel("Portfolio",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Do newer cohorts repay as well as older ones? (shaded = 95% interval)"),
           plotlyOutput("p_cohort", height = "380px")),
      card(card_header(textOutput("t_sector", inline = TRUE)),
           plotlyOutput("p_sector", height = "380px"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header(textOutput("t_bucket", inline = TRUE)),
           plotlyOutput("p_bucket", height = "340px")),
      card(card_header(textOutput("t_top5", inline = TRUE)),
           plotlyOutput("p_top5", height = "340px"))
    )
  ),
  nav_panel("Findings",
    card(card_header("Situation, evidence, action and expected effect"), uiOutput("findings"))
  ),
  nav_panel("Data",
    layout_columns(
      col_widths = c(5, 7),
      card(card_header("1. Bring your own data"),
        p("Upload your loan book as two CSV files. Nothing is stored: files are read for your session only."),
        fileInput("loans_csv", "loans.csv", accept = c(".csv", "text/csv")),
        fileInput("inst_csv", "installments.csv", accept = c(".csv", "text/csv")),
        actionButton("reset", "Back to sample data", class = "btn-outline-secondary", icon = bs_icon("arrow-counterclockwise")),
        hr(),
        p(class = "text-muted small", "Not sure of the format? Download the sample files, replace the rows with yours and upload them."),
        div(class = "d-flex gap-2 flex-wrap",
            downloadButton("dl_loans_tpl", "Sample loans.csv", class = "btn-sm"),
            downloadButton("dl_inst_tpl", "Sample installments.csv", class = "btn-sm"))
      ),
      card(card_header("2. Data check"), uiOutput("data_check"))
    ),
    card(card_header("3. What the dashboard is reading"), uiOutput("data_summary"),
         layout_columns(col_widths = c(6, 6), reactableOutput("prev_loans"), reactableOutput("prev_inst"))),
    card(card_header("File format"), HTML("
<table class='table table-sm'>
<thead><tr><th>File</th><th>Required columns</th><th>Optional columns</th></tr></thead>
<tbody>
<tr><td><code>loans.csv</code></td><td>loan_id, disb_date, amount, term (months)</td><td>borrower_id, sector, region, monthly_flat_rate</td></tr>
<tr><td><code>installments.csv</code></td><td>loan_id, due_date, amount_due, paid_date (blank if unpaid)</td><td>inst_no, amount_paid</td></tr>
</tbody></table>
<p class='small text-muted mb-0'>Dates are best as YYYY-MM-DD. Common column names such as principal, tenor, customer_id or disbursement_date are recognised automatically. One row per installment, including future ones. Partial payments and unequal principal schedules are not handled yet.</p>"))
  ),
  nav_panel("Method",
    card(card_header("About this app"), HTML("
<p>The sample is <b>synthetic data</b> that shows format and method, not conclusions about any real lender.</p>
<h6>Statistics used</h6>
<ul>
<li>Arrears and on-time rates carry 95% Wilson score intervals, which stay valid at small sample sizes.</li>
<li>Sector estimates are also shrunk toward the book average (empirical Bayes, prior strength of 8 loans).</li>
<li>A sector is Elevated only when its whole interval sits above the book average. Otherwise the queue says Inconclusive or Watch.</li>
<li>Default-risk modelling is deliberately not shown: a book of this size cannot support one honestly.</li>
</ul>
<h6>Definitions</h6>
<ul>
<li>DPD: days since the oldest unpaid installment was due. PAR30: outstanding principal on loans 30+ DPD divided by total outstanding.</li>
<li>On-time: paid within the grace period. Collection efficiency: cash collected divided by cash due to date.</li>
<li>Outstanding principal assumes equal principal per installment.</li>
<li>Owners and due dates in the queue are suggested defaults. Edit them in <code>enrich_queue()</code> in app.R.</li>
</ul>")),
    card(card_header("Analytical problems and how they were solved"), uiOutput("solved_tbl"))
  ),
  nav_spacer(),
  nav_item(div(class = "d-flex gap-2 py-1",
    tags$button(class = "btn btn-sm btn-outline-light", onclick = "snapTab()", bs_icon("camera"), " This tab (PNG)"),
    tags$button(class = "btn btn-sm btn-outline-light", onclick = "snapAll()", bs_icon("images"), " All tabs (PNGs)")))
)

# ---- Server ----------------------------------------------------------------------------------
server <- function(input, output, session) {

  mode <- reactiveVal("sample")
  observeEvent(list(input$loans_csv, input$inst_csv), {
    if (!is.null(input$loans_csv) && !is.null(input$inst_csv)) mode("upload")
  })
  observeEvent(input$reset, mode("sample"))

  upload_result <- reactive({
    req(input$loans_csv, input$inst_csv)
    tryCatch({
      rd <- function(p) read_csv(p, col_types = cols(.default = col_character()),
                                 na = c("", "NA"), show_col_types = FALSE, progress = FALSE)
      prepare_upload(rd(input$loans_csv$datapath), rd(input$inst_csv$datapath))
    }, error = function(e) list(ok = FALSE, warns = character(), notes = character(),
      errors = paste("The files could not be read as comma-separated CSV:", conditionMessage(e))))
  })

  raw <- reactive({
    if (mode() == "upload") { u <- upload_result(); if (isTRUE(u$ok)) return(u$data) }
    BUNDLED
  })
  is_sample <- reactive(!(mode() == "upload" && isTRUE(upload_result()$ok)))

  observeEvent(raw(), {
    d <- raw()
    if (is_sample()) {
      updateDateInput(session, "asof", value = SAMPLE_ASOF)
      updateNumericInput(session, "target", value = 1e6)
      updateDateInput(session, "tdate", value = as.Date("2026-12-31"))
    } else {
      latest <- max(d$loans$disb_date, d$inst$paid_date, na.rm = TRUE)
      updateDateInput(session, "asof", value = latest)
      updateNumericInput(session, "target", value = ceiling(sum(d$loans$amount) * 1.25 / 10000) * 10000)
      updateDateInput(session, "tdate", value = latest + 30)
      showNotification("Your data is loaded. The as-of date, target and target date were set to sensible defaults: adjust them in Controls (the arrow at the left edge).",
                       type = "message", duration = 12)
    }
  }, ignoreInit = TRUE)

  # ---- Data tab
  output$data_check <- renderUI({
    one <- xor(is.null(input$loans_csv), is.null(input$inst_csv))
    if (one) return(check_item("info", "Select the other file too. Both are needed."))
    if (mode() != "upload")
      return(tagList(check_item("info", "Showing the bundled synthetic sample."),
                     check_item("info", "Upload both files to analyse your own book.")))
    u <- upload_result()
    head_item <- if (isTRUE(u$ok)) check_item("ok", "Your files were read successfully and the dashboard now uses them.")
                 else check_item("err", "Your files could not be used, so the sample data is still showing.")
    tagList(head_item,
            lapply(u$errors, function(t) check_item("err", t)),
            lapply(u$warns,  function(t) check_item("warn", t)),
            lapply(u$notes,  function(t) check_item("info", t)))
  })

  output$data_summary <- renderUI({
    d <- raw()
    tags$p(HTML(sprintf(
      "<b>%s</b> loans and <b>%s</b> installments. Disbursed %s to %s, %s in total. Source: <b>%s</b>.",
      format(nrow(d$loans), big.mark = ","), format(nrow(d$inst), big.mark = ","),
      format(min(d$loans$disb_date), "%d %b %Y"), format(max(d$loans$disb_date), "%d %b %Y"),
      fmt_usd(sum(d$loans$amount)), if (is_sample()) "bundled synthetic sample" else "your upload")))
  })
  output$prev_loans <- renderReactable(reactable(head(raw()$loans, 8), compact = TRUE, bordered = TRUE, defaultPageSize = 8))
  output$prev_inst  <- renderReactable(reactable(head(raw()$inst, 8), compact = TRUE, bordered = TRUE, defaultPageSize = 8))

  output$dl_loans_tpl <- downloadHandler("sample_loans.csv", function(file) write_csv(BUNDLED$loans, file))
  output$dl_inst_tpl  <- downloadHandler("sample_installments.csv", function(file) write_csv(BUNDLED$inst, file))

  # ---- Analysis
  res <- reactive({
    s <- snap(raw(), input$asof)
    validate(
      need(nrow(s$loans) > 0, "No loans were disbursed on or before the as-of date."),
      need(!is.na(input$target) && input$target > 0, "Enter a positive target."),
      need(!is.na(input$grace), "Enter the grace days."),
      need(input$tdate > input$asof, "The target date must be after the as-of date.")
    )
    ls <- loan_status(s$loans, s$inst, input$asof)
    validate(need(any(ls$outstanding > 0), "No outstanding loans at the as-of date."))
    k     <- portfolio_kpis(ls, s$inst, input$asof, input$grace)
    cc    <- cohort_curve(s$inst, s$loans, input$asof, input$grace)
    sec   <- sector_risk(ls)
    conc  <- concentration(ls)
    pace  <- pace_to_target(s$loans, input$asof, input$target, input$tdate)
    queue <- enrich_queue(decision_queue(ls, sec, conc, pace, conc_limit = input$conc_limit), input$asof)
    list(loans = s$loans, ls = ls, k = k, cc = cc, sec = sec, conc = conc, pace = pace, queue = queue)
  })

  trend <- reactive({
    d <- raw(); a <- input$asof
    req(!is.na(a))
    dates <- seq(a - 7 * 11, a, by = 7)
    dates <- dates[dates >= min(d$loans$disb_date)]
    bind_rows(lapply(dates, function(dt) {
      s <- snap(d, dt)
      if (nrow(s$loans) == 0) return(NULL)
      ls <- loan_status(s$loans, s$inst, dt)
      act <- ls[ls$outstanding > 0, ]
      if (nrow(act) == 0) return(NULL)
      tibble(date = dt, par30 = sum(act$outstanding[act$dpd >= 30]) / sum(act$outstanding))
    }))
  })

  # ---- Decisions tab
  output$verdict <- renderUI({
    r <- res(); k <- r$k; pace <- r$pace; q <- r$queue
    gap <- pace$target - pace$projected
    bad <- filter(r$ls, outstanding > 0, dpd >= 30)
    cls <- if (any(q$Urgency == "High")) "verdict-red" else if (any(q$Urgency == "Medium")) "verdict-amber" else "verdict-green"
    head_txt <- if (gap > 0) sprintf("On course to miss the %s target by %s", fmt_usd(pace$target), fmt_usd(gap))
                else sprintf("On course to hit the %s target", fmt_usd(pace$target))
    tail_txt <- if (nrow(bad) > 0) sprintf("%d loan%s 30+ days past due (%s) need escalation now.",
                                           nrow(bad), if (nrow(bad) == 1) " is" else "s are", fmt_usd(sum(bad$outstanding)))
                else "No loans are 30+ days past due."
    tags$div(class = paste("verdict", cls),
      tags$div(class = "verdict-head", head_txt, if (is_sample()) tags$span(class = "tag", "ILLUSTRATIVE DATA")),
      tags$div(class = "verdict-sub", tail_txt, sprintf(" PAR30 is %s. %d decisions need action. As of %s.",
        fmt_pct(k$par30), sum(q$Urgency != "Low"), format(input$asof, "%d %b %Y"))))
  })

  output$valueboxes <- renderUI({
    r <- res(); k <- r$k; pace <- r$pace; tr <- trend()
    prev <- tr$par30[tr$date == (input$asof - 28)]
    delta <- if (length(prev) == 1) sprintf("%s %.1f pts vs 4 weeks ago", if (k$par30 >= prev) "Up" else "Down", abs(k$par30 - prev) * 100)
             else "No 4-week history"
    layout_column_wrap(
      width = "200px", fill = FALSE,
      value_box("Disbursed to date", fmt_usd(k$disbursed),
                tags$small(sprintf("%s of target. Projected %s", fmt_pct(k$disbursed / pace$target, 0), fmt_usd(pace$projected))),
                showcase = bs_icon("cash-stack"), theme = rag(pace$projected / pace$target, 1, 0.9)),
      value_box("Outstanding book", fmt_usd(k$outstanding), tags$small(sprintf("%d active loans", k$n_active)),
                showcase = bs_icon("wallet2"), theme = "secondary"),
      value_box("PAR30 (by value)", fmt_pct(k$par30), tags$small(delta),
                showcase = bs_icon("exclamation-triangle"),
                theme = rag(k$par30, input$par_limit, 2 * input$par_limit, higher = FALSE)),
      value_box("On-time repayment", fmt_pct(k$ontime), tags$small("Paid within the grace period"),
                showcase = bs_icon("check2-circle"), theme = rag(k$ontime, 0.85, 0.75)),
      value_box("Collection efficiency", fmt_pct(k$collection_eff), tags$small("Cash collected vs due"),
                showcase = bs_icon("bullseye"), theme = rag(k$collection_eff, 0.95, 0.90))
    )
  })

  output$queue <- renderReactable({
    qd <- res()$queue
    urg  <- c(High = "#dc2626", Medium = "#d97706", Low = "#64748b")
    cdot <- c(High = TEAL, Medium = AMBER, Low = SLATE)
    reactable(qd, borderless = TRUE, highlight = TRUE, wrap = TRUE, compact = TRUE, defaultPageSize = 8,
      columns = list(
        Urgency = colDef(width = 85, cell = function(value) {
          span(value, style = sprintf("background:%s;color:#fff;padding:2px 10px;border-radius:999px;font-size:12px;font-weight:600;", urg[[value]]))
        }),
        Decision = colDef(minWidth = 170, style = list(fontWeight = 600)),
        Evidence = colDef(minWidth = 260),
        Action   = colDef(minWidth = 230),
        Owner    = colDef(minWidth = 130),
        Due      = colDef(width = 80),
        Exposure = colDef(name = "$ at stake", width = 95, align = "right", cell = function(v) fmt_usd(v)),
        Confidence = colDef(name = "Confidence", width = 110, cell = function(value, index) {
          lvl <- qd$Conf[index]
          span(title = value, span(class = "conf-dot", style = sprintf("background:%s;", cdot[[lvl]])), lvl)
        }),
        Effect = colDef(show = FALSE), Conf = colDef(show = FALSE)
      ))
  })

  output$dl_queue <- downloadHandler(
    filename = function() paste0("decision_queue_", input$asof, ".csv"),
    content = function(file) write_csv(select(res()$queue, -Conf), file))

  output$whatif_txt <- renderUI({
    pace <- res()$pace; m <- input$whatif
    pd <- pace$per_day * m
    proj <- pace$disbursed + pd * pace$days_left
    gap <- pace$target - proj
    need_x <- if (pace$per_day > 0) sprintf("%.1fx", pace$required_per_day / pace$per_day) else "n/a"
    tags$p(HTML(sprintf(
      "At <b>%s/day</b> (%.1fx today's pace) the book reaches <b>%s</b> by %s: %s. Hitting the target needs <b>%s/day</b> (%s today's pace).",
      fmt_k(pd), m, fmt_usd(proj), format(pace$target_date, "%d %b"),
      if (gap > 0) sprintf("<b style='color:#b91c1c'>%s short</b>", fmt_usd(gap)) else "<b style='color:#0f766e'>target met</b>",
      fmt_k(pace$required_per_day), need_x)))
  })

  output$p_progress <- renderPlotly({
    r <- res(); pace <- r$pace; m <- input$whatif
    cum <- r$loans %>% arrange(disb_date) %>% mutate(cum = cumsum(amount))
    now_line <- tibble(date = c(input$asof, pace$target_date), cum = c(pace$disbursed, pace$projected))
    alt_line <- tibble(date = c(input$asof, pace$target_date),
                       cum = c(pace$disbursed, pace$disbursed + pace$per_day * m * pace$days_left))
    p <- plot_ly() %>%
      add_lines(data = cum, x = ~disb_date, y = ~cum, name = "Disbursed",
                line = list(color = TEAL, width = 3, shape = "hv")) %>%
      add_lines(data = now_line, x = ~date, y = ~cum, name = "Current pace",
                line = list(color = AMBER, width = 3, dash = "dash"))
    if (abs(m - 1) > 0.001)
      p <- p %>% add_lines(data = alt_line, x = ~date, y = ~cum, name = "What-if pace",
                           line = list(color = BLUE, width = 3))
    p %>% add_lines(x = c(min(cum$disb_date), pace$target_date), y = c(pace$target, pace$target),
                    name = "Target", line = list(color = SLATE, width = 2, dash = "dot")) %>%
      layout(yaxis = list(title = "", tickprefix = "$", rangemode = "tozero"), xaxis = list(title = "")) %>%
      style_plot()
  })

  output$par_note <- renderUI({
    tr <- trend()
    validate(need(nrow(tr) >= 2, "Not enough history yet for a trend."))
    first <- tr[1, ]; last <- tr[nrow(tr), ]
    dir <- if (last$par30 > first$par30 + 0.005) "risen" else if (last$par30 < first$par30 - 0.005) "fallen" else "held steady"
    tags$p(HTML(sprintf("PAR30 has <b>%s</b> from %s to %s over %d weeks (watch level %s).",
      dir, fmt_pct(first$par30), fmt_pct(last$par30), nrow(tr) - 1, fmt_pct(input$par_limit))))
  })

  output$p_par <- renderPlotly({
    tr <- trend()
    validate(need(nrow(tr) >= 2, "Not enough history yet for a trend."))
    plot_ly(tr, x = ~date, y = ~par30, type = "scatter", mode = "lines+markers",
            line = list(color = RED, width = 3), marker = list(color = RED, size = 7),
            name = "PAR30", hovertemplate = "%{y:.1%}<extra></extra>") %>%
      add_lines(x = range(tr$date), y = rep(input$par_limit, 2), name = "Watch level",
                line = list(color = SLATE, dash = "dot", width = 2), hoverinfo = "skip") %>%
      layout(yaxis = list(title = "", tickformat = ".0%", rangemode = "tozero"), xaxis = list(title = "")) %>%
      style_plot()
  })

  # ---- Portfolio tab
  output$t_sector <- renderText({
    sec <- res()$sec
    n_el <- sum(sec$evidence == "Elevated"); small <- sum(sec$loans < 15)
    if (n_el > 0) sprintf("%d of %d sectors are statistically elevated (bars = 95%% CI, diamond = shrunk estimate)", n_el, nrow(sec))
    else sprintf("No sector can be called elevated yet: %d of %d have fewer than 15 loans", small, nrow(sec))
  })
  output$t_bucket <- renderText({
    ls <- res()$ls; k <- res()$k
    sprintf("%s of the book is current; %s is 30+ days past due",
            fmt_pct(sum(ls$outstanding[ls$bucket == "Current"]) / k$outstanding, 0),
            fmt_usd(sum(ls$outstanding[ls$outstanding > 0 & ls$dpd >= 30])))
  })
  output$t_top5 <- renderText({
    sprintf("Top 5 borrowers hold %s of the book (limit %s)", fmt_pct(res()$conc$top5_share), fmt_pct(input$conc_limit))
  })

  output$p_cohort <- renderPlotly({
    cc <- res()$cc %>% group_by(cohort) %>% filter(n() >= 2) %>% ungroup()
    validate(need(nrow(cc) > 0, "Not enough due installments yet for cohort curves."))
    pal <- rep(c("#0f766e", "#d97706", "#2563eb", "#9333ea"), length.out = length(unique(cc$cohort)))
    cc %>% mutate(cohort = factor(cohort)) %>%
      plot_ly(x = ~inst_no, color = ~cohort, colors = pal) %>%
      add_ribbons(ymin = ~lo, ymax = ~hi, opacity = 0.15, line = list(width = 0), showlegend = FALSE) %>%
      add_lines(y = ~rate, line = list(width = 3), text = ~sprintf("n=%d", n),
                hovertemplate = "%{y:.0%} (%{text})<extra></extra>") %>%
      layout(xaxis = list(title = "Installment number", dtick = 1),
             yaxis = list(title = "", tickformat = ".0%", range = c(0, 1.02))) %>%
      style_plot()
  })

  output$p_sector <- renderPlotly({
    sec <- res()$sec; ov <- attr(sec, "overall")
    s <- arrange(sec, rate) %>% mutate(sector = factor(sector, levels = sector))
    plot_ly(s, y = ~sector) %>%
      add_markers(x = ~rate, marker = list(color = TEAL, size = 11), name = "Observed",
                  error_x = ~list(type = "data", symmetric = FALSE, array = hi - rate,
                                  arrayminus = rate - lo, color = SLATE, thickness = 2),
                  text = ~sprintf("n=%d loans", loans), hovertemplate = "%{x:.0%} (%{text})<extra></extra>") %>%
      add_markers(x = ~shrunk, marker = list(color = AMBER, size = 9, symbol = "diamond"),
                  name = "Shrunk toward book", hovertemplate = "%{x:.0%}<extra></extra>") %>%
      layout(xaxis = list(title = "", tickformat = ".0%", range = c(-0.03, max(s$hi, ov) + 0.04)),
             yaxis = list(title = "", automargin = TRUE),
             shapes = list(list(type = "line", x0 = ov, x1 = ov, y0 = 0, y1 = 1, yref = "paper",
                                line = list(color = RED, dash = "dot", width = 2)))) %>%
      style_plot()
  })

  output$p_bucket <- renderPlotly({
    b <- res()$ls %>% filter(bucket != "Closed") %>% group_by(bucket) %>%
      summarise(outstanding = sum(outstanding), loans = n(), .groups = "drop")
    plot_ly(b, x = ~bucket, y = ~outstanding, type = "bar",
            marker = list(color = c("#0f766e", "#d97706", "#ea580c", "#dc2626")[as.integer(b$bucket)]),
            text = ~sprintf("%d loans", loans), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "%{y:$,.0f} (%{text})<extra></extra>") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "", tickprefix = "$")) %>%
      style_plot()
  })

  output$p_top5 <- renderPlotly({
    r <- res()
    t5 <- r$conc$top5 %>%
      mutate(share = outstanding / r$k$outstanding, borrower_id = factor(borrower_id, levels = rev(borrower_id)))
    plot_ly(t5, x = ~share, y = ~borrower_id, type = "bar", orientation = "h",
            marker = list(color = TEAL), text = ~sprintf("%.1f%%", 100 * share), textposition = "outside",
            cliponaxis = FALSE, hovertemplate = "%{x:.1%}<extra></extra>") %>%
      layout(xaxis = list(title = "", tickformat = ".0%", range = c(0, max(t5$share) * 1.2)),
             yaxis = list(title = "", automargin = TRUE)) %>%
      style_plot()
  })

  # ---- Findings and Method
  output$findings <- renderUI({
    q <- res()$queue
    tags$table(class = "table table-sm finding-table",
      tags$thead(tags$tr(lapply(c("Situation", "Evidence", "Action", "Owner and due", "Expected effect"), tags$th))),
      tags$tbody(lapply(seq_len(nrow(q)), function(i) tags$tr(
        tags$td(tags$b(q$Decision[i])), tags$td(q$Evidence[i]), tags$td(q$Action[i]),
        tags$td(paste0(q$Owner[i], ", by ", q$Due[i])), tags$td(q$Effect[i])))))
  })

  output$solved_tbl <- renderUI({
    tags$table(class = "table table-sm",
      tags$thead(tags$tr(tags$th("Problem"), tags$th("How it was solved"))),
      tags$tbody(lapply(seq_len(nrow(solved)), function(i) tags$tr(tags$td(solved$Problem[i]), tags$td(solved$Solution[i])))))
  })
}

shinyApp(ui, server)
