# deploy.R ---- publish to shinyapps.io -------------------------------------------
# 1. Create a free account at https://www.shinyapps.io
# 2. In the dashboard: Account -> Tokens -> Show -> copy the setAccountInfo() call
# 3. Paste it below (NEVER commit your token/secret to GitHub), then run this file.

# install.packages(c("rsconnect", "shiny", "bslib", "bsicons", "dplyr", "tidyr",
#                    "lubridate", "readr", "plotly", "reactable", "htmltools", "tibble"))

# rsconnect::setAccountInfo(name = "YOUR_ACCOUNT", token = "YOUR_TOKEN", secret = "YOUR_SECRET")

rsconnect::setAccountInfo(name='pd33wd-david-akande',
                          token='CB06DD1E8A996A36685162BC83BE6C90',
                          secret='1GGjH7UTFtziMJWCeAshVjAJmHmFdtwD0yNMQsj6')

rsconnect::deployApp(
  appFiles = c("app.R", "metrics.R", "simulate.R", "www/custom.css",
               list.files("data", full.names = TRUE)),
  appName  = "loan-book-dashboard"
)
