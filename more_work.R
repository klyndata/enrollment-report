# Links between Jake Klyn's portfolio apps. Same file in every app; edit URLs here only.
# Set PORTFOLIO_LOCAL=1 to point at local copies while previewing on this Mac.
portfolio_urls <- if (identical(Sys.getenv("PORTFOLIO_LOCAL"), "1")) {
  list(portfolio  = "http://127.0.0.1:7463/",
       revenue    = "http://127.0.0.1:7461/",
       enrollment = "http://127.0.0.1:7462/",
       species    = "https://jakeklyn.shinyapps.io/species-explorer/")
} else {
  list(portfolio  = "https://jakeklyn.shinyapps.io/portfolio/",
       revenue    = "https://jakeklyn.shinyapps.io/revenue-forecast/",
       enrollment = "https://jakeklyn.shinyapps.io/enrollment-report/",
       species    = "https://jakeklyn.shinyapps.io/species-explorer/")
}

portfolio_titles <- c(revenue = "Revenue forecast", enrollment = "Enrollment report", species = "Species Explorer")

# A quiet line for an app's footer, linking the portfolio home and the other apps.
more_work <- function(self) {
  others <- setdiff(names(portfolio_titles), self)
  shiny::div(class = "more-work",
    "More work by Jake Klyn: ",
    shiny::tags$a(href = portfolio_urls$portfolio, "Portfolio"),
    lapply(others, function(k) shiny::tagList(" · ", shiny::tags$a(href = portfolio_urls[[k]], portfolio_titles[[k]]))))
}
