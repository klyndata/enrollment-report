# Links between Jake Klyn's portfolio apps. Same file in every app; edit URLs here only.
# Set PORTFOLIO_LOCAL=1 to point at local copies while previewing on this Mac.
portfolio_urls <- if (identical(Sys.getenv("PORTFOLIO_LOCAL"), "1")) {
  list(portfolio  = "http://127.0.0.1:7463/",
       revenue    = "http://127.0.0.1:7461/",
       enrollment = "http://127.0.0.1:7462/",
       species    = "https://jakeklyn.shinyapps.io/species-explorer/",
       film       = "https://jakeklyn.shinyapps.io/film/")
} else {
  list(portfolio  = "https://jakeklyn.shinyapps.io/portfolio/",
       revenue    = "https://jakeklyn.shinyapps.io/revenue-forecast/",
       enrollment = "https://jakeklyn.shinyapps.io/enrollment-report/",
       species    = "https://jakeklyn.shinyapps.io/species-explorer/",
       film       = "https://jakeklyn.shinyapps.io/film/")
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

# Tells visit-alerts (Cloudflare Worker) someone opened this app, at most once per 30 minutes per browser.
# Open any app once with ?notrack on the end of the address to stop alerts for your own browser.
visit_beacon <- function(app) {
  shiny::tags$script(shiny::HTML(sprintf(
    '(function(){try{var s=localStorage,k="visit:%s",n=Date.now();
if(/[?&]notrack/.test(location.search))s.setItem("visit-ignore","1");
if(s.getItem("visit-ignore")||n-(+s.getItem(k)||0)<18e5)return;s.setItem(k,n);
navigator.sendBeacon("https://visit-alerts.softshoulder-site.workers.dev/visit",JSON.stringify({app:"%s",ref:document.referrer}));}catch(e){}})();',
    app, app)))
}
