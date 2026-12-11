# Enrollment report

Where patients drop out on the way to enrollment, and which sites are behind plan, for a fictional Phase 2 trial.

**Live:** https://jakeklyn.shinyapps.io/enrollment-report/

- A patient-journey flow drawn to scale: people who continue flow right, people who leave flow down with their most common reason, and people still in progress are shown separately instead of being counted as lost.
- Every site against its plan to date, sorted from furthest behind.
- The flow widths are checked in code: at each step, continued + left + still waiting must equal the step before.

**All data is synthetic.** `data/generate_data.R` creates it (fixed seed), so the numbers are reproducible.

Built with R and Shiny; the flow diagram is hand-built SVG. Run locally with `shiny::runApp()`.

More work: https://jakeklyn.shinyapps.io/portfolio/
