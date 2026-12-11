source("global.R")

journey <- div(class = "journey",
  div(class = "steps",
      lapply(seq_len(nrow(steps)), function(i)
        div(class = paste("step", if (i == nrow(steps)) "last"),
            div(class = "step-n", fmt_n(steps$n[i])),
            div(class = "step-l", HTML(gsub("\n", "<br/>", steps$label[i])))))),
  div(class = "flow-wrap", HTML(flow_svg()),
  div(class = "losses",
      lapply(1:4, function(k)
        div(class = "loss", style = with(loss_label_pos(k), sprintf("left:%.1f%%;top:%.0fpx", left, top)),
            div(class = "loss-n", paste(fmt_n(loss[[k]]$n), "left")),
            div(class = "loss-r", sprintf("%s (%s)", loss[[k]]$reason, fmt_pct(loss[[k]]$share))))))))

site_rows <- lapply(seq_len(nrow(sites)), function(i) {
  s <- sites[i, ]; pos <- function(v) sprintf("%.2f%%", 100 * v / scale_max)
  lo <- min(s$enrolled, s$expected); hi <- max(s$enrolled, s$expected)
  div(class = "site",
      div(class = "site-name", s$city),
      div(class = "track",
          title = sprintf("%s: %d enrolled, %.0f expected by now, target %d", s$city, s$enrolled, s$expected, s$target),
          span(class = "target", style = sprintf("width:%s", pos(s$target))),
          span(class = "gapline", style = sprintf("left:%s;width:%s", pos(lo), pos(hi - lo))),
          span(class = "expected", style = sprintf("left:%s", pos(s$expected))),
          span(class = "dot", style = sprintf("left:%s", pos(s$enrolled)))),
      div(class = "site-gap", if (s$gap < 0) sprintf("%d behind", -s$gap) else if (s$gap > 0) sprintf("%d ahead", s$gap) else "on plan"))
})

ui <- bslib::page_fluid(
  title = "Study EX-201 enrollment (synthetic data)",
  theme = bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#1d1d1f"),
  tags$head(tags$link(rel = "stylesheet", href = "report.css"), visit_beacon("enrollment-report")),

  tags$main(class = "page",
    tags$header(
      div(class = "kicker", span("Study EX-201 · Enrollment · ", fmt_day(as_of), " 2026"),
          span(class = "synthetic-tag", "Synthetic data")),
      h1(sprintf("%s of %s patients enrolled", fmt_n(n_enrolled), fmt_n(target_total))),
      p(class = "dek", sprintf(
        "At the pace of the last eight weeks, enrollment completes around %s, %d days before the %s deadline. At the slowest recent pace it would finish on %s, after the deadline.",
        fmt_day(finish_avg), as.integer(deadline - finish_avg), fmt_day(deadline), fmt_day(finish_slow)))),

    tags$section(
      h2("From referral to enrollment"),
      p(class = "lede", sprintf(
        "Of %s people referred, %s enrolled. At each step, the people who left flow down in gray; the paler strip is people still waiting on that step.",
        fmt_n(steps$n[1]), fmt_n(steps$n[5]))),
      journey,
      tags$ul(class = "loss-list",
              lapply(1:4, function(k) tags$li(
                tags$b(paste(fmt_n(loss[[k]]$n), "left")), sprintf(" between %s and %s, most often %s (%s)",
                  tolower(gsub("\n", " ", steps$label[k])), tolower(gsub("\n", " ", steps$label[k + 1])),
                  loss[[k]]$reason, fmt_pct(loss[[k]]$share))))),
      p(class = "note", sprintf(
        "%s bring %s of referrals but %s of enrollments: %s of those referrals enroll, against %s from %s.",
        worst$channel, fmt_pct(worst$ref / sum(by_channel$ref)), fmt_pct(worst$enr / sum(by_channel$enr)),
        fmt_pct(worst$conv), fmt_pct(best$conv), tolower(sub(" referral", "s", best$channel))))),

    tags$section(
      h2("Sites against plan"),
      p(class = "lede", sprintf(
        "%d of 12 sites are five or more patients behind where their plan puts them today. %s is furthest behind: %d enrolled, %.0f expected.",
        nrow(behind), sites$city[1], sites$enrolled[1], sites$expected[1])),
      div(class = "key",
          span(class = "ki", span(class = "kd"), "Enrolled"),
          span(class = "ki", span(class = "ke"), "Expected by today"),
          span(class = "ki", span(class = "kt"), "Site target")),
      div(class = "sites", site_rows),
      div(class = "axis", span("0"), span(paste(scale_max, "patients")))),

    tags$footer(sprintf(
      "Synthetic data for a fictional trial: no real patients, sites or sponsor. %s people still in progress are not counted as having left. A site’s plan is a straight line from its start date to its target on %s.",
      fmt_n(in_progress), fmt_day(deadline)), more_work("enrollment"))
  )
)
