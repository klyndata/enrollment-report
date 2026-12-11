suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
})
source("more_work.R")

# ---------------------------------------------------------------- Synthetic data
as_of    <- as.Date("2026-11-30")
deadline <- as.Date("2027-03-31")
target_total <- 480

sites <- read.csv("data/sites.csv", stringsAsFactors = FALSE)
sites$activated <- as.Date(sites$activated)
referrals <- read.csv("data/referrals.csv", stringsAsFactors = FALSE, na.strings = "")
for (v in c("referred", "passed_prescreen", "booked_visit", "screened", "enrolled"))
  referrals[[v]] <- as.Date(referrals[[v]])

fmt_n   <- function(x) formatC(round(x), format = "d", big.mark = ",")
fmt_pct <- function(x) paste0(round(100 * x), "%")
fmt_day <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B"))

# ---------------------------------------------------------------- Status
enrolled_dates <- referrals$enrolled[!is.na(referrals$enrolled)]
n_enrolled <- length(enrolled_dates)
weekly <- vapply(1:8, function(w) sum(enrolled_dates > as_of - 7 * w & enrolled_dates <= as_of - 7 * (w - 1)), numeric(1))
finish_at <- function(pace) as_of + ceiling(7 * (target_total - n_enrolled) / pace)
finish_avg  <- finish_at(mean(weekly))
finish_slow <- finish_at(min(weekly))
finish_fast <- finish_at(max(weekly))

# ---------------------------------------------------------------- Journey
steps <- data.frame(
  key   = c("referred", "passed_prescreen", "booked_visit", "screened", "enrolled"),
  label = c("Referred", "Passed phone\npre-screen", "Booked a\nsite visit", "Screened\nat the site", "Enrolled"),
  stringsAsFactors = FALSE)
steps$n <- vapply(steps$key, function(k) sum(!is.na(referrals[[k]])), numeric(1))
in_progress <- sum(referrals$status == "In progress")

loss <- lapply(1:4, function(k) {
  x <- referrals$reason[referrals$status == "Lost" & referrals$lost_at_step %in% k]
  top <- sort(table(x), decreasing = TRUE)
  list(n = length(x), reason = tolower(names(top)[1]), share = top[[1]] / length(x))
})

by_channel <- aggregate(cbind(ref = 1, enr = !is.na(referrals$enrolled)) ~ channel, data = referrals, FUN = sum)
by_channel$conv <- by_channel$enr / by_channel$ref
worst <- by_channel[which.min(by_channel$conv), ]
best  <- by_channel[which.max(by_channel$conv), ]

# The flow: the stream of people narrows at each step; those who left peel off downward,
# with anyone still waiting on that step shown as a paler strip inside the branch, so widths always add up.
waiting <- vapply(1:4, function(k) sum(referrals$status == "In progress" &
  !is.na(referrals[[steps$key[k]]]) & is.na(referrals[[steps$key[k + 1]]])), numeric(1))
stopifnot(all(steps$n[1:4] - steps$n[2:5] == vapply(loss, `[[`, numeric(1), "n") + waiting))

W <- 1000; H <- 310; top <- 6; flow_h <- 150; loss_y <- top + flow_h + 52; node_w <- 8
node_x <- (seq_len(5) - .5) / 5 * W - node_w / 2   # step bars sit under the step labels
loss_x <- function(k) (node_x[k] + node_x[k + 1]) / 2 + node_w / 2

flow_svg <- function() {
  s <- flow_h / steps$n[1]; hk <- steps$n * s
  link <- function(x0, y0a, y0b, x1, y1a, y1b, cls, tip) {
    mx <- (x0 + x1) / 2
    sprintf('<path d="M %.1f %.1f C %.1f %.1f %.1f %.1f %.1f %.1f L %.1f %.1f C %.1f %.1f %.1f %.1f %.1f %.1f Z" class="%s"><title>%s</title></path>',
            x0, y0a, mx, y0a, mx, y1a, x1, y1a, x1, y1b, mx, y1b, mx, y0b, x0, y0b, cls, tip)
  }
  out <- character(0)
  for (k in 1:4) {
    x0 <- node_x[k] + node_w; y_split <- top + hk[k + 1]
    t_wait <- waiting[k] * s; t_lost <- loss[[k]]$n * s; lx <- loss_x(k)
    out <- c(out,
      link(x0, top, y_split, node_x[k + 1], top, y_split, if (k == 4) "link-enrolled" else "link-main",
           sprintf("%s went on to %s", fmt_n(steps$n[k + 1]), tolower(gsub("\n", " ", steps$label[k + 1])))),
      link(x0, y_split, y_split + t_wait, lx, loss_y, loss_y + t_wait, "link-wait",
           sprintf("%s still in progress", fmt_n(waiting[k]))),
      link(x0, y_split + t_wait, y_split + t_wait + t_lost, lx, loss_y + t_wait, loss_y + t_wait + t_lost, "link-lost",
           sprintf("%s left: %s (%s)", fmt_n(loss[[k]]$n), loss[[k]]$reason, fmt_pct(loss[[k]]$share))),
      sprintf('<rect x="%.1f" y="%.1f" width="%d" height="%.1f" class="node-wait"/>', lx, loss_y, node_w, t_wait),
      sprintf('<rect x="%.1f" y="%.1f" width="%d" height="%.1f" class="node-lost"/>', lx, loss_y + t_wait, node_w, t_lost))
  }
  for (k in 1:5) out <- c(out, sprintf('<rect x="%.1f" y="%.1f" width="%d" height="%.1f" class="%s"/>',
                                       node_x[k], top, node_w, hk[k], if (k == 5) "node-enrolled" else "node-main"))
  sprintf('<svg viewBox="0 0 %d %d" preserveAspectRatio="none" class="flow-svg" role="img" aria-label="%s">%s</svg>',
          W, H, paste(sprintf("%s: %s", gsub("\n", " ", steps$label), fmt_n(steps$n)), collapse = "; "),
          paste(out, collapse = ""))
}
loss_label_pos <- function(k) list(left = 100 * (loss_x(k) + node_w + 10) / W, top = loss_y - 2)

# ---------------------------------------------------------------- Sites
sites$enrolled <- vapply(sites$site, function(s) sum(referrals$site == s & !is.na(referrals$enrolled)), numeric(1))
sites$expected <- sites$target * pmin(1, as.numeric(as_of - sites$activated) / as.numeric(deadline - sites$activated))
sites$gap <- round(sites$enrolled - sites$expected)
sites <- sites[order(sites$gap), ]
scale_max <- max(sites$target)
behind <- sites[sites$gap <= -5, ]
