# Generates SYNTHETIC referral data for a fictional Phase 2 trial ("Study EX-201").
# No real patients, sites, sponsor or trial. Re-run to reproduce data/referrals.csv exactly.
# Usage (from the app folder): Rscript data/generate_data.R

set.seed(201)

as_of      <- as.Date("2026-11-30")
first_day  <- as.Date("2026-01-05")

sites <- data.frame(
  site      = sprintf("Site %02d", 1:12),
  city      = c("Portland", "Seattle", "Denver", "Phoenix", "Chicago", "Atlanta",
                "Boston", "Houston", "Minneapolis", "Nashville", "San Diego", "Columbus"),
  activated = as.Date(c("2026-01-05", "2026-01-19", "2026-02-02", "2026-02-02", "2026-02-16", "2026-03-02",
                        "2026-03-02", "2026-03-16", "2026-04-06", "2026-04-20", "2026-05-04", "2026-06-01")),
  target    = c(60, 55, 50, 45, 45, 40, 40, 40, 35, 25, 25, 20),   # sums to 480
  pass_rate = c(.72, .68, .60, .55, .70, .52, .74, .58, .66, .62, .45, .64),  # screening pass rate
  visit_wait= c(9, 11, 14, 21, 10, 18, 8, 16, 12, 13, 25, 11),             # mean days to first visit
  pull      = c(1.15, 1.05, .9, .85, 1.0, .95, 1.1, .9, .85, .8, .7, .75),  # share of referrals
  stringsAsFactors = FALSE
)

channels <- data.frame(
  channel   = c("Physician referral", "Patient advocacy group", "Online ads"),
  share     = c(.30, .25, .45),
  prescreen = c(.62, .50, .30),   # share who pass phone pre-screen
  schedule  = c(.85, .82, .70),
  attend    = c(.90, .88, .78),
  stringsAsFactors = FALSE
)

# --- referrals arrive daily from each site's activation date, with volume growing over the year
days <- seq(first_day, as_of, by = "day")
rows <- lapply(seq_len(nrow(sites)), function(i) {
  s <- sites[i, ]
  d <- days[days >= s$activated]
  ramp <- pmin(1, as.numeric(d - s$activated) / 60)           # sites take ~2 months to ramp up
  lambda <- 0.88 * s$pull * (0.35 + 0.65 * ramp) * ifelse(format(d, "%u") %in% c("6", "7"), .35, 1)
  n <- rpois(length(d), lambda)
  data.frame(site = s$site, referred = rep(d, n), stringsAsFactors = FALSE)
})
ref <- do.call(rbind, rows)
ref$channel <- sample(channels$channel, nrow(ref), replace = TRUE, prob = channels$share)
ref <- ref[order(ref$referred), ]
ref$id <- sprintf("R%05d", seq_len(nrow(ref)))

ch <- channels[match(ref$channel, channels$channel), ]
st <- sites[match(ref$site, sites$site), ]
n  <- nrow(ref)
gam <- function(n, mean, shape = 2) round(rgamma(n, shape = shape, rate = shape / mean))

# --- simulate each person's full path, then look at it as of the as-of date.
# Steps: passed phone pre-screen -> booked a site visit -> screened at the site -> enrolled.
ok1 <- runif(n) < ch$prescreen                      # passed phone pre-screen
ok2 <- ok1 & runif(n) < ch$schedule                 # booked a site visit
ok3 <- ok2 & runif(n) < ch$attend                   # attended and was screened
ok4 <- ok3 & runif(n) < st$pass_rate * .93          # passed screening and was randomized

call_d   <- ref$referred + 1 + gam(n, 3)            # date of the pre-screen call
book_d   <- call_d + 1 + gam(n, 5)                  # date the visit was booked (or they declined)
visit_d  <- book_d + gam(n, st$visit_wait)          # date of the site visit
enroll_d <- visit_d + 4 + gam(n, 9) + gam(n, 5)     # screening results, then randomization

D <- function(x) as.Date(x, origin = "1970-01-01")
sim <- data.frame(
  passed_prescreen = D(ifelse(ok1, call_d, NA)),
  booked_visit     = D(ifelse(ok2, book_d, NA)),
  screened         = D(ifelse(ok3, visit_d, NA)),
  enrolled         = D(ifelse(ok4, enroll_d, NA)))

# when a drop-out becomes known, and why
lost_step  <- ifelse(!ok1, 1, ifelse(!ok2, 2, ifelse(!ok3, 3, ifelse(!ok4, 4, NA))))
lost_known <- D(ifelse(!ok1, call_d, ifelse(!ok2, book_d, ifelse(!ok3, visit_d, ifelse(!ok4, enroll_d, NA)))))
reasons <- list(
  list(c("Did not meet criteria", "Could not be reached", "Not interested"), c(.58, .27, .15)),
  list(c("Declined after learning more", "Too far to travel", "Could not be reached"), c(.45, .35, .20)),
  list(c("Missed the visit", "Withdrew"), c(.65, .35)),
  list(c("Lab results out of range", "Exclusion found at visit", "Withdrew before randomization"), c(.55, .33, .12)))
reason <- rep(NA_character_, n)
for (k in 1:4) {
  m <- which(lost_step == k)
  reason[m] <- sample(reasons[[k]][[1]], length(m), replace = TRUE, prob = reasons[[k]][[2]])
}

# --- as of the as-of date: only what has already happened is recorded
for (v in names(sim)) sim[[v]][!is.na(sim[[v]]) & sim[[v]] > as_of] <- NA
status <- ifelse(!is.na(sim$enrolled), "Enrolled",
          ifelse(!is.na(lost_step) & lost_known <= as_of, "Lost", "In progress"))
reason[status != "Lost"] <- NA
lost_step[status != "Lost"] <- NA

out <- cbind(ref[, c("id", "site", "channel", "referred")], sim,
             status = status, lost_at_step = lost_step, reason = reason)
write.csv(out, file.path("data", "referrals.csv"), row.names = FALSE, na = "")
write.csv(sites[, c("site", "city", "activated", "target")], file.path("data", "sites.csv"), row.names = FALSE)
print(table(out$status))
