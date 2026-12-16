# 00_simulate.R
# Builds every synthetic dataset used in the portfolio. No real company,
# HubSpot, Snowflake or Bellwork records are used; all names are invented codes.
# Effect sizes were chosen to resemble the shape of the real analyses, not their values.

set.seed(2026)
dir.create("data", showWarnings = FALSE)

# ---------------------------------------------------------------------------
# 1. District universe (projects 2 and 3): 1,000 districts in 20 states
# ---------------------------------------------------------------------------
n <- 1000
states <- paste("State", LETTERS[1:20])
state <- sample(states, n, replace = TRUE)
state_re <- setNames(rnorm(20, 0, 0.35), states)          # state random intercepts
state_re["State A"] <- 0
cycle_state <- "State A"                                   # a state-mandated adoption cycle
state_hqim <- setNames(rbinom(20, 1, 0.25), states)        # state HQIM policy push

enrollment <- round(exp(rnorm(n, log(2600), 0.95)))
enrollment <- pmax(enrollment, 150)
log_enroll_c <- log(enrollment) - log(2600)
log_meetings <- rnorm(n, 3, 0.6)                           # board-record coverage
cov_c <- log_meetings - 3
locale <- sample(c("Suburban", "Town", "Rural", "City"), n, TRUE, prob = c(.38, .25, .23, .14))
math_vs_state <- round(rnorm(n, 2, 10), 1)                 # points vs state average
devices_1to1 <- rbinom(n, 1, 0.78)
z <- rnorm(n)                                              # latent "math concern"

sig <- function(b0, ...) rbinom(n, 1, plogis(b0 + 0.5 * cov_c + ...))
math_intervention     <- sig(-1.5, 0.9 * z)
proficiency_talk      <- sig(-1.7, 0.8 * z)
iready                <- sig(-1.4, 0.75 * z)
numeracy              <- sig(-2.0, 0.6 * z)
math_coach            <- sig(-1.7, 0.7 * z)
low_scores            <- rbinom(n, 1, plogis(-1 + 0.15 * z))
hqim_language         <- sig(-2.0, 0.35 * z + 0.6 * state_hqim[state])
edreports             <- sig(-2.8, 1.0 * hqim_language)
superintendent_search <- sig(-2.4)
adoption_in_progress  <- sig(-3.0, 0.5 * hqim_language)

lp <- -4.10 +
  1.80 * adoption_in_progress + 0.90 * hqim_language +
  0.50 * math_intervention + 0.40 * proficiency_talk +
  0.10 * iready +                                          # weak; mostly redundant with the cluster
  0.45 * cov_c + 0.10 * log_enroll_c +
  0.45 * (enrollment >= 1000 & enrollment < 10000) +
  0.30 * (locale == "Suburban") - 0.40 * (locale == "City") +
  0.30 * (math_vs_state > 0) + 0.80 * devices_1to1 +
  state_re[state] + 2.4 * (state == cycle_state)
adopted_2026 <- rbinom(n, 1, plogis(lp))

districts <- data.frame(
  district_id = sprintf("SYN-%04d", 1:n), state, cycle_state = as.integer(state == cycle_state),
  state_hqim_push = state_hqim[state], enrollment, log_meetings = round(log_meetings, 3),
  locale, math_vs_state, devices_1to1,
  adoption_in_progress, hqim_language, math_intervention, proficiency_talk, iready,
  numeracy, math_coach, low_scores, edreports, superintendent_search, adopted_2026,
  row.names = NULL)
write.csv(districts, "data/districts.csv", row.names = FALSE)

# ---------------------------------------------------------------------------
# 2. Weekly teacher task activity (project 1): 30 divisions, 16 school weeks
# ---------------------------------------------------------------------------
weeks <- 1:16                                   # week 1 = week of Sep 1, 2026
holiday_week <- 12                              # Thanksgiving week
rows <- list(); classes <- list(); k <- 0
for (d in 1:30) {
  div <- sprintf("Division %02d", d)
  mu_d <- exp(rnorm(1, log(1.9), 0.45))         # division typical tasks/week
  trend_d <- rnorm(1, 0, 0.045)                 # weekly drift on the log scale
  n_sch <- sample(3:10, 1)
  for (s in 1:n_sch) {
    n_t <- sample(4:12, 1)
    for (t in 1:n_t) {
      k <- k + 1
      tid <- sprintf("T%05d", k)
      lam <- mu_d * rgamma(1, shape = 2.2, rate = 2.2)
      if (runif(1) < 0.03) lam <- lam * 6       # a few power users
      has_students <- rbinom(1, 1, 0.92)
      lam_w <- lam * exp(trend_d * (weeks - 8)) * ifelse(weeks == holiday_week, 0.45, 1)
      tasks <- if (has_students == 1) rpois(16, lam_w) else rep(0L, 16)
      rows[[length(rows) + 1]] <- data.frame(division = div, school = sprintf("%s-S%02d", div, s),
        teacher_id = tid, role = "lead", has_active_students = has_students, week = weeks, tasks = tasks)
      cls <- sprintf("%s-C", tid)
      classes[[length(classes) + 1]] <- data.frame(class_id = cls, teacher_id = tid)
      if (runif(1) < 0.18) {                    # co-teacher on the same class: rarely assigns
        k <- k + 1
        cid <- sprintf("T%05d", k)
        rows[[length(rows) + 1]] <- data.frame(division = div, school = sprintf("%s-S%02d", div, s),
          teacher_id = cid, role = "co", has_active_students = 1, week = weeks,
          tasks = rpois(16, 0.08))
        classes[[length(classes) + 1]] <- data.frame(class_id = cls, teacher_id = cid)
      }
    }
  }
}
activity <- do.call(rbind, rows)
activity$week_start <- as.Date("2026-09-01") + 7 * (activity$week - 1)
write.csv(activity, "data/teacher_weekly_tasks.csv", row.names = FALSE)
write.csv(do.call(rbind, classes), "data/class_teachers.csv", row.names = FALSE)

# ---------------------------------------------------------------------------
# 3. CRM contacts and account status (project 4): 94 divisions, 6 regions
# ---------------------------------------------------------------------------
regions <- c(rep(1, 16), rep(2, 17), rep(5, 16), rep(6, 15), rep(7, 15), rep(8, 15))
ct <- list(); acct <- list(); j <- 0
for (d in seq_along(regions)) {
  div <- sprintf("CRM-Div %02d", d); r <- regions[d]
  n_c <- sample(2:9, 1)
  notes <- 1 + rnbinom(n_c, mu = 5, size = 1.2)
  if (runif(1) < 0.12 && n_c >= 2) notes[2] <- max(notes)      # occasional frequency tie
  days_ago <- round(rexp(n_c, 1 / 120))
  if (runif(1) < 0.08 && n_c >= 3) days_ago[3] <- min(days_ago) # occasional recency tie
  for (c in 1:n_c) {
    j <- j + 1
    ct[[j]] <- data.frame(division = div, region = r, contact_id = sprintf("C%04d", j),
      title = sample(c("Math Supervisor", "Director of C&I", "Instructional Coach",
                       "Assistant Superintendent", "Secondary Math Lead", "Technology Director"), 1),
      num_contacted_notes = notes[c],
      notes_last_contacted = as.Date("2026-12-01") - days_ago[c])
  }
  true_customer <- rbinom(1, 1, 0.6)
  fill_rate <- if (r %in% c(1, 2, 5)) 0.12 else 0.93          # field upkeep differs by region
  field <- if (true_customer == 1) rbinom(1, 1, fill_rate) else rbinom(1, 1, 0.02)
  acct[[d]] <- data.frame(division = div, region = r, verified_customer = true_customer,
                          current_customer_field = field)
}
write.csv(do.call(rbind, ct), "data/crm_contacts.csv", row.names = FALSE)
write.csv(do.call(rbind, acct), "data/crm_accounts.csv", row.names = FALSE)
cat("Synthetic data written to data/\n")
