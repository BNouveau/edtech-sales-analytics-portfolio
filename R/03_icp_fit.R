# 03_icp_fit.R
# Ideal customer profile: compare adopters with the baseline, turn lift into points,
# then check the fit score on held-out districts.
suppressPackageStartupMessages({library(dplyr); library(pROC)})
d <- read.csv("data/districts.csv")
d <- d %>% mutate(
  size_band = cut(enrollment, c(0, 1000, 3000, 10000, Inf), right = FALSE,
                  labels = c("Under 1,000", "1,000-2,999", "3,000-9,999", "10,000+")),
  math_band = ifelse(math_vs_state > 0, "At or above state", "Below state"),
  devices = ifelse(devices_1to1 == 1, "1:1 devices", "No 1:1"))

set.seed(3); train <- runif(nrow(d)) < 0.7
tr <- d[train, ]; te <- d[!train, ]
attrs <- c("size_band", "locale", "math_band", "devices")

# Lift per attribute level, shrunk toward 1 with an m-estimate (M pseudo-adopters spread
# in baseline proportions), so a level seen in only a handful of adopters can't dominate.
# Points = 10 x log(lift): a naive-Bayes log-likelihood ratio people can read and add up.
pts <- do.call(rbind, lapply(attrs, function(a) {
  lv <- sort(unique(as.character(tr[[a]])))
  A <- sum(tr$adopted_2026); B <- nrow(tr); M <- 20
  do.call(rbind, lapply(lv, function(v) {
    a_n <- sum(tr$adopted_2026 == 1 & tr[[a]] == v); b_n <- sum(tr[[a]] == v)
    sb <- b_n / B; sa <- (a_n + M * sb) / (A + M)
    data.frame(attribute = a, level = v, share_adopters = a_n / A, share_baseline = b_n / B,
               lift = sa / sb, points = round(10 * log(sa / sb)))
  }))
}))

score <- function(df) {
  s <- rep(0, nrow(df))
  for (a in attrs) s <- s + pts$points[match(paste(a, df[[a]]), paste(pts$attribute, pts$level))]
  s
}
rng <- range(score(tr))
fit100 <- function(df) round(100 * (score(df) - rng[1]) / diff(rng))
te$fit <- fit100(te)
te$quintile <- ntile(te$fit + runif(nrow(te), 0, 1e-6), 5)   # tiny jitter breaks ties

q <- te %>% group_by(quintile) %>%
  summarise(districts = n(), adopters = sum(adopted_2026), rate = mean(adopted_2026),
            fit_min = min(fit), fit_max = max(fit), .groups = "drop")
auc_fit <- as.numeric(auc(te$adopted_2026, te$fit, quiet = TRUE))

write.csv(pts %>% mutate(across(where(is.numeric), ~ round(.x, 3))), "output/icp_points.csv", row.names = FALSE)
write.csv(q %>% mutate(rate = round(rate, 3)), "output/icp_quintiles.csv", row.names = FALSE)
print(pts, digits = 3); print(q)
cat(sprintf("Holdout: n=%d, base rate %.3f, fit-score AUC %.3f, top/bottom quintile ratio %.1fx\n",
    nrow(te), mean(te$adopted_2026), auc_fit, q$rate[5] / q$rate[1]))
ad <- d[d$adopted_2026 == 1, ]
cat(sprintf("Adopters under 3,000 students: %.0f%% (a 3,000+ size rule would set these aside)\n",
    100 * mean(ad$enrollment < 3000)))
cat(sprintf("Median adopter enrollment: %s\n", format(median(ad$enrollment), big.mark = ",")))
