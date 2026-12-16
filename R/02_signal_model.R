# 02_signal_model.R
# Which board-record signals predict a math curriculum adoption, and which are redundant?
suppressPackageStartupMessages({library(lme4); library(glmnet); library(pROC)})
d <- read.csv("data/districts.csv")
d$log_enroll <- log(d$enrollment)
signals <- c("adoption_in_progress", "hqim_language", "math_intervention", "proficiency_talk",
             "iready", "numeracy", "math_coach", "low_scores", "edreports", "superintendent_search")
controls <- "log_meetings + log_enroll"     # board-record coverage + size

# --- 1. One adjusted logistic regression per signal
rank <- do.call(rbind, lapply(signals, function(s) {
  m <- glm(as.formula(paste("adopted_2026 ~", s, "+", controls)), binomial, data = d)
  b <- coef(summary(m))[s, ]
  data.frame(signal = s, n_with = sum(d[[s]]),
             rate_with = mean(d$adopted_2026[d[[s]] == 1]),
             rate_without = mean(d$adopted_2026[d[[s]] == 0]),
             or = exp(b[1]), lo = exp(b[1] - 1.96 * b[2]), hi = exp(b[1] + 1.96 * b[2]), p = b[4])
}))
rank$q_bh <- p.adjust(rank$p, "BH")
rank <- rank[order(-rank$lo), ]                      # rank by lower CI bound: rare noisy signals don't rise on luck

# --- 2. Redundancy step 1: phi correlation, greedy drop at |phi| >= 0.7
phi <- cor(d[signals])
up <- phi; up[lower.tri(up, diag = TRUE)] <- NA
max_phi <- max(abs(up), na.rm = TRUE)
pair <- which(abs(up) == max_phi, arr.ind = TRUE)
dropped_07 <- character(0)
for (s in rank$signal) {
  kept <- setdiff(rank$signal[seq_len(which(rank$signal == s) - 1)], dropped_07)
  if (length(kept) && any(abs(phi[s, kept]) >= 0.7)) dropped_07 <- c(dropped_07, s)
}

# --- 3. Redundancy step 2: sequential likelihood-ratio tests, strongest first
kept <- character(0)
base <- glm(as.formula(paste("adopted_2026 ~", controls)), binomial, data = d)
rank$lr_p <- NA; rank$decision <- NA
for (i in seq_len(nrow(rank))) {
  s <- rank$signal[i]
  if (rank$q_bh[i] >= 0.05) { rank$decision[i] <- "Not significant alone"; next }
  f1 <- as.formula(paste("adopted_2026 ~", paste(c(kept, s), collapse = " + "), "+", controls))
  m1 <- glm(f1, binomial, data = d)
  p <- anova(base, m1, test = "LRT")$`Pr(>Chi)`[2]
  rank$lr_p[i] <- p
  if (p < 0.05) { kept <- c(kept, s); base <- m1; rank$decision[i] <- "Kept" }
  else rank$decision[i] <- "Redundant"
}

# --- 4. Out-of-sample discrimination, 5-fold CV AUC
set.seed(7); fold <- sample(rep(1:5, length.out = nrow(d)))
cv_auc <- function(rhs) {
  pred <- numeric(nrow(d))
  for (k in 1:5) {
    m <- glm(as.formula(paste("adopted_2026 ~", rhs)), binomial, data = d[fold != k, ])
    pred[fold == k] <- predict(m, d[fold == k, ], type = "response")
  }
  as.numeric(auc(d$adopted_2026, pred, quiet = TRUE))
}
early <- c("hqim_language", "math_intervention", "proficiency_talk")
aucs <- c(controls_only = cv_auc(controls),
          early_triggers = cv_auc(paste(paste(early, collapse = " + "), "+", controls)),
          kept_signals = cv_auc(paste(paste(kept, collapse = " + "), "+", controls)))

# --- 5. Cycle-state check: state random intercept vs dropping the cycle state
f_kept <- paste("adopted_2026 ~", paste(kept, collapse = " + "), "+", controls)
glm_all <- glm(as.formula(f_kept), binomial, data = d)
glm_drop <- glm(as.formula(f_kept), binomial, data = d[d$cycle_state == 0, ])
d$log_meetings_c <- d$log_meetings - mean(d$log_meetings); d$log_enroll_c <- d$log_enroll - mean(d$log_enroll)
glmm <- glmer(as.formula(paste("adopted_2026 ~", paste(kept, collapse = " + "),
                               "+ log_meetings_c + log_enroll_c + (1 | state)")),
              binomial, data = d, control = glmerControl(optimizer = "bobyqa"))
state_sd <- attr(VarCorr(glmm)$state, "stddev")
cmp <- data.frame(signal = kept,
                  or_glm = exp(coef(glm_all)[kept]),
                  or_glm_drop_cycle = exp(coef(glm_drop)[kept]),
                  or_glmm_state = exp(fixef(glmm)[kept]))

# --- 6. Lasso cross-check (all signals together)
X <- as.matrix(d[c(signals, "log_meetings", "log_enroll")])
set.seed(11); cvl <- cv.glmnet(X, d$adopted_2026, family = "binomial", nfolds = 10)
lasso <- coef(cvl, s = "lambda.1se")[signals, 1]

write.csv(rank, "output/signal_ranking.csv", row.names = FALSE)
write.csv(cmp, "output/signal_glmm_compare.csv", row.names = FALSE)
cat(sprintf("Adoption rate %.3f | cycle state %.3f vs others %.3f\n", mean(d$adopted_2026),
    mean(d$adopted_2026[d$cycle_state == 1]), mean(d$adopted_2026[d$cycle_state == 0])))
cat(sprintf("Max |phi| = %.2f (%s / %s); dropped at 0.7: %s\n", max_phi,
    rownames(up)[pair[1, 1]], colnames(up)[pair[1, 2]],
    ifelse(length(dropped_07), paste(dropped_07, collapse = ","), "none")))
print(transform(rank[, c("signal", "n_with", "rate_with", "rate_without", "or", "lo", "hi", "q_bh", "lr_p", "decision")],
                rate_with = round(rate_with, 3), rate_without = round(rate_without, 3),
                or = round(or, 2), lo = round(lo, 2), hi = round(hi, 2), q_bh = signif(q_bh, 2), lr_p = signif(lr_p, 2)),
      row.names = FALSE)
print(round(aucs, 3))
cat(sprintf("State random-intercept SD: %.2f\n", state_sd)); print(cmp, digits = 3)
cat("Lasso (lambda.1se) non-zero:", paste(names(lasso)[lasso != 0], collapse = ", "), "\n")
