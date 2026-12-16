# 01_usage_health.R
# Division usage health score: per-teacher RAG with an 8-week momentum flag.
suppressPackageStartupMessages(library(dplyr))
dir.create("output", showWarnings = FALSE)

act <- read.csv("data/teacher_weekly_tasks.csv")
cls <- read.csv("data/class_teachers.csv")
HOLIDAY <- 12; LAST <- 16

# --- 1. Co-teacher rule: on a class with >1 teacher, keep only the top task creator
totals <- act %>% group_by(teacher_id) %>% summarise(total = sum(tasks), .groups = "drop")
keep <- cls %>% left_join(totals, by = "teacher_id") %>%
  group_by(class_id) %>% slice_max(total, n = 1, with_ties = FALSE) %>% pull(teacher_id)

# --- 2. Active teacher: active students AND >= 1 task since Sep 1 (week 1)
teacher <- act %>% group_by(division, teacher_id, role, has_active_students) %>%
  summarise(total = sum(tasks),
            recent_rate = mean(tasks[week > LAST - 4]),      # last 4 school weeks
            .groups = "drop") %>%
  mutate(counted = teacher_id %in% keep,
         active = has_active_students == 1 & total > 0)

# --- 3. Teacher on track = averaging >= 2 tasks/week over the last 4 weeks
teacher <- teacher %>% mutate(on_track = recent_rate >= 2)

# --- 4. Momentum: slope of per-teacher mean weekly tasks over last 8 weeks
#        log1p scale, holiday-week dummy so Thanksgiving is not read as decline
active_ids <- teacher %>% filter(active, counted) %>% pull(teacher_id)
weekly <- act %>% filter(teacher_id %in% active_ids, week > LAST - 8) %>%
  group_by(division, week) %>% summarise(per_teacher = mean(tasks), .groups = "drop")
mom <- weekly %>% group_by(division) %>% group_modify(function(g, ...) {
  m <- lm(log1p(per_teacher) ~ week + I(week == HOLIDAY), data = g)
  b <- coef(summary(m))["week", ]
  data.frame(momentum_pct = 100 * (exp(b["Estimate"]) - 1), momentum_p = b["Pr(>|t|)"])
}) %>% ungroup()

# --- 5. Roll up: division color = share of counted active teachers on track
div <- teacher %>% filter(active, counted) %>% group_by(division) %>%
  summarise(active_teachers = n(), share_on_track = mean(on_track),
            mean_rate = mean(recent_rate), .groups = "drop") %>%
  left_join(mom, by = "division") %>%
  mutate(color = case_when(share_on_track >= 0.50 ~ "Green",
                           share_on_track >= 0.30 ~ "Yellow", TRUE ~ "Red"),
         flag = case_when(momentum_pct >= 3 & momentum_p < 0.10 ~ "Rising",
                          momentum_pct <= -3 & momentum_p < 0.10 ~ "Falling",
                          TRUE ~ "Steady"))

# --- 6. Why per-teacher and why de-dup: compare with the naive roll-up
naive <- act %>% filter(week > LAST - 4) %>% group_by(division) %>%
  summarise(naive_rate = sum(tasks) / 4 / n_distinct(teacher_id), .groups = "drop")
div <- div %>% left_join(naive, by = "division") %>%
  mutate(naive_color = case_when(naive_rate >= 2 ~ "Green", naive_rate >= 1.4 ~ "Yellow", TRUE ~ "Red"))
nodedup <- teacher %>% filter(active) %>% group_by(division) %>%
  summarise(share_nodedup = mean(on_track), .groups = "drop")
div <- div %>% left_join(nodedup, by = "division")

write.csv(div %>% mutate(across(where(is.numeric), ~ round(.x, 3))),
          "output/division_health.csv", row.names = FALSE)

co <- teacher %>% filter(role == "co")
cat(sprintf("Teachers: %d | co-teachers: %d (%.0f%% assigned nothing in 16 weeks)\n",
    nrow(teacher), nrow(co), 100 * mean(co$total == 0)))
cat(sprintf("Active counted teachers: %d\n", sum(teacher$active & teacher$counted)))
print(table(div$color, div$flag))
cat(sprintf("Median share on track: dedup %.2f vs no dedup %.2f\n",
    median(div$share_on_track), median(div$share_nodedup)))
cat(sprintf("Divisions whose color differs under naive total/headcount roll-up: %d of 30\n",
    sum(div$color != div$naive_color)))
