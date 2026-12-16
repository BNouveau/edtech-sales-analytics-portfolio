# 04_contacts_audit.R
# Two key contacts per division (most frequent + most recent, ties kept),
# plus an audit of how far the CRM customer-status field can be trusted.
suppressPackageStartupMessages(library(dplyr))
ct <- read.csv("data/crm_contacts.csv"); ct$notes_last_contacted <- as.Date(ct$notes_last_contacted)
ac <- read.csv("data/crm_accounts.csv")
asof <- as.Date("2026-12-01")

picks <- ct %>% group_by(division, region) %>%
  mutate(top_frequency = num_contacted_notes == max(num_contacted_notes),
         top_recency = notes_last_contacted == max(notes_last_contacted)) %>%
  filter(top_frequency | top_recency) %>%
  mutate(reason = case_when(top_frequency & top_recency ~ "Most frequent and most recent",
                            top_frequency ~ "Most frequent", TRUE ~ "Most recent"),
         days_since = as.numeric(asof - notes_last_contacted)) %>%
  ungroup() %>% arrange(division, desc(top_frequency))
write.csv(picks, "output/key_contacts.csv", row.names = FALSE)

per_div <- picks %>% count(division, name = "contacts_listed")
cat("Contacts listed per division:\n"); print(table(per_div$contacts_listed))
freq_only <- picks %>% filter(top_frequency) %>% group_by(division) %>% summarise(d = min(days_since))
cat(sprintf("Divisions whose most-frequent contact was last reached 180+ days ago: %d of %d\n",
    sum(freq_only$d >= 180), nrow(freq_only)))

audit <- ac %>% group_by(region) %>%
  summarise(divisions = n(), verified_customers = sum(verified_customer),
            flagged_in_crm = sum(current_customer_field == 1 & verified_customer == 1),
            recall = flagged_in_crm / verified_customers, .groups = "drop")
write.csv(audit %>% mutate(recall = round(recall, 3)), "output/crm_audit.csv", row.names = FALSE)
print(audit)
