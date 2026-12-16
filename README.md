# 6-12 edtech sales analytics portfolio: synthetic rebuild

Four statistical models built for the sales team at a 6-12 math curriculum company, rebuilt end to end on synthetic data.
No real customer, CRM, usage or board-record data is included. All names are invented codes.

## Run

From this folder (R 4.x with lme4, glmnet, pROC, dplyr):

    Rscript R/00_simulate.R        # writes data/ (seed 2026)
    Rscript R/01_usage_health.R    # division usage health score + momentum flag
    Rscript R/02_signal_model.R    # HQIM adoption signal ranking and pruning
    Rscript R/03_icp_fit.R         # ideal customer profile points and holdout check
    Rscript R/04_contacts_audit.R  # dual-criterion contact ranking + CRM field audit

Results land in output/.

## Files

- data/districts.csv: 1,000 districts, 20 fictional states, signals, attributes, 2026 adoption outcome
- data/teacher_weekly_tasks.csv, data/class_teachers.csv: 1,940 teachers in 30 divisions, 16 weeks
- data/crm_contacts.csv, data/crm_accounts.csv: 94 CRM divisions across six regions
- output/: division_health, signal_ranking, signal_glmm_compare, icp_points, icp_quintiles, key_contacts, crm_audit
