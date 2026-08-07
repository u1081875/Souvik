# Placebo-controlled exposure summary (ACT16852 + DRI19220)
# One grouped summarise instead of one pipeline per treatment arm.

library(dplyr)

# ---------------------------------------------------------------
# 1. All three arms in a single grouped summary
# ---------------------------------------------------------------
# ACT16852 / Placebo, ACT16852 / SAR442970, DRI19220 / Blinded
exp_summary <- ades %>%
  filter(
    PL01FL == "Y",
    (STUDYID == "ACT16852" & AACTARM %in% c("Placebo", "SAR442970")) |
      (STUDYID == "DRI19220" & AACTARM == "Blinded")
  ) %>%
  mutate(
    exp_yrs = AP01DURY,
    exp_mon = AP01DURY * 12
  ) %>%
  group_by(STUDYID, AACTARM) %>%
  summarise(
    n_sub         = n(),
    cum_pt_yrs    = round(sum(exp_yrs, na.rm = TRUE), 2),
    med_exp_month = round(median(exp_mon, na.rm = TRUE), 2),
    .groups = "drop"
  )

exp_summary

# ---------------------------------------------------------------
# 2. Optional: pull out a single arm when needed
# ---------------------------------------------------------------
exp_summary %>% filter(STUDYID == "ACT16852", AACTARM == "Placebo")

# ---------------------------------------------------------------
# 3. Optional: add an overall (pooled) row
# ---------------------------------------------------------------
exp_summary_tot <- ades %>%
  filter(
    PL01FL == "Y",
    (STUDYID == "ACT16852" & AACTARM %in% c("Placebo", "SAR442970")) |
      (STUDYID == "DRI19220" & AACTARM == "Blinded")
  ) %>%
  mutate(exp_yrs = AP01DURY, exp_mon = AP01DURY * 12) %>%
  group_by(STUDYID, AACTARM) %>%
  summarise(
    n_sub         = n(),
    cum_pt_yrs    = round(sum(exp_yrs, na.rm = TRUE), 2),
    med_exp_month = round(median(exp_mon, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  bind_rows(
    ades %>%
      filter(
        PL01FL == "Y",
        (STUDYID == "ACT16852" & AACTARM %in% c("Placebo", "SAR442970")) |
          (STUDYID == "DRI19220" & AACTARM == "Blinded")
      ) %>%
      mutate(exp_yrs = AP01DURY, exp_mon = AP01DURY * 12) %>%
      summarise(
        STUDYID       = "All",
        AACTARM       = "All arms",
        n_sub         = n(),
        cum_pt_yrs    = round(sum(exp_yrs, na.rm = TRUE), 2),
        med_exp_month = round(median(exp_mon, na.rm = TRUE), 2)
      )
  )

exp_summary_tot
