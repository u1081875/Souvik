# Placebo-controlled exposure summary (ACT16852 + DRI19220)
# One grouped summarise replaces the three per-arm pipelines.
#   ACT16852 / Placebo, ACT16852 / SAR442970, DRI19220 / Blinded

library(dplyr)

# ---------------------------------------------------------------
# 1. All three arms in a single grouped summary
# ---------------------------------------------------------------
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

# ---------------------------------------------------------------
# 2. Display copy - exactly 2 decimal places
# ---------------------------------------------------------------
# round() already rounds to 2 dp; formatC() keeps the trailing zeros
# visible (1234.5 -> "1234.50"). Columns become character, so keep
# exp_summary itself for any further arithmetic.
exp_summary_disp <- exp_summary %>%
  mutate(across(c(cum_pt_yrs, med_exp_month),
                ~ formatC(.x, format = "f", digits = 2)))

exp_summary_disp

# ---------------------------------------------------------------
# 3. Optional: pull out a single arm
# ---------------------------------------------------------------
exp_summary_disp %>% filter(STUDYID == "ACT16852", AACTARM == "Placebo")
exp_summary_disp %>% filter(STUDYID == "ACT16852", AACTARM == "SAR442970")
exp_summary_disp %>% filter(STUDYID == "DRI19220", AACTARM == "Blinded")

# ---------------------------------------------------------------
# 4. Optional: append a pooled "All arms" row, then format
# ---------------------------------------------------------------
plc_pool <- ades %>%
  filter(
    PL01FL == "Y",
    (STUDYID == "ACT16852" & AACTARM %in% c("Placebo", "SAR442970")) |
      (STUDYID == "DRI19220" & AACTARM == "Blinded")
  ) %>%
  mutate(
    exp_yrs = AP01DURY,
    exp_mon = AP01DURY * 12
  )

exp_summary_tot <- plc_pool %>%
  group_by(STUDYID, AACTARM) %>%
  summarise(
    n_sub         = n(),
    cum_pt_yrs    = round(sum(exp_yrs, na.rm = TRUE), 2),
    med_exp_month = round(median(exp_mon, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  bind_rows(
    plc_pool %>%
      summarise(
        STUDYID       = "All",
        AACTARM       = "All arms",
        n_sub         = n(),
        cum_pt_yrs    = round(sum(exp_yrs, na.rm = TRUE), 2),
        med_exp_month = round(median(exp_mon, na.rm = TRUE), 2)
      )
  ) %>%
  mutate(across(c(cum_pt_yrs, med_exp_month),
                ~ formatC(.x, format = "f", digits = 2)))

exp_summary_tot
