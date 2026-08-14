# ---------------------------------------------------------------
# Find subjects in ADDC with EOSSTT = "Completed" but EOTSTT = "Ongoing"
# i.e. flagged as having completed the study while treatment is still ongoing
# ---------------------------------------------------------------

library(dplyr)
library(haven)   # read_sas() / read_xpt()

# ---------------------------------------------------------------
# 1. Load ADDC
# ---------------------------------------------------------------
# Pick whichever matches your source:
addc <- read_sas("path/to/addc.sas7bdat")
# addc <- read_xpt("path/to/addc.xpt")
# addc <- read.csv("path/to/addc.csv", stringsAsFactors = FALSE)

# Quick look at how the status variables are populated before filtering.
# Values are often uppercase in the raw data ("COMPLETED", "ONGOING"),
# so never hard-code the mixed-case spelling without checking.
table(addc$EOSSTT, useNA = "ifany")
table(addc$EOTSTT, useNA = "ifany")

# Helper: trim whitespace and upper-case so the comparison is robust
norm <- function(x) toupper(trimws(as.character(x)))

# ---------------------------------------------------------------
# 2a. Wide layout - EOSSTT and EOTSTT are both columns on the same record
# ---------------------------------------------------------------
mismatch <- addc %>%
  filter(norm(EOSSTT) == "COMPLETED",
         norm(EOTSTT) == "ONGOING") %>%
  select(any_of(c("STUDYID", "USUBJID", "SUBJID", "SITEID", "TRT01A", "TRT01P",
                  "EOSSTT", "EOTSTT", "EOSDT", "EOTDT",
                  "DCSREAS", "DCTREAS", "RANDFL", "SAFFL"))) %>%
  arrange(USUBJID)

nrow(mismatch)
print(mismatch, n = Inf)

# Just the subject list
mismatch$USUBJID

# ---------------------------------------------------------------
# 2b. Long / stacked layout - one record per disposition event
# ---------------------------------------------------------------
# If ADDC is stacked (EOSSTT on the study-disposition record and EOTSTT on the
# treatment-disposition record, e.g. keyed by PARAMCD/DCCAT/DSCAT), collapse to
# one row per subject first, then apply the same filter.
#
# Adjust the key variable (PARAMCD below) and its values to your spec.
mismatch_long <- addc %>%
  group_by(STUDYID, USUBJID) %>%
  summarise(
    EOSSTT = first(na.omit(AVALC[norm(PARAMCD) == "EOSSTT"])),
    EOTSTT = first(na.omit(AVALC[norm(PARAMCD) == "EOTSTT"])),
    .groups = "drop"
  ) %>%
  filter(norm(EOSSTT) == "COMPLETED",
         norm(EOTSTT) == "ONGOING") %>%
  arrange(USUBJID)

print(mismatch_long, n = Inf)

# ---------------------------------------------------------------
# 3. Cross-tab of all EOSSTT x EOTSTT combinations
# ---------------------------------------------------------------
# Useful for the listing/QC write-up: shows the target cell in context of
# every other combination, including other implausible pairs.
with(addc, table(EOSSTT = norm(EOSSTT), EOTSTT = norm(EOTSTT), useNA = "ifany"))

# ---------------------------------------------------------------
# 4. Export the findings
# ---------------------------------------------------------------
write.csv(mismatch, "addc_eosstt_completed_eotstt_ongoing.csv", row.names = FALSE)

# ---------------------------------------------------------------
# Base R equivalent (no dplyr), for the wide layout
# ---------------------------------------------------------------
# idx <- toupper(trimws(addc$EOSSTT)) == "COMPLETED" &
#        toupper(trimws(addc$EOTSTT)) == "ONGOING"
# idx[is.na(idx)] <- FALSE
# addc[idx, c("USUBJID", "EOSSTT", "EOTSTT")]
