# ---------------------------------------------------------------
# For a single subject: pull the key date variables and list them
# in ascending chronological order
# ---------------------------------------------------------------
# Note on the variable list:
#   - EOTSTT is a STATUS (e.g. "ONGOING"), not a date. It cannot be placed in a
#     date sequence, so it is carried as a context column instead of sorted.
#   - RFSTDTC / RFENDTC are ISO-8601 CHARACTER dates ("2023-04-17"), while
#     RFSTDT, TRTSTDT, ... are NUMERIC SAS dates. Both must be converted to a
#     common Date type before sorting, or the order will be meaningless.
# ---------------------------------------------------------------

library(dplyr)
library(tidyr)
library(haven)

# ---------------------------------------------------------------
# 1. Load data and pick the subject
# ---------------------------------------------------------------
addc <- read_sas("path/to/addc.sas7bdat")

subj <- "XXX-001-0001"   # <- set to the USUBJID you want

# ---------------------------------------------------------------
# 2. Define the variables
# ---------------------------------------------------------------
num_dates  <- c("RFICDT", "RANDDT", "RFSTDT", "TRTSTDT", "TRTEDT",
                "EOSDT", "PRFSTDT", "PRFENDT", "RFPENDT")
char_dates <- c("RFSTDTC", "RFENDTC")          # ISO-8601 character
status_var <- c("EOTSTT")                      # not a date - context only

# Convert anything to Date: handles numeric SAS dates (days since 1960-01-01),
# already-Date columns from haven, and ISO-8601 character strings.
# Partial dates ("2023-04", "2023") parse as NA rather than silently
# defaulting to the 1st of the month - imputation is a spec decision.
to_date <- function(x) {
  if (inherits(x, "Date"))    return(x)
  if (inherits(x, "POSIXct")) return(as.Date(x))
  if (is.numeric(x))          return(as.Date(x, origin = "1960-01-01"))
  as.Date(as.character(x), format = "%Y-%m-%d")
}

# ---------------------------------------------------------------
# 3. Subset the subject, keeping only variables that exist in the data
# ---------------------------------------------------------------
one <- addc %>%
  filter(USUBJID == subj) %>%
  select(any_of(c("USUBJID", num_dates, char_dates, status_var)))

if (nrow(one) == 0) stop("No records found for USUBJID = ", subj)
if (nrow(one) > 1) {
  # ADDC can be one-record-per-disposition-event; collapse to the first
  # non-missing value per variable so the sequence is one row per subject.
  one <- one %>%
    group_by(USUBJID) %>%
    summarise(across(everything(), ~ first(na.omit(.x))), .groups = "drop")
}

# ---------------------------------------------------------------
# 4. Transpose to long format and sort ascending
# ---------------------------------------------------------------
date_seq <- one %>%
  mutate(across(any_of(c(num_dates, char_dates)), to_date)) %>%
  select(USUBJID, any_of(c(num_dates, char_dates))) %>%
  pivot_longer(
    cols      = -USUBJID,
    names_to  = "Variable",
    values_to = "Date",
    values_drop_na = FALSE          # keep missing dates so gaps are visible
  ) %>%
  arrange(Date, Variable) %>%       # NA sorts last in arrange()
  mutate(Seq = row_number(), .before = Variable)

print(as.data.frame(date_seq), row.names = FALSE)

# Status carried alongside, for context
one$EOTSTT

# ---------------------------------------------------------------
# 5. Same thing, but wide - columns reordered by their date value
# ---------------------------------------------------------------
# Useful if you want a one-row listing rather than a transposed one.
wide_sorted <- one %>%
  mutate(across(any_of(c(num_dates, char_dates)), to_date))

d <- wide_sorted %>% select(any_of(c(num_dates, char_dates)))
ord <- order(sapply(d, function(x) as.numeric(x[1])), na.last = TRUE)

wide_sorted %>%
  select(USUBJID, all_of(names(d)[ord]), any_of(status_var))

# ---------------------------------------------------------------
# 6. Optional QC: flag out-of-sequence dates
# ---------------------------------------------------------------
# The expected clinical order is informed consent -> randomization ->
# first dose -> last dose -> end of study. Deviations are worth listing.
expected <- c("RFICDT", "RANDDT", "RFSTDT", "TRTSTDT", "TRTEDT", "EOSDT")

# Compare each date's actual position against the highest expected position
# already seen - a running max, so an inversion against ANY earlier variable is
# caught, not just against the immediately preceding one.
date_seq %>%
  filter(Variable %in% expected, !is.na(Date)) %>%
  mutate(Expected = match(Variable, expected)) %>%
  arrange(Date) %>%
  mutate(PriorMax   = cummax(lag(Expected, default = 0L)),
         OutOfOrder = Expected < PriorMax)

# ---------------------------------------------------------------
# 7. Run for every subject instead of one
# ---------------------------------------------------------------
# all_seq <- addc %>%
#   mutate(across(any_of(c(num_dates, char_dates)), to_date)) %>%
#   select(USUBJID, any_of(c(num_dates, char_dates))) %>%
#   pivot_longer(-USUBJID, names_to = "Variable", values_to = "Date") %>%
#   arrange(USUBJID, Date, Variable)
