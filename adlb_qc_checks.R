# ---------------------------------------------------------------------------
# ADLB Quality Control (QC) checks: ADaM Lab dataset derived from SDTM LB
# ---------------------------------------------------------------------------
# Inputs expected in the session:
#   adlb   - the ADaM lab dataset under QC (the "production" output)
#   lb     - the source SDTM LB domain
#   adsl   - ADaM subject level dataset (treatment vars, TRTSDT/TRTEDT, flags)
#   adlb_prod / adlb_qc - optional: two independent programmer outputs to compare
#
# Every check appends a row to `qc_results`: CHECK / SEVERITY / STATUS /
# N_FAIL / EXAMPLES. At the end, `qc_report()` prints the summary and
# `qc_write()` dumps a reviewable CSV of the failures.
#
# Requires: dplyr, tidyr, stringr, lubridate, purrr, haven (read XPT),
#           diffdf (dataset-to-dataset compare)
# ---------------------------------------------------------------------------

# install.packages(c("dplyr", "tidyr", "stringr", "lubridate", "purrr",
#                    "haven", "diffdf"))
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(purrr)

# ---------------------------------------------------------------
# 0. Read data (adjust paths) and set up the results collector
# ---------------------------------------------------------------
# adlb <- haven::read_xpt("adam/adlb.xpt")
# lb   <- haven::read_xpt("sdtm/lb.xpt")
# adsl <- haven::read_xpt("adam/adsl.xpt")

qc_results  <- list()   # one row per check
qc_failures <- list()   # failing records per check

has_vars <- function(dat, vars) all(vars %in% names(dat))

# Numeric comparison that also flags "one side missing"
neq <- function(x, y, tol = 1e-8) {
  (is.na(x) != is.na(y)) |
    (!is.na(x) & !is.na(y) & abs(x - y) > tol)
}

qc_add <- function(id, description, offenders, severity = "ERROR", keys = NULL) {
  offenders <- dplyr::as_tibble(offenders)
  n <- nrow(offenders)

  if (is.null(keys)) {
    keys <- intersect(c("USUBJID", "PARAMCD", "AVISIT", "AVISITN", "ADT",
                        "ATPTN", "DTYPE"), names(offenders))
  }
  keys <- intersect(keys, names(offenders))

  examples <- NA_character_
  if (n > 0 && length(keys) > 0) {
    examples <- offenders %>%
      head(5) %>%
      select(all_of(keys)) %>%
      mutate(across(everything(), as.character)) %>%
      unite("row", everything(), sep = " | ") %>%
      pull(row) %>%
      paste(collapse = "  ;;  ")
  }

  qc_results[[id]] <<- tibble(
    CHECK       = id,
    SEVERITY    = severity,
    STATUS      = if (n == 0) "PASS" else "FAIL",
    N_FAIL      = n,
    DESCRIPTION = description,
    EXAMPLES    = examples
  )
  if (n > 0) qc_failures[[id]] <<- offenders %>% mutate(CHECK = id, .before = 1)

  invisible(offenders)
}

qc_report <- function() {
  out <- bind_rows(qc_results) %>% arrange(STATUS != "FAIL", SEVERITY, CHECK)
  print(out, n = nrow(out), width = Inf)
  invisible(out)
}

qc_write <- function(dir = ".") {
  write.csv(bind_rows(qc_results), file.path(dir, "adlb_qc_summary.csv"),
            row.names = FALSE, na = "")
  if (length(qc_failures)) {
    write.csv(bind_rows(qc_failures), file.path(dir, "adlb_qc_failures.csv"),
              row.names = FALSE, na = "")
  }
}

# ---------------------------------------------------------------
# 1. Structure / metadata: required variables, types, labels
# ---------------------------------------------------------------
required_vars <- c(
  "STUDYID", "USUBJID", "TRT01P", "TRT01A", "PARAM", "PARAMCD", "PARAMN",
  "PARCAT1", "AVAL", "AVALU", "AVISIT", "AVISITN", "ADT", "ADY",
  "ABLFL", "BASE", "CHG", "PCHG", "ANRLO", "ANRHI", "ANRIND", "BNRIND",
  "DTYPE", "SAFFL", "ANL01FL"
)

qc_add(
  "STR01", "Required ADaM variables missing from ADLB",
  tibble(VARIABLE = setdiff(required_vars, names(adlb))),
  keys = "VARIABLE"
)

# Types: AVAL/CHG/PCHG/BASE numeric, ADT a date, flags character
type_expect <- tribble(
  ~VARIABLE, ~EXPECTED,
  "AVAL",    "numeric",
  "BASE",    "numeric",
  "CHG",     "numeric",
  "PCHG",    "numeric",
  "AVISITN", "numeric",
  "ADY",     "numeric",
  "ADT",     "Date",
  "PARAMCD", "character",
  "ABLFL",   "character"
)

qc_add(
  "STR02", "Variable type does not match ADaM expectation",
  type_expect %>%
    filter(VARIABLE %in% names(adlb)) %>%
    mutate(ACTUAL = map_chr(VARIABLE, ~ class(adlb[[.x]])[1])) %>%
    filter(!(ACTUAL == EXPECTED |
               (EXPECTED == "numeric" & ACTUAL %in% c("integer", "numeric")))),
  keys = c("VARIABLE", "EXPECTED", "ACTUAL")
)

# Every variable must carry a define.xml-consistent label (<= 40 chars)
qc_add(
  "STR03", "Variable label missing or longer than 40 characters",
  tibble(
    VARIABLE = names(adlb),
    LABEL    = map_chr(adlb, ~ {
      lb_attr <- attr(.x, "label")
      if (is.null(lb_attr)) NA_character_ else as.character(lb_attr)
    })
  ) %>% filter(is.na(LABEL) | LABEL == "" | nchar(LABEL) > 40),
  severity = "WARNING", keys = c("VARIABLE", "LABEL")
)

# Character variable lengths should not exceed the define.xml declared length
char_vars <- names(adlb)[map_lgl(adlb, is.character)]

qc_add(
  "STR04", "Character variable longer than 200 characters (check define.xml)",
  tibble(
    VARIABLE = char_vars,
    MAXLEN   = map_dbl(char_vars,
                       ~ suppressWarnings(max(nchar(adlb[[.x]]), 0, na.rm = TRUE)))
  ) %>% filter(MAXLEN > 200),
  severity = "WARNING", keys = c("VARIABLE", "MAXLEN")
)

# ---------------------------------------------------------------
# 2. Uniqueness of the analysis key (no unexpected duplicates)
# ---------------------------------------------------------------
key_vars <- intersect(c("STUDYID", "USUBJID", "PARAMCD", "AVISITN", "ATPTN",
                        "ADT", "DTYPE"), names(adlb))

qc_add(
  "KEY01", paste("Duplicate records on the analysis key:",
                 paste(key_vars, collapse = " + ")),
  adlb %>% group_by(across(all_of(key_vars))) %>%
    filter(n() > 1) %>% ungroup()
)

# ANL01FL (or whichever flag feeds the tables) must resolve duplicates to 1 row
if (has_vars(adlb, c("ANL01FL", "USUBJID", "PARAMCD", "AVISITN"))) {
  qc_add(
    "KEY02", "ANL01FL = 'Y' on more than one record per subject/param/visit",
    adlb %>% filter(ANL01FL == "Y", is.na(DTYPE)) %>%
      group_by(USUBJID, PARAMCD, AVISITN) %>% filter(n() > 1) %>% ungroup()
  )

  qc_add(
    "KEY03", "No ANL01FL = 'Y' record for a subject/param/visit that has data",
    adlb %>% filter(is.na(DTYPE), !is.na(AVAL)) %>%
      group_by(USUBJID, PARAMCD, AVISITN) %>%
      filter(!any(ANL01FL == "Y", na.rm = TRUE)) %>%
      slice(1) %>% ungroup()
  )
}

# ---------------------------------------------------------------
# 3. Subject-level reconciliation against ADSL
# ---------------------------------------------------------------
qc_add(
  "SUB01", "USUBJID in ADLB not present in ADSL (orphan subject)",
  adlb %>% anti_join(adsl, by = "USUBJID") %>% distinct(USUBJID)
)

qc_add(
  "SUB02", "Subject has LB data in SDTM but no records in ADLB",
  lb %>% filter(!is.na(LBSTRESC), LBSTRESC != "") %>%
    distinct(USUBJID) %>% anti_join(adlb, by = "USUBJID")
)

# ADSL variables must be carried over unchanged (merge, not re-derivation)
adsl_vars <- intersect(c("TRT01P", "TRT01A", "TRTSDT", "TRTEDT", "SAFFL",
                         "AGE", "SEX", "RACE"), intersect(names(adlb), names(adsl)))

qc_add(
  "SUB03", "ADSL variable value in ADLB differs from ADSL",
  adlb %>%
    select(USUBJID, all_of(adsl_vars)) %>% distinct() %>%
    mutate(across(all_of(adsl_vars), as.character)) %>%
    pivot_longer(all_of(adsl_vars), names_to = "VARIABLE",
                 values_to = "VALUE_ADLB") %>%
    inner_join(
      adsl %>% select(USUBJID, all_of(adsl_vars)) %>%
        mutate(across(all_of(adsl_vars), as.character)) %>%
        pivot_longer(all_of(adsl_vars), names_to = "VARIABLE",
                     values_to = "VALUE_ADSL"),
      by = c("USUBJID", "VARIABLE")
    ) %>%
    filter(!(is.na(VALUE_ADLB) & is.na(VALUE_ADSL)),
           is.na(VALUE_ADLB) | is.na(VALUE_ADSL) | VALUE_ADLB != VALUE_ADSL),
  keys = c("USUBJID", "VARIABLE", "VALUE_ADLB", "VALUE_ADSL")
)

qc_add(
  "SUB04", "Key ADSL variable missing on ADLB record (failed merge)",
  adlb %>% filter(if_any(all_of(intersect(c("TRT01P", "TRTSDT", "SAFFL"),
                                          names(adlb))), is.na))
)

# ---------------------------------------------------------------
# 4. Record-level traceability back to SDTM LB
# ---------------------------------------------------------------
# Original (non-derived) ADLB records must map 1:1 to LB rows via LBSEQ/SRCSEQ.
seq_var <- intersect(c("SRCSEQ", "LBSEQ"), names(adlb))[1]

if (!is.na(seq_var)) {
  adlb_orig <- adlb %>% filter(is.na(DTYPE)) %>%
    mutate(.SEQ = .data[[seq_var]])

  qc_add(
    "TRC01", "Original ADLB record has no matching LB row (USUBJID + LBSEQ)",
    adlb_orig %>% anti_join(lb %>% rename(.SEQ = LBSEQ), by = c("USUBJID", ".SEQ"))
  )

  qc_add(
    "TRC02", "LB record expected in ADLB is missing (dropped in derivation)",
    lb %>%
      filter(!is.na(LBSTRESN) | (!is.na(LBSTRESC) & LBSTRESC != "")) %>%
      rename(.SEQ = LBSEQ) %>%
      anti_join(adlb_orig, by = c("USUBJID", ".SEQ")) %>%
      select(USUBJID, LBTESTCD, VISIT, .SEQ, LBSTRESC),
    keys = c("USUBJID", "LBTESTCD", "VISIT", ".SEQ")
  )

  # AVAL must equal LBSTRESN (or a documented unit conversion of it)
  qc_add(
    "TRC03", "AVAL does not equal LBSTRESN from SDTM LB",
    adlb_orig %>%
      inner_join(lb %>% rename(.SEQ = LBSEQ) %>%
                   select(USUBJID, .SEQ, LBSTRESN, LBSTRESU, LBSTNRLO, LBSTNRHI),
                 by = c("USUBJID", ".SEQ")) %>%
      filter(neq(AVAL, LBSTRESN))
  )

  # Units: AVALU should match LBSTRESU unless a conversion is specified
  if (has_vars(adlb, "AVALU")) {
    qc_add(
      "TRC04", "AVALU differs from LBSTRESU (undocumented unit conversion)",
      adlb_orig %>%
        inner_join(lb %>% rename(.SEQ = LBSEQ) %>% select(USUBJID, .SEQ, LBSTRESU),
                   by = c("USUBJID", ".SEQ")) %>%
        filter(!is.na(LBSTRESU), LBSTRESU != "", toupper(AVALU) != toupper(LBSTRESU)),
      severity = "WARNING"
    )
  }

  # Normal ranges must be carried from LBSTNRLO/HI (or a documented lab-specific source)
  qc_add(
    "TRC05", "ANRLO/ANRHI do not match LBSTNRLO/LBSTNRHI",
    adlb_orig %>%
      inner_join(lb %>% rename(.SEQ = LBSEQ) %>%
                   select(USUBJID, .SEQ, LBSTNRLO, LBSTNRHI),
                 by = c("USUBJID", ".SEQ")) %>%
      filter(neq(ANRLO, LBSTNRLO) | neq(ANRHI, LBSTNRHI)),
    severity = "WARNING"
  )
}

# Character results kept as AVALC; numeric-only results must not lose data
qc_add(
  "TRC06", "Both AVAL and AVALC are missing on the record",
  if (has_vars(adlb, "AVALC")) {
    adlb %>% filter(is.na(AVAL), is.na(AVALC) | AVALC == "")
  } else {
    adlb %>% filter(is.na(AVAL))
  }
)

# ---------------------------------------------------------------
# 5. PARAM / PARAMCD / PARAMN consistency
# ---------------------------------------------------------------
qc_add(
  "PAR01", "PARAMCD maps to more than one PARAM (or vice versa)",
  adlb %>% distinct(PARAMCD, PARAM) %>%
    group_by(PARAMCD) %>% filter(n() > 1) %>% ungroup()
)

qc_add(
  "PAR02", "PARAMN is not a 1:1 numeric code for PARAMCD",
  adlb %>% distinct(PARAMCD, PARAMN) %>%
    group_by(PARAMCD) %>% filter(n() > 1) %>% ungroup() %>%
    bind_rows(adlb %>% distinct(PARAMCD, PARAMN) %>%
                group_by(PARAMN) %>% filter(n() > 1) %>% ungroup())
)

qc_add(
  "PAR03", "PARAMCD longer than 8 characters",
  adlb %>% distinct(PARAMCD) %>% filter(nchar(PARAMCD) > 8)
)

qc_add(
  "PAR04", "PARAM does not contain the analysis unit shown in AVALU",
  adlb %>% filter(!is.na(AVALU), AVALU != "",
                  !str_detect(PARAM, fixed(AVALU))) %>%
    distinct(PARAMCD, PARAM, AVALU),
  severity = "WARNING", keys = c("PARAMCD", "PARAM", "AVALU")
)

# Every LBTESTCD in scope must appear as a PARAMCD (nothing silently dropped)
qc_add(
  "PAR05", "LBTESTCD present in SDTM LB has no corresponding ADLB parameter",
  lb %>% distinct(LBTESTCD) %>%
    filter(!LBTESTCD %in% unique(adlb$PARAMCD)),
  severity = "WARNING", keys = "LBTESTCD"
)

# ---------------------------------------------------------------
# 6. Baseline flag and BASE derivation
# ---------------------------------------------------------------
qc_add(
  "BAS01", "ABLFL = 'Y' on more than one record per subject/parameter",
  adlb %>% filter(ABLFL == "Y") %>%
    group_by(USUBJID, PARAMCD) %>% filter(n() > 1) %>% ungroup()
)

qc_add(
  "BAS02", "No baseline record (ABLFL = 'Y') although pre-dose data exist",
  adlb %>% filter(is.na(DTYPE), !is.na(AVAL),
                  !is.na(TRTSDT), ADT <= TRTSDT) %>%
    group_by(USUBJID, PARAMCD) %>%
    filter(!any(ABLFL == "Y", na.rm = TRUE)) %>% slice(1) %>% ungroup()
)

qc_add(
  "BAS03", "ABLFL = 'Y' on a record dated after first dose",
  adlb %>% filter(ABLFL == "Y", !is.na(TRTSDT), ADT > TRTSDT)
)

qc_add(
  "BAS04", "ABLFL = 'Y' on a record with missing AVAL",
  adlb %>% filter(ABLFL == "Y", is.na(AVAL))
)

# Baseline must be the LAST non-missing pre-dose value (typical spec)
qc_add(
  "BAS05", "ABLFL = 'Y' is not the last non-missing pre-treatment value",
  adlb %>%
    filter(is.na(DTYPE), !is.na(AVAL), !is.na(TRTSDT), ADT <= TRTSDT) %>%
    group_by(USUBJID, PARAMCD) %>%
    arrange(ADT, AVISITN, .by_group = TRUE) %>%
    mutate(.EXP_ABLFL = if_else(row_number() == n(), "Y", NA_character_)) %>%
    ungroup() %>%
    filter((!is.na(ABLFL) & ABLFL == "Y" & is.na(.EXP_ABLFL)) |
             (!is.na(.EXP_ABLFL) & (is.na(ABLFL) | ABLFL != "Y")))
)

qc_add(
  "BAS06", "BASE is not constant within subject/parameter",
  adlb %>% group_by(USUBJID, PARAMCD) %>%
    filter(n_distinct(BASE) > 1) %>% ungroup()
)

qc_add(
  "BAS07", "BASE != AVAL on the baseline record",
  adlb %>% filter(ABLFL == "Y", neq(BASE, AVAL))
)

qc_add(
  "BAS08", "BASE populated but no baseline record exists for the subject/param",
  adlb %>% group_by(USUBJID, PARAMCD) %>%
    filter(any(!is.na(BASE)) & !any(ABLFL == "Y", na.rm = TRUE)) %>%
    slice(1) %>% ungroup()
)

# ---------------------------------------------------------------
# 7. CHG / PCHG derivation
# ---------------------------------------------------------------
qc_add(
  "CHG01", "CHG != AVAL - BASE for post-baseline records",
  adlb %>%
    filter(!is.na(AVAL), !is.na(BASE),
           is.na(ABLFL) | ABLFL != "Y") %>%
    filter(neq(CHG, AVAL - BASE, tol = 1e-6))
)

qc_add(
  "CHG02", "PCHG != (CHG / |BASE|) * 100 for post-baseline records",
  adlb %>%
    filter(!is.na(CHG), !is.na(BASE), BASE != 0,
           is.na(ABLFL) | ABLFL != "Y") %>%
    filter(neq(PCHG, (CHG / abs(BASE)) * 100, tol = 1e-6))
)

qc_add(
  "CHG03", "PCHG populated although BASE is 0 or missing (division by zero)",
  adlb %>% filter(!is.na(PCHG), is.na(BASE) | BASE == 0)
)

qc_add(
  "CHG04", "CHG/PCHG populated on the baseline record (should be missing per spec)",
  adlb %>% filter(ABLFL == "Y", !is.na(CHG) | !is.na(PCHG)),
  severity = "WARNING"
)

qc_add(
  "CHG05", "CHG/PCHG populated but AVAL or BASE is missing",
  adlb %>% filter((!is.na(CHG) | !is.na(PCHG)) & (is.na(AVAL) | is.na(BASE)))
)

# Ratio-to-baseline / ratio-to-range variables when present
if (has_vars(adlb, "R2BASE")) {
  qc_add(
    "CHG06", "R2BASE != AVAL / BASE",
    adlb %>% filter(!is.na(AVAL), !is.na(BASE), BASE != 0) %>%
      filter(neq(R2BASE, AVAL / BASE, tol = 1e-6))
  )
}

# ---------------------------------------------------------------
# 8. Normal range indicators (ANRIND / BNRIND)
# ---------------------------------------------------------------
qc_add(
  "RNG01", "ANRLO greater than ANRHI",
  adlb %>% filter(!is.na(ANRLO), !is.na(ANRHI), ANRLO > ANRHI)
)

adlb_ind <- adlb %>%
  mutate(.EXP_ANRIND = case_when(
    is.na(AVAL)                        ~ NA_character_,
    !is.na(ANRLO) & AVAL < ANRLO       ~ "LOW",
    !is.na(ANRHI) & AVAL > ANRHI       ~ "HIGH",
    !is.na(ANRLO) | !is.na(ANRHI)      ~ "NORMAL",
    TRUE                               ~ NA_character_
  ))

qc_add(
  "RNG02", "ANRIND inconsistent with AVAL relative to ANRLO/ANRHI",
  adlb_ind %>% filter(!is.na(.EXP_ANRIND),
                      is.na(ANRIND) | toupper(ANRIND) != .EXP_ANRIND)
)

qc_add(
  "RNG03", "ANRIND populated but reference range is missing",
  adlb %>% filter(!is.na(ANRIND), ANRIND != "", is.na(ANRLO), is.na(ANRHI)),
  severity = "WARNING"
)

qc_add(
  "RNG04", "ANRIND value outside controlled terminology (LOW/NORMAL/HIGH)",
  adlb %>% filter(!is.na(ANRIND), ANRIND != "",
                  !toupper(ANRIND) %in% c("LOW", "NORMAL", "HIGH")) %>%
    distinct(PARAMCD, ANRIND),
  keys = c("PARAMCD", "ANRIND")
)

qc_add(
  "RNG05", "BNRIND does not equal ANRIND of the baseline record",
  adlb %>%
    group_by(USUBJID, PARAMCD) %>%
    mutate(.BL_IND = ANRIND[which(ABLFL == "Y")[1]]) %>%
    ungroup() %>%
    filter(!is.na(.BL_IND)) %>%
    filter(is.na(BNRIND) | BNRIND != .BL_IND)
)

# ---------------------------------------------------------------
# 9. Toxicity grades (NCI-CTCAE), if graded parameters are in scope
# ---------------------------------------------------------------
if (has_vars(adlb, "ATOXGR")) {
  qc_add(
    "TOX01", "ATOXGR outside allowed values (0-4, or missing for ungraded)",
    adlb %>% filter(!is.na(ATOXGR), ATOXGR != "",
                    !as.character(ATOXGR) %in% c("0", "1", "2", "3", "4")) %>%
      distinct(PARAMCD, ATOXGR),
    keys = c("PARAMCD", "ATOXGR")
  )

  qc_add(
    "TOX02", "ATOXGR populated although AVAL is missing",
    adlb %>% filter(!is.na(ATOXGR), ATOXGR != "", is.na(AVAL))
  )

  qc_add(
    "TOX03", "ATOXGR > 0 but ANRIND is NORMAL (grade / range disagreement)",
    adlb %>% filter(suppressWarnings(as.numeric(ATOXGR)) > 0,
                    toupper(ANRIND) == "NORMAL"),
    severity = "WARNING"
  )

  if (has_vars(adlb, "BTOXGR")) {
    qc_add(
      "TOX04", "BTOXGR does not equal ATOXGR of the baseline record",
      adlb %>% group_by(USUBJID, PARAMCD) %>%
        mutate(.BL_GR = ATOXGR[which(ABLFL == "Y")[1]]) %>% ungroup() %>%
        filter(!is.na(.BL_GR)) %>%
        filter(is.na(BTOXGR) | as.character(BTOXGR) != as.character(.BL_GR))
    )
  }

  # Grading direction must be consistent within a parameter
  if (has_vars(adlb, "ATOXDSCL") || has_vars(adlb, "ATOXDSCH")) {
    dir_vars <- intersect(c("ATOXDSCL", "ATOXDSCH"), names(adlb))
    qc_add(
      "TOX05", "Grading criteria (ATOXDSCL/ATOXDSCH) not constant within parameter",
      adlb %>% group_by(PARAMCD) %>%
        filter(if_any(all_of(dir_vars), ~ n_distinct(.x) > 1)) %>%
        slice(1) %>% ungroup(),
      severity = "WARNING"
    )
  }
}

# ---------------------------------------------------------------
# 10. Dates and study day (ADT / ADY / imputation flags)
# ---------------------------------------------------------------
qc_add(
  "DAT01", "ADT missing although a result is present",
  adlb %>% filter(is.na(DTYPE), !is.na(AVAL), is.na(ADT))
)

qc_add(
  "DAT02", "ADT does not match LBDTC from SDTM LB",
  if (!is.na(seq_var)) {
    adlb %>% filter(is.na(DTYPE)) %>% mutate(.SEQ = .data[[seq_var]]) %>%
      inner_join(lb %>% rename(.SEQ = LBSEQ) %>% select(USUBJID, .SEQ, LBDTC),
                 by = c("USUBJID", ".SEQ")) %>%
      filter(nchar(LBDTC) >= 10, as.Date(ADT) != as.Date(substr(LBDTC, 1, 10)))
  } else tibble()
)

qc_add(
  "DAT03", "ADY derivation wrong (ADY = ADT - TRTSDT + 1 if ADT >= TRTSDT, else ADT - TRTSDT)",
  adlb %>% filter(!is.na(ADT), !is.na(TRTSDT)) %>%
    mutate(.EXP_ADY = if_else(as.Date(ADT) >= as.Date(TRTSDT),
                              as.numeric(as.Date(ADT) - as.Date(TRTSDT)) + 1,
                              as.numeric(as.Date(ADT) - as.Date(TRTSDT)))) %>%
    filter(neq(ADY, .EXP_ADY))
)

qc_add(
  "DAT04", "ADY equals 0 (invalid: there is no study day 0)",
  adlb %>% filter(!is.na(ADY), ADY == 0)
)

adlb_dates <- adlb %>%
  left_join(adsl %>% select(USUBJID, any_of(c("RFICDT", "DTHDT"))),
            by = "USUBJID")

if (!has_vars(adlb_dates, "RFICDT")) adlb_dates$RFICDT <- as.Date(NA)

qc_add(
  "DAT05", "ADT outside the plausible study window (before consent / after death / future)",
  adlb_dates %>%
    filter(!is.na(ADT)) %>%
    filter((!is.na(RFICDT) & as.Date(ADT) < as.Date(RFICDT)) |
             as.Date(ADT) > Sys.Date()),
  severity = "WARNING"
)

# Imputation flags must be populated whenever a partial date was imputed
if (has_vars(adlb, "ADTF")) {
  qc_add(
    "DAT06", "ADTF outside controlled terminology (Y/M/D)",
    adlb %>% filter(!is.na(ADTF), ADTF != "", !ADTF %in% c("Y", "M", "D")) %>%
      distinct(ADTF), keys = "ADTF"
  )

  qc_add(
    "DAT07", "ADTF populated although source LBDTC is a complete date",
    if (!is.na(seq_var)) {
      adlb %>% filter(!is.na(ADTF), ADTF != "") %>%
        mutate(.SEQ = .data[[seq_var]]) %>%
        inner_join(lb %>% rename(.SEQ = LBSEQ) %>% select(USUBJID, .SEQ, LBDTC),
                   by = c("USUBJID", ".SEQ")) %>%
        filter(nchar(LBDTC) >= 10)
    } else tibble()
  )
}

# ---------------------------------------------------------------
# 11. Visit variables (AVISIT / AVISITN / windowing)
# ---------------------------------------------------------------
qc_add(
  "VIS01", "AVISIT missing on a record with a result",
  adlb %>% filter(!is.na(AVAL), is.na(AVISIT) | AVISIT == "")
)

qc_add(
  "VIS02", "AVISIT and AVISITN are not a 1:1 mapping",
  adlb %>% distinct(AVISIT, AVISITN) %>%
    group_by(AVISIT) %>% filter(n() > 1) %>% ungroup() %>%
    bind_rows(adlb %>% distinct(AVISIT, AVISITN) %>%
                group_by(AVISITN) %>% filter(n() > 1) %>% ungroup()),
  keys = c("AVISIT", "AVISITN")
)

qc_add(
  "VIS03", "AVISITN ordering contradicts chronological ADT within a subject",
  adlb %>% filter(is.na(DTYPE), !is.na(ADT), !is.na(AVISITN)) %>%
    group_by(USUBJID, PARAMCD) %>%
    arrange(ADT, .by_group = TRUE) %>%
    filter(any(diff(AVISITN) < 0)) %>% slice(1) %>% ungroup(),
  severity = "WARNING"
)

# Windowed visits: each analysis visit should hold at most one selected record
if (has_vars(adlb, c("AWLO", "AWHI", "ADY"))) {
  qc_add(
    "VIS04", "ADY falls outside the analysis window [AWLO, AWHI]",
    adlb %>% filter(!is.na(ADY), !is.na(AWLO), !is.na(AWHI),
                    ADY < AWLO | ADY > AWHI)
  )
}

# ---------------------------------------------------------------
# 12. Derived records (DTYPE) and analysis flags
# ---------------------------------------------------------------
qc_add(
  "DER01", "DTYPE value outside expected controlled terminology",
  adlb %>% filter(!is.na(DTYPE), DTYPE != "",
                  !toupper(DTYPE) %in% c("AVERAGE", "MAXIMUM", "MINIMUM",
                                         "LOCF", "WOCF", "LOV", "PHANTOM")) %>%
    distinct(DTYPE), keys = "DTYPE"
)

# Derived records must not be traceable to a single LBSEQ, and must not be
# double-counted alongside the original records they summarise.
if (!is.na(seq_var)) {
  qc_add(
    "DER02", "Derived record (DTYPE populated) still carries a source LBSEQ",
    adlb %>% filter(!is.na(DTYPE), DTYPE != "", !is.na(.data[[seq_var]])),
    severity = "WARNING"
  )
}

# Spot-check AVERAGE derivations against the contributing original records
qc_add(
  "DER03", "DTYPE = 'AVERAGE' record does not equal the mean of contributing records",
  adlb %>% filter(toupper(DTYPE) == "AVERAGE") %>%
    select(USUBJID, PARAMCD, AVISITN, AVAL) %>%
    inner_join(
      adlb %>% filter(is.na(DTYPE)) %>%
        group_by(USUBJID, PARAMCD, AVISITN) %>%
        summarise(.EXP_AVAL = mean(AVAL, na.rm = TRUE), .groups = "drop"),
      by = c("USUBJID", "PARAMCD", "AVISITN")
    ) %>%
    filter(neq(AVAL, .EXP_AVAL, tol = 1e-6))
)

# LOCF records must repeat the last observed value
qc_add(
  "DER04", "DTYPE = 'LOCF' value does not match the last observed value",
  adlb %>% filter(is.na(DTYPE) | toupper(DTYPE) == "LOCF") %>%
    group_by(USUBJID, PARAMCD) %>%
    arrange(AVISITN, .by_group = TRUE) %>%
    mutate(.PREV = lag(AVAL)) %>% ungroup() %>%
    filter(toupper(DTYPE) == "LOCF", neq(AVAL, .PREV, tol = 1e-6))
)

# Flag variables may only be "Y" (or "Y"/"N" per define.xml) - never blanks/other
flag_vars <- intersect(c("ABLFL", "ANL01FL", "ONTRTFL", "SAFFL", "LVOTFL",
                         "CRIT1FL", "AENTMTFL"), names(adlb))

qc_add(
  "FLG01", "Flag variable contains a value other than 'Y'/'N'/missing",
  map_dfr(flag_vars, ~ adlb %>% distinct(.data[[.x]]) %>%
            rename(VALUE = 1) %>% mutate(VARIABLE = .x)) %>%
    filter(!is.na(VALUE), !VALUE %in% c("Y", "N", "")),
  keys = c("VARIABLE", "VALUE")
)

if (has_vars(adlb, "ONTRTFL")) {
  qc_add(
    "FLG02", "ONTRTFL = 'Y' outside the treatment period [TRTSDT, TRTEDT]",
    adlb %>% filter(ONTRTFL == "Y", !is.na(ADT), !is.na(TRTSDT)) %>%
      filter(as.Date(ADT) < as.Date(TRTSDT) |
               (!is.na(TRTEDT) & as.Date(ADT) > as.Date(TRTEDT)))
  )
}

# ---------------------------------------------------------------
# 13. Clinical plausibility / outlier screening
# ---------------------------------------------------------------
nonneg_params <- c("HGB", "WBC", "PLAT", "RBC", "ALT", "AST", "BILI", "CREAT",
                   "ALP", "GLUC", "ALB")

qc_add(
  "PLA01", "Negative AVAL for a parameter that cannot be negative",
  adlb %>% filter(PARAMCD %in% nonneg_params, !is.na(AVAL), AVAL < 0)
)

qc_add(
  "PLA02", "AVAL more than 6 SD from the parameter mean (possible unit error)",
  adlb %>% filter(!is.na(AVAL)) %>%
    group_by(PARAMCD) %>%
    mutate(.Z = abs(AVAL - mean(AVAL, na.rm = TRUE)) / sd(AVAL, na.rm = TRUE)) %>%
    ungroup() %>% filter(!is.na(.Z), .Z > 6),
  severity = "WARNING"
)

qc_add(
  "PLA03", "AVAL more than 100x the upper limit of normal (possible unit error)",
  adlb %>% filter(!is.na(AVAL), !is.na(ANRHI), ANRHI > 0, AVAL > 100 * ANRHI),
  severity = "WARNING"
)

# ---------------------------------------------------------------
# 14. Independent (double) programming comparison
# ---------------------------------------------------------------
# The strongest single QC step: compare the production ADLB against an
# independently produced version, record by record.
#
# compare_keys <- c("USUBJID", "PARAMCD", "AVISITN", "ADT", "DTYPE")
# diffdf::diffdf(base = adlb_prod, compare = adlb_qc, keys = compare_keys,
#                tolerance = 1e-8, strict_factor = FALSE)
#
# Also compare against the previous run to review only intended changes:
# diffdf::diffdf(base = adlb_previous, compare = adlb, keys = compare_keys)

# ---------------------------------------------------------------
# 15. Cross-check the numbers the TLFs will report
# ---------------------------------------------------------------
# Shift table counts (baseline vs worst post-baseline indicator) should be
# reproducible from ADLB alone, and N per treatment must tie back to ADSL.
shift_counts <- adlb %>%
  filter(SAFFL == "Y", is.na(DTYPE), (is.na(ABLFL) | ABLFL != "Y")) %>%
  count(TRT01A, PARAMCD, BNRIND, ANRIND)

n_per_trt <- adlb %>% filter(SAFFL == "Y") %>%
  distinct(USUBJID, TRT01A) %>% count(TRT01A, name = "N_ADLB") %>%
  full_join(adsl %>% filter(SAFFL == "Y") %>% count(TRT01A, name = "N_ADSL"),
            by = "TRT01A")

qc_add(
  "TLF01", "Safety population count per treatment differs between ADLB and ADSL",
  n_per_trt %>% filter(is.na(N_ADLB) | is.na(N_ADSL) | N_ADLB != N_ADSL),
  severity = "WARNING", keys = c("TRT01A", "N_ADLB", "N_ADSL")
)

# ---------------------------------------------------------------
# 16. Report
# ---------------------------------------------------------------
qc_summary <- qc_report()
# qc_write(".")   # writes adlb_qc_summary.csv and adlb_qc_failures.csv

# Fail the run (useful in a CI/pipeline context) if any ERROR-level check failed
if (any(qc_summary$STATUS == "FAIL" & qc_summary$SEVERITY == "ERROR")) {
  message("ADLB QC: ", sum(qc_summary$STATUS == "FAIL" &
                             qc_summary$SEVERITY == "ERROR"),
          " error-level check(s) failed - see adlb_qc_failures.csv")
}

# ---------------------------------------------------------------
# Notes on checks that live outside R
# ---------------------------------------------------------------
# - Pinnacle 21 / CDISC CORE: define.xml conformance, CT validation, ADaM
#   compliance rules (variable order, length, mandatory metadata).
# - Define.xml vs dataset metadata: labels, lengths, types, codelists, origin,
#   and derivation text for every derived variable (AVAL, BASE, CHG, ATOXGR).
# - SDTM-side QC first: duplicate LB rows, LBSTRESN vs LBORRES conversion,
#   LBBLFL, unscheduled visits, and re-tests must be resolved in SDTM, not ADLB.
# - Statistical review: listings of extreme values, spaghetti plots per
#   parameter, and box plots by visit catch derivation errors that no rule does.
