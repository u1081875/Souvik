###############################################################################
# Independent (QC) validation of the DSUR listing
#
#   "List of subjects with HS who dropped out of study treatment in association
#    with serious and non-serious adverse events during the reporting period
#    (26AUG2025 - 25AUG2026) - complete and ongoing clinical trials"
#
#   Production program : dsur_droppedout_s_l.R
#   Production output  : dsur_droppedout_hs_s_l_i.rtf
#   Study              : DRI19220 (Hidradenitis Suppurativa, double-blind, ongoing)
#   Data cut-off       : 25AUG2026
#
# Strategy: re-derive the listing from raw SDTM (double programming), then
# compare the QC listing against the production output row by row.
#
# Requires: haven, dplyr, tidyr, stringr, lubridate (+ striprtf if comparing
#           directly to the production RTF, waldo/diffdf for the diff report)
###############################################################################

# install.packages(c("haven","dplyr","tidyr","stringr","lubridate","striprtf","diffdf"))
library(haven)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)

# ---------------------------------------------------------------------------
# 1. Parameters - everything the reader may need to change lives here
# ---------------------------------------------------------------------------
sdtm_path   <- "/DEVOPS/SAR442970/DRI19220/SDTM/DATA"      # SDTM .xpt library
prod_rtf    <- "REPORT/OUTPUT/dsur_droppedout_hs_s_l_i.rtf"  # production output
qc_out      <- "REPORT/OUTPUT/qc_dsur_droppedout_hs.csv"

study_id    <- "DRI19220"
period_start <- as.Date("2025-08-26")   # 26AUG2025
period_end   <- as.Date("2026-08-25")   # 25AUG2026 = data cut-off
blinded      <- TRUE                    # DRI19220 is still double-blind

# Indication: DRI19220 enrolls HS subjects only, so the "subjects with HS"
# restriction is the study itself. If the protocol has more than one cohort,
# set indication_var/indication_val to the SUPPDM QNAM (e.g. "INDIC") instead.
indication_var <- NA_character_
indication_val <- "HIDRADENITIS SUPPURATIVA"

# ---------------------------------------------------------------------------
# 2. Read SDTM
# ---------------------------------------------------------------------------
read_sdtm <- function(domain, required = TRUE) {
  f <- file.path(sdtm_path, paste0(tolower(domain), ".xpt"))
  if (!file.exists(f)) {
    if (required) stop("Missing SDTM domain: ", f)
    message("NOTE: optional domain not found, skipped: ", f)
    return(NULL)
  }
  read_xpt(f) %>% rename_with(toupper) %>% mutate(across(where(is.character), ~ zap_empty(trimws(.))))
}

dm     <- read_sdtm("dm")
ae     <- read_sdtm("ae")
ds     <- read_sdtm("ds")
ex     <- read_sdtm("ex",     required = FALSE)
suppdm <- read_sdtm("suppdm", required = FALSE)
suppae <- read_sdtm("suppae", required = FALSE)
relrec <- read_sdtm("relrec", required = FALSE)

stopifnot(all(dm$STUDYID == study_id), all(ae$STUDYID == study_id))

# ---------------------------------------------------------------------------
# 3. Helper functions
# ---------------------------------------------------------------------------

# ISO 8601 (possibly partial) -> Date. Partial dates are imputed to the most
# conservative bound so that period membership is never silently wrong:
#   lower = first day of the known precision, upper = last day.
iso_to_date <- function(x, bound = c("lower", "upper")) {
  bound <- match.arg(bound)
  x  <- str_sub(as.character(x), 1, 10)
  yr <- suppressWarnings(as.integer(str_sub(x, 1, 4)))
  mo <- suppressWarnings(as.integer(str_sub(x, 6, 7)))
  dy <- suppressWarnings(as.integer(str_sub(x, 9, 10)))
  if (bound == "lower") {
    mo <- ifelse(is.na(mo), 1L, mo); dy <- ifelse(is.na(dy), 1L, dy)
    out <- suppressWarnings(make_date(yr, mo, dy))
  } else {
    mo_u <- ifelse(is.na(mo), 12L, mo)
    out  <- suppressWarnings(make_date(yr, mo_u, 1L))
    out  <- ifelse(is.na(dy), ceiling_date(out, "month") - 1, make_date(yr, mo_u, dy))
    out  <- as.Date(out, origin = "1970-01-01")
  }
  out
}

# Report casing: "BLACK OR AFRICAN AMERICAN" -> "Black Or African American",
# "PREGNANCY, PUERPERIUM AND PERINATAL CONDITIONS" ->
# "Pregnancy, Puerperium And Perinatal Conditions".
# The production output title-cases every word, including "Or"/"And".
title_report <- function(x) str_to_title(tolower(as.character(x)))

# ISO 3166 alpha-3 -> label used in the listing. Extend as the study grows,
# or swap in countrycode::countrycode(COUNTRY, "iso3c", "country.name").
country_label <- function(x) {
  map <- c(USA = "United States", CAN = "Canada", DEU = "Germany",
           FRA = "France", ESP = "Spain", ITA = "Italy", GBR = "United Kingdom",
           POL = "Poland", HUN = "Hungary", JPN = "Japan", AUS = "Australia")
  out <- unname(map[as.character(x)])
  ifelse(is.na(out), as.character(x), out)   # unmapped codes fall through visibly
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---------------------------------------------------------------------------
# 4. Analysis population - HS subjects, treated
# ---------------------------------------------------------------------------
adsl_qc <- dm %>%
  transmute(
    STUDYID, USUBJID, SUBJID,
    COUNTRY_RAW = COUNTRY,
    SEX, RACE_RAW = RACE,
    AGE, AGEU = if ("AGEU" %in% names(dm)) AGEU else "YEARS",
    ARM, ACTARM  = if ("ACTARM" %in% names(dm)) ACTARM else ARM,
    RFSTDTC, RFXSTDTC = if ("RFXSTDTC" %in% names(dm)) RFXSTDTC else RFSTDTC,
    BRTHDTC  = if ("BRTHDTC" %in% names(dm)) BRTHDTC else NA_character_
  ) %>%
  mutate(
    TRTSDT  = iso_to_date(RFXSTDTC, "lower"),
    TREATED = !is.na(TRTSDT)
  )

# Multiple-race subjects are carried in SUPPDM (RACEOTH / "MULTIPLE")
if (!is.null(suppdm)) {
  raceoth <- suppdm %>% filter(QNAM %in% c("RACEOTH", "RACEMULT")) %>%
    select(USUBJID, QNAM, QVAL) %>% pivot_wider(names_from = QNAM, values_from = QVAL)
  adsl_qc <- adsl_qc %>% left_join(raceoth, by = "USUBJID")
}

# Indication filter (no-op when the whole study is the HS indication)
if (!is.na(indication_var) && !is.null(suppdm)) {
  hs_subj <- suppdm %>%
    filter(QNAM == indication_var, toupper(QVAL) == toupper(indication_val)) %>%
    pull(USUBJID)
  adsl_qc <- adsl_qc %>% filter(USUBJID %in% hs_subj)
}

if (!"RACEOTH" %in% names(adsl_qc)) adsl_qc$RACEOTH <- NA_character_

adsl_qc <- adsl_qc %>%
  mutate(
    STUDY   = STUDYID,
    COUNTRY = country_label(COUNTRY_RAW),
    # A "MULTIPLE"/"OTHER" collected race prints the SUPPDM detail when present
    RACE    = title_report(ifelse(toupper(RACE_RAW) %in% c("MULTIPLE", "OTHER") &
                                    !is.na(RACEOTH), RACEOTH, RACE_RAW)),
    AGE_RPT = ifelse(toupper(AGEU) == "YEARS", AGE,
                     ifelse(toupper(AGEU) == "MONTHS", floor(AGE / 12), NA_real_)),
    # Blinded, ongoing double-blind study => never print the actual arm
    TRT_RPT = if (blinded) "Blinded" else title_report(ACTARM)
  )

# ---------------------------------------------------------------------------
# 5. Adverse events leading to permanent discontinuation of study treatment
#
#    Two independent sources, both derived, then reconciled in section 7:
#      (a) AE.AEACN == "DRUG WITHDRAWN"                      (AE-driven)
#      (b) DS disposition event, DSDECOD == "ADVERSE EVENT"   (DS-driven)
#    The production listing is AE-driven (one row per AE), so that is the
#    primary derivation; DS is used as a cross-check.
# ---------------------------------------------------------------------------
ae_qc <- ae %>%
  mutate(
    AESTDT_L = iso_to_date(AESTDTC, "lower"),
    AESTDT_U = iso_to_date(AESTDTC, "upper"),
    AEENDT_L = iso_to_date(if ("AEENDTC" %in% names(ae)) AEENDTC else NA, "lower"),
    ACN_ALL  = toupper(paste(
                 AEACN,
                 if ("AEACNOTH" %in% names(ae)) AEACNOTH else "",
                 sep = " | ")),
    # AEACN may be a single value or, in some conventions, split across
    # AEACN1..AEACNn / AEACNOTH - keep the pattern broad and audit it below.
    DISCON   = str_detect(ACN_ALL, "DRUG WITHDRAWN|DEFINITIVELY STOPPED|PERMANENTLY (DISCONTINUED|WITHDRAWN)"),
    SER      = toupper(AESER) == "Y",
    # Uncoded events: MedDRA coding not yet available at cut-off
    UNCODED  = is.na(AEDECOD) | AEDECOD == "" | is.na(AEBODSYS) | AEBODSYS == "",
    SOC_RPT  = ifelse(is.na(AEBODSYS) | AEBODSYS == "", "Not Coded", title_report(AEBODSYS)),
    PT_RPT   = ifelse(is.na(AEDECOD)  | AEDECOD  == "",
                      paste0(title_report(AETERM), "*"),   # verbatim + footnote flag
                      title_report(AEDECOD))
  )

# Reporting-period window. The event qualifies if the AE started within the
# period; use the imputed upper bound so a partial date cannot drop a subject.
in_period <- function(lo, hi) {
  !is.na(hi) & hi >= period_start & !is.na(lo) & lo <= period_end
}

listing_qc <- ae_qc %>%
  filter(USUBJID %in% adsl_qc$USUBJID[adsl_qc$TREATED]) %>%
  filter(DISCON) %>%
  filter(in_period(AESTDT_L, AESTDT_U)) %>%
  left_join(adsl_qc, by = c("STUDYID", "USUBJID")) %>%
  transmute(
    STUDY,
    USUBJID, AESEQ,
    CGAR = sprintf("%s / %s / %s / %s", COUNTRY, SEX, AGE_RPT, RACE),
    SOC  = SOC_RPT,
    PT   = PT_RPT,
    TRT  = TRT_RPT,
    AESER, AESTDTC, AEACN, UNCODED
  ) %>%
  arrange(STUDY, USUBJID, AESEQ)

# The printed listing (what should match the RTF, five columns)
listing_print <- listing_qc %>% select(STUDY, CGAR, SOC, PT, TRT)

cat("\n=== QC listing (", nrow(listing_print), " rows ) ===\n", sep = "")
print(as.data.frame(listing_print), row.names = FALSE)
write.csv(listing_print, qc_out, row.names = FALSE, na = "")

# ---------------------------------------------------------------------------
# 6. Rule-based checks on the QC derivation itself
# ---------------------------------------------------------------------------
chk <- function(label, failing) {
  n <- if (is.data.frame(failing)) nrow(failing) else length(failing)
  cat(sprintf("[%s] %-62s n=%d\n", ifelse(n == 0, "PASS", "CHECK"), label, n))
  if (n > 0) print(utils::head(as.data.frame(failing), 20), row.names = FALSE)
  invisible(n)
}

cat("\n=== Derivation checks ===\n")

# 6.1 Every AEACN value actually seen, so no discontinuation wording is missed
cat("AEACN values present in AE:\n"); print(table(ae$AEACN, useNA = "ifany"))

# 6.1b Some sponsors keep additional action-taken qualifiers in SUPPAE
#      (e.g. AEACNO*, AEACNDEV). Confirm no discontinuation flag hides there.
if (!is.null(suppae)) {
  cat("SUPPAE QNAMs present:\n"); print(sort(unique(suppae$QNAM)))
  chk("SUPPAE record indicating withdrawal but AE not flagged DISCON",
      suppae %>% filter(str_detect(toupper(QNAM), "ACN"),
                        str_detect(toupper(QVAL), "WITHDRAWN|STOPPED")) %>%
        mutate(AESEQ = suppressWarnings(as.numeric(IDVARVAL))) %>%
        anti_join(ae_qc %>% filter(DISCON) %>% select(USUBJID, AESEQ),
                  by = c("USUBJID", "AESEQ")) %>%
        select(USUBJID, AESEQ, QNAM, QVAL))
}

# 6.2 Period boundaries are inclusive of both endpoints
chk("AE start date outside 26AUG2025-25AUG2026 leaked into listing",
    ae_qc %>% semi_join(listing_qc, by = c("USUBJID", "AESEQ")) %>%
      filter(AESTDT_L < period_start | AESTDT_L > period_end) %>%
      select(USUBJID, AESEQ, AESTDTC))

# 6.3 Nothing after the data cut-off
chk("AE start after data cut-off (25AUG2026)",
    ae_qc %>% filter(AESTDT_L > period_end) %>% select(USUBJID, AESEQ, AESTDTC))

# 6.4 Partial AE start dates that straddle a period boundary - manual review
chk("Partial AE start date ambiguous for period membership",
    ae_qc %>% filter(DISCON, nchar(AESTDTC) < 10,
                     AESTDT_L < period_start, AESTDT_U >= period_start) %>%
      select(USUBJID, AESEQ, AESTDTC, AEDECOD))

# 6.5 Demography must be complete for every printed row
chk("Missing country / sex / age / race on a printed row",
    listing_qc %>% filter(str_detect(CGAR, "NA")) %>% select(USUBJID, CGAR))

# 6.6 Blinding: no actual treatment may appear while the study is blinded
chk("Non-'Blinded' treatment printed for an ongoing blinded study",
    listing_qc %>% filter(blinded, TRT != "Blinded") %>% select(USUBJID, TRT))

# 6.7 Uncoded events must print SOC 'Not Coded' and a flagged verbatim term
chk("Uncoded AE not rendered as 'Not Coded' + flagged verbatim term",
    listing_qc %>% filter(UNCODED, !(SOC == "Not Coded" & str_ends(PT, fixed("*")))) %>%
      select(USUBJID, SOC, PT))
chk("Coded AE wrongly rendered as 'Not Coded'",
    listing_qc %>% filter(!UNCODED, SOC == "Not Coded") %>% select(USUBJID, SOC, PT))

# 6.8 Serious / non-serious split - the listing must contain both, unfiltered
cat("Serious flag among printed rows:\n")
print(table(listing_qc$AESER, useNA = "ifany"))

# 6.9 One row per AE, not per subject: duplicates are legitimate only when
#     AESEQ differs. Identical (subject, AESEQ) twice is a programming error.
chk("Duplicated USUBJID/AESEQ in listing",
    listing_qc %>% count(USUBJID, AESEQ) %>% filter(n > 1))

# 6.10 Cross-check against DS (disposition) - the reconciliation that matters
ds_discon <- ds %>%
  filter(toupper(DSCAT) == "DISPOSITION EVENT",
         str_detect(toupper(coalesce(DSSCAT, "")), "STUDY (TREATMENT|DRUG)|TREATMENT"),
         toupper(DSDECOD) == "ADVERSE EVENT") %>%
  mutate(DSSTDT = iso_to_date(DSSTDTC, "lower")) %>%
  select(USUBJID, DSDECOD, DSTERM, DSSTDTC, DSSTDT)

chk("In DS as 'discontinued treatment due to AE' but absent from AE listing",
    ds_discon %>% filter(!is.na(DSSTDT), DSSTDT >= period_start, DSSTDT <= period_end,
                         !USUBJID %in% listing_qc$USUBJID))
chk("In AE listing (drug withdrawn) but no DS discontinuation-due-to-AE record",
    listing_qc %>% filter(!USUBJID %in% ds_discon$USUBJID) %>%
      distinct(USUBJID, PT, AESTDTC))

# 6.11 Optional: RELREC link between the AE and the DS record
if (!is.null(relrec)) {
  cat("RELREC AE<->DS links found: ",
      nrow(relrec %>% filter(RDOMAIN %in% c("AE", "DS"))), "\n", sep = "")
}

# 6.12 Optional: last dose in EX should not be later than the discontinuation
if (!is.null(ex)) {
  last_dose <- ex %>%
    mutate(EXENDT = iso_to_date(coalesce(EXENDTC, EXSTDTC), "lower")) %>%
    group_by(USUBJID) %>% summarise(LASTDOSE = suppressWarnings(max(EXENDT, na.rm = TRUE)),
                                    .groups = "drop")
  chk("Dosing recorded after the AE that withdrew study treatment",
      listing_qc %>% left_join(last_dose, by = "USUBJID") %>%
        mutate(AESTDT = iso_to_date(AESTDTC, "lower")) %>%
        filter(!is.na(LASTDOSE), LASTDOSE > AESTDT + 30) %>%
        select(USUBJID, PT, AESTDTC, LASTDOSE))
}

# ---------------------------------------------------------------------------
# 7. Compare the QC listing to the production output
#
#    Preferred: compare against the production analysis dataset that feeds the
#    RTF (exact, keeps AESEQ). Fallback: parse the RTF itself, which is what
#    you have when only the deliverable is available.
# ---------------------------------------------------------------------------
norm <- function(x) x %>% as.character() %>% str_squish() %>% str_replace_all("\\s*/\\s*", " / ")

compare_listing <- function(prod, qc) {
  keys <- c("STUDY", "CGAR", "SOC", "PT", "TRT")
  prod <- prod %>% mutate(across(all_of(keys), norm)) %>% arrange(across(all_of(keys)))
  qc   <- qc   %>% mutate(across(all_of(keys), norm)) %>% arrange(across(all_of(keys)))

  cat("\n=== Production vs QC ===\n")
  cat("rows: production =", nrow(prod), " QC =", nrow(qc), "\n")
  only_prod <- anti_join(prod, qc, by = keys)
  only_qc   <- anti_join(qc, prod, by = keys)
  chk("Rows in production output but NOT reproduced by QC", only_prod)
  chk("Rows derived by QC but MISSING from production output", only_qc)
  if (nrow(only_prod) == 0 && nrow(only_qc) == 0)
    cat("\nRESULT: listings match exactly - validation PASSED.\n")
  else
    cat("\nRESULT: differences found - investigate before sign-off.\n")
  invisible(list(only_prod = only_prod, only_qc = only_qc))
}

# 7a. Parse the production RTF (5-column table) into a data frame
read_prod_rtf <- function(path) {
  if (!requireNamespace("striprtf", quietly = TRUE) || !file.exists(path)) {
    message("NOTE: striprtf/RTF unavailable - falling back to the hard-coded ",
            "expected values in section 7b.")
    return(NULL)
  }
  txt   <- striprtf::read_rtf(path, row_start = "", row_end = "", cell_end = "|")
  rows  <- txt[str_detect(txt, "^\\s*DRI\\d+\\s*\\|")]
  parts <- str_split(rows, "\\|")
  cell  <- function(i) vapply(parts, function(p) norm(p[i] %||% NA_character_), character(1))
  tibble(STUDY = cell(1), CGAR = cell(2), SOC = cell(3), PT = cell(4), TRT = cell(5))
}

# 7b. Expected values transcribed from the delivered output, so the comparison
#     can run before the production dataset is available. Replace/remove once
#     read_prod_rtf() or the production dataset is wired in.
prod_expected <- tribble(
  ~STUDY,     ~CGAR,                                        ~SOC,                                          ~PT,                                     ~TRT,
  "DRI19220", "United States / F / 40 / Black Or African American", "Pregnancy, Puerperium And Perinatal Conditions", "Pregnancy",                            "Blinded",
  "DRI19220", "United States / F / 25 / Asian",             "Pregnancy, Puerperium And Perinatal Conditions", "Pregnancy",                            "Blinded",
  "DRI19220", "United States / F / 51 / Black Or African American", "Not Coded",                            "Sepsis Complicated By Metabolic Acidosis*", "Blinded",
  "DRI19220", "United States / F / 42 / White",             "Infections And Infestations",                 "Breast Cellulitis",                     "Blinded",
  "DRI19220", "United States / F / 40 / White",             "Hepatobiliary Disorders",                     "Cholelithiasis",                        "Blinded",
  "DRI19220", "United States / F / 40 / White",             "Investigations",                              "Alanine Aminotransferase Increased",    "Blinded"
)

prod <- read_prod_rtf(prod_rtf)
if (is.null(prod)) prod <- prod_expected
diffs <- compare_listing(prod, listing_print)

# Optional richer diff report when the production dataset is available:
# if (requireNamespace("diffdf", quietly = TRUE))
#   diffdf::diffdf(base = prod, compare = listing_print,
#                  keys = c("STUDY","CGAR","SOC","PT"))

###############################################################################
# 8. Items to confirm by inspection (not derivable from SDTM alone)
#
#   - Title dates match the reporting period parameters (26AUG2025-25AUG2026)
#     and the data cut-off footnote (25AUG2026).
#   - "Complete and ongoing clinical trials" footnote: ACT16852 completed,
#     DRI19220 ongoing - consistent with the studies actually pooled.
#   - HS abbreviation footnote present; the * on the PT is defined.
#   - PGM / OUT footnote paths point at the program that produced the RTF.
#   - Treatment column stays "Blinded" for every row while DRI19220 is blinded.
#   - Discontinuation of *study treatment* only (subjects who withdrew from the
#     study but stayed on treatment, or vice versa, must not be mixed in).
#   - Sort order of the printed listing matches the production spec.
###############################################################################
