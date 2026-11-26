# Load packages into the session
library(admiral)
library(pharmaversesdtm)
library(dplyr)
library(haven)
library(xportr)

# Load SDTM domains from pharmaversesdtm
# DM = Demographics (one row per subject)
data("dm", package = "pharmaversesdtm")

# AE = Adverse Events (multiple rows per subject)
data("ae", package = "pharmaversesdtm")

# EX = Exposure/Dosing (multiple rows per subject)
data("ex", package = "pharmaversesdtm")

# LB = Laboratory Results (many rows per subject)
data("lb", package = "pharmaversesdtm")

# Explore the Demographics (DM) domain
# This shows us all variables and their types
dplyr::glimpse(dm)

# View the first 6 rows of Adverse Events
utils::head(ae)

# Get a spreadsheet style view with summary bar
View(utils::head(ae))

# View the last 6 rows of Adverse Events
utils::tail(ae)

# View specific rows of Adverse Events;
dplyr::slice(ae, 300:306)

# How many rows and columns in each domain?
cat("DM dimensions:", dim(dm), "\n")
cat("AE dimensions:", dim(ae), "\n")

# What variables are in the AE domain?
names(ae)

# Join Demographics (DM) with Adverse Events (AE)
# Select key DM variables and join on USUBJID

dm_ae <- dm %>%
  # Select only the DM variables we need
  dplyr::select(USUBJID, RFSTDTC, RFENDTC, ARM, AGE, SEX, RACE) %>%
  # Inner join keeps only subjects that appear in both datasets
  dplyr::inner_join(ae, by = "USUBJID")

# How many records do we have now?
cat("Number of AE records with demographic info:", nrow(dm_ae), "\n")

# Preview the joined data
utils::head(dm_ae)

# Join Demographics (DM) with Exposure (EX)
# Select key DM variables and join on USUBJID

dm_ex <- dm %>%
  dplyr::select(USUBJID, ARM, AGE, SEX) %>%
  dplyr::inner_join(ex, by = "USUBJID")

# How many records do we have now?
cat("Number of EX records with demographic info:", nrow(dm_ex), "\n")

# Filter for Serious Adverse Events only
serious_aes <- ae %>%
  dplyr::filter(AESER == "Y")

cat("Total AEs:", nrow(ae), "\n")
cat("Total serious AEs:", nrow(serious_aes), "\n")

# Select key AE variables
ae_summary <- ae %>%
  dplyr::select(USUBJID, AEDECOD, AESEV, AESER, AESTDTC, AEENDTC)

utils::head(ae_summary)

# Create a new variable: treatment-related flag
ae_with_flag <- ae %>%
  dplyr::mutate(
    # Create a related flag (Y if related, N otherwise)
    AEREL_FLAG = dplyr::if_else(AEREL == "PROBABLE" | AEREL == "POSSIBLE", "Y", "N")
  )

# Check the distribution
table(ae_with_flag$AEREL_FLAG, useNA = "ifany")

# Count AEs by System Organ Class
ae_by_soc <- ae %>%
  dplyr::group_by(AEBODSYS) %>%
  dplyr::summarise(
    n_events = dplyr::n(),
    n_subjects = dplyr::n_distinct(USUBJID)
  ) %>%
  dplyr::arrange(dplyr::desc(n_events))

# Show top 10 SOCs
utils::head(ae_by_soc, 10)

# Sort AEs chronologically within each subject
ae_sorted <- ae %>%
  dplyr::select(USUBJID, AEDECOD, AESTDTC, AESEV) %>%
  dplyr::arrange(USUBJID, AESTDTC)

utils::head(ae_sorted, 10)

# Find subjects with NO adverse events
subjects_no_ae <- dm %>%
  dplyr::select(USUBJID, ARM) %>%
  dplyr::anti_join(ae, by = "USUBJID")

cat("Subjects with no AEs:", nrow(subjects_no_ae), "\n")

# Complex filtering: Serious AND Severe AEs
serious_severe_ae <- ae %>%
  dplyr::filter(AESER == "Y" & AESEV == "SEVERE")

cat("Total AEs:", nrow(ae), "\n")
cat("Subjects with serious and severe AEs:", nrow(serious_severe_ae), "\n")

# Record manipulation

# The Findings class pattern in LB
lb %>%
  dplyr::select(
    USUBJID,
    LBTESTCD,   # Test code (short identifier)
    LBTEST,     # Test name (full description)
    LBORRES,    # Original result (as collected)
    LBORRESU,   # Original units
    LBSTRESC,   # Standardized result (character)
    LBSTRESN,   # Standardized result (numeric)
    LBSTRESU    # Standardized units
  ) %>%
  dplyr::filter(LBTESTCD == "ALT") %>%
  utils::head(5)

# Filter for liver function tests
liver_tests <- c("ALT", "AST", "BILI", "ALP")

lft_data <- lb %>%
  dplyr::filter(LBTESTCD %in% liver_tests)

cat("Total LB records:", nrow(lb), "\n")
cat("Liver function tests:", nrow(lft_data), "\n")

# Count by test
lft_data %>%
  dplyr::count(LBTESTCD, LBTEST)

# Select columns by pattern

# Select all date columns from AE
ae_dates <- ae %>%
  dplyr::select(USUBJID, dplyr::ends_with("DTC"))

# Select all result columns from LB
lb_results <- lb %>%
  dplyr::select(USUBJID, LBTESTCD, dplyr::contains("RES"))

names(lb_results)
names(ae_dates)

# Create numeric severity score

ae_scored <- ae %>%
  dplyr::mutate(
    AESEV_N = dplyr::case_when(
      AESEV == "MILD"     ~ 1L,
      AESEV == "MODERATE" ~ 2L,
      AESEV == "SEVERE"   ~ 3L,
      TRUE                ~ NA_integer_
    )
  )

# Check the mapping
ae_scored %>%
  dplyr::distinct(AESEV, AESEV_N) %>%
  dplyr::arrange(AESEV_N)

# Convert all character columns to uppercase

ae_upper <- ae %>%
  dplyr::mutate(
    dplyr::across(
      dplyr::where(is.character),
      ~ toupper(.x)
    )
  )

# This is useful for standardizing text fields
ae_upper %>%
  dplyr::select(USUBJID, AETERM, AEDECOD) %>%
  utils::head(3)

# AE Summary by System Organ Class (SOC)
ae_soc_summary <- ae %>%
  dplyr::group_by(AEBODSYS) %>%
  dplyr::summarise(
    n_events = dplyr::n(),
    n_subjects = dplyr::n_distinct(USUBJID),
    n_serious = sum(AESER == "Y", na.rm = TRUE),
    n_severe = sum(AESEV == "SEVERE", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(dplyr::desc(n_events))

# Display the summary
ae_soc_summary

# Summarize by treatment arm using joined data.

# First, join AE with DM to get treatment arm
ae_with_arm <- ae %>%
  dplyr::inner_join(
    dm %>% dplyr::select(USUBJID, ARM),
    by = "USUBJID"
  )

# Now summarize by treatment arm
ae_arm_summary <- ae_with_arm %>%
  dplyr::group_by(ARM) %>%
  dplyr::summarise(
    n_subjects_with_ae = dplyr::n_distinct(USUBJID),
    total_aes = dplyr::n(),
    mean_aes_per_subject = round(dplyr::n() / dplyr::n_distinct(USUBJID), 1),
    .groups = "drop"
  )

ae_arm_summary

#Convert long lab data to wide format (one row per subject/visit with columns for each test).

# Pivot LB data to wide format
lb_wide <- lb %>%
  dplyr::filter(LBTESTCD %in% c("ALT", "AST", "BILI")) %>%
  dplyr::select(USUBJID, VISIT, LBTESTCD, LBSTRESN) %>%
  tidyr::pivot_wider(
    names_from = LBTESTCD,
    values_from = LBSTRESN,
    values_fn = mean  # Handle multiple values per cell
  )

utils::head(lb_wide, 10)

# Pivot back to long format
lb_long <- lb_wide %>%
  tidyr::pivot_longer(
    cols = c(ALT, AST, BILI),
    names_to = "LBTESTCD",
    values_to = "LBSTRESN"
  ) %>%
  dplyr::filter(!is.na(LBSTRESN))

utils::head(lb_long, 10)

# Subjects who were dosed (in EX)
subjects_dosed <- ex %>%
  dplyr::distinct(USUBJID)

# Subjects with AEs
subjects_with_ae <- ae %>%
  dplyr::distinct(USUBJID)

# Find dosed subjects with NO AEs
dosed_no_ae <- subjects_dosed %>%
  dplyr::anti_join(subjects_with_ae, by = "USUBJID")

cat("Subjects dosed:", nrow(subjects_dosed), "\n")

cat("Subjects with AEs:", nrow(subjects_with_ae), "\n")

cat("Dosed subjects with NO AEs:", nrow(dosed_no_ae), "\n")

# Complete analysis: AE summary by SOC and Treatment Arm
complete_ae_summary <- ae %>%
  # Join with demographics
  dplyr::inner_join(
    dm %>% dplyr::select(USUBJID, ARM, AGE, SEX),
    by = "USUBJID"
  ) %>%
  # Create severity score
  dplyr::mutate(
    AESEV_N = dplyr::case_when(
      AESEV == "MILD"     ~ 1L,
      AESEV == "MODERATE" ~ 2L,
      AESEV == "SEVERE"   ~ 3L,
      TRUE                ~ NA_integer_
    )
  ) %>%
  # Group and summarize
  dplyr::group_by(ARM, AEBODSYS) %>%
  dplyr::summarise(
    n_events = dplyr::n(),
    n_subjects = dplyr::n_distinct(USUBJID),
    n_serious = sum(AESER == "Y", na.rm = TRUE),
    mean_severity = round(mean(AESEV_N, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  # Filter to most common SOCs
  dplyr::filter(n_events >= 5) %>%
  # Sort
  dplyr::arrange(ARM, dplyr::desc(n_events))

# Display top results
utils::head(complete_ae_summary, 15)

