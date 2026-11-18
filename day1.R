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
# We select key DM variables and join on USUBJID

dm_ae <- dm %>%
  # Select only the DM variables we need
  dplyr::select(USUBJID, RFSTDTC, RFENDTC, ARM, AGE, SEX, RACE) %>%
  # Inner join keeps only subjects that appear in both datasets
  dplyr::inner_join(ae, by = "USUBJID")

# How many records do we have now?
cat("Number of AE records with demographic info:", nrow(dm_ae), "\n")

# Preview the joined data
utils::head(dm_ae)