###############################################################################
# Project: [ENT Sepsis]
# Script:  01_Prep.R
# Author:  KH
# Date:    [10-29-2025]
# Purpose: This script imports the main Excel dataset(s) into R and performs
#          initial data inspection and setup for further analysis.
###############################################################################

# --- 1. Load required packages ----------------------------------------------
# Install packages if not already installed:
# install.packages("readxl")
# install.packages("dplyr")
#install.packages("janitor")
#install.packages("writexl")  # only once

library(writexl)
library(readxl)
library(dplyr)
library(tidyverse)
library(janitor)

# --- 2. Import data ---------------------------------------------------------
# Set working directory (optional):
setwd("/Users/katharinahollmann/Documents/research/ENTSepsis/HNC_Sepsis")
dir()

getwd() 

# Read Excel file
dat <- read_excel("H&N Data NSQIP Yale.xlsx", sheet = "Sheet1")

# --- 3. Inspect data --------------------------------------------------------
head(dat)
dim(dat)
summary(dat)

# --- 4. Next steps ----------------------------------------------------------
# - Data cleaning and wrangling
# - Variable renaming or transformation
# - Save cleaned dataset for analysis

# Sepsis/Bacteremia is written in PROB_DX_NAMES 
# values in PROB_DX_NAMES are seperated by |
# can appear multiple times (bacteriemia due to...) 
# be aware of spelling (caps!)

data <- janitor::clean_names(dat)  # snake_case columns
head(data)
names(data)

print(data$prob_dx_names)


# --- split multi-diagnosis cells & trim -----------------------------------
# several diagnoses in one cell, separated by | here
library(dplyr)
library(tidyr)
library(stringr)

dx_long <- data %>%
  mutate(prob_dx_names = as.character(prob_dx_names)) %>%
  separate_rows(prob_dx_names, sep = "\\|") %>%   # escape the pipe!
  mutate(prob_dx_names = str_squish(prob_dx_names))  # trim inner/outer whitespace

dim(dx_long)
summary(dx_long)
head(dx_long)
names(dx_long)

view(dx_long)
head(dx_long$prob_dx_names)

#write_xlsx(dx_long, "dx_long_separated_database.xlsx")


# count -------------------------------------------------------------------

dx_counts <- dx_long %>%
  count(prob_dx_names, sort = TRUE)

# -> this is nice 
View(dx_counts) # table with frequency of all diagnostic terms
write_xlsx(dx_counts, "freq_diagnosis_database_HNC.xlsx")
# 

sepsis_count <- dx_long %>%
  filter(str_detect(tolower(prob_dx_names), "sepsis")) %>% #tolower -> case insensitive
  summarise(n = n())

print(sepsis_count) #appearance of sepsis term, case insensitive
#class(sepsis_count)

sepsis_dx <- dx_long %>%
  filter(str_detect(tolower(prob_dx_names), "sepsis")) %>%
  arrange(prob_dx_names)

dim(sepsis_dx)
names(sepsis_dx)
view(sepsis_dx$new_id)
#view(data$new_id)
View(sepsis_dx) # all sepsis diagnosis


sepsis_duplicates <- sepsis_dx %>%
  group_by(new_id) %>%
  summarise(n_diagnoses = n()) %>%
  filter(n_diagnoses > 1)

print(sepsis_duplicates) # patients with multiple sepsis diagnosis (due to xy..)


sepsis_patients <- dx_long %>%
  filter(str_detect(tolower(prob_dx_names), "sepsis")) %>%
  distinct(new_id) %>%
  summarise(n = n())

print(sepsis_patients) #unique patients 


library(stringr)

# adding bacteremia and shock
dx_flags <- dx_long %>%
  mutate(term = str_to_lower(prob_dx_names),
         has_sepsis = str_detect(term, "\\bsepsis\\b|\\bseptic shock\\b|\\burosepsis\\b"),
         # bacteremia + British "bacteraemia"
         has_bact   = str_detect(term, "bacter(emia|aemia|emic)"))

dim(dx_flags)

# ROW-LEVEL totals (after separate_rows): each row is one diagnosis entry
row_level_counts <- dx_flags %>%
  summarise(
    n_sepsis_rows = sum(has_sepsis, na.rm = TRUE),
    n_bact_rows   = sum(has_bact,   na.rm = TRUE),
    n_union_rows  = sum(has_sepsis | has_bact, na.rm = TRUE),  # sepsis OR bacteremia
    n_both_rows   = sum(has_sepsis & has_bact, na.rm = TRUE)   # sepsis AND bacteremia in same row
  )

print(row_level_counts)

# PATIENT-LEVEL unique counts (by new_id)
patient_level_counts <- dx_flags %>%
  group_by(new_id) %>%
  summarise(
    any_sepsis = any(has_sepsis, na.rm = TRUE),
    any_bact   = any(has_bact,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  summarise(
    patients_with_sepsis = sum(any_sepsis, na.rm = TRUE),
    patients_with_bact   = sum(any_bact,   na.rm = TRUE),
    patients_union       = sum(any_sepsis | any_bact, na.rm = TRUE), # sepsis OR bacteremia
    patients_both        = sum(any_sepsis & any_bact, na.rm = TRUE)  # both at any time/row
  )

print(patient_level_counts)

# Patients with multiple bacteremia-related entries
bact_duplicates <- dx_flags %>%
  filter(has_bact) %>%
  count(new_id, name = "n_bact_entries") %>%
  filter(n_bact_entries > 1) %>%
  arrange(desc(n_bact_entries))

print(bact_duplicates)

# Patients who have BOTH (at least once each):
both_patients_rows <- dx_flags %>%
  group_by(new_id) %>%
  filter(any(has_sepsis) & any(has_bact)) %>%
  ungroup() %>%
  arrange(new_id, prob_dx_names)

#patients who had both 
dim(both_patients_rows) # cave those are the nr of rows, they represent all the diagnosis terms of those patients, not the nr
n_distinct(both_patients_rows$new_id)

dx_flags %>%
  count(has_bact)

############## SUMMARY ###################
library(dplyr)

patient_summary <- dx_flags %>%
  group_by(new_id) %>%
  summarise(
    has_sepsis = any(has_sepsis),
    has_bact = any(has_bact)
  ) %>%
  mutate(
    group = case_when(
      has_sepsis & has_bact ~ "both",
      has_sepsis & !has_bact ~ "sepsis_only",
      !has_sepsis & has_bact ~ "bact_only",
      TRUE ~ "neither"
    ))

group_counts <- patient_summary %>%
  count(group)

print(group_counts)

cat("\nTotal patients with sepsis only: ",
    group_counts$n[group_counts$group == "sepsis_only"])
cat("\nTotal patients with bacteremia only: ",
    group_counts$n[group_counts$group == "bact_only"])
cat("\nTotal patients with both: ",
    group_counts$n[group_counts$group == "both"])
cat("\nTotal patients with either sepsis or bacteremia (union): ",
    sum(patient_summary$has_sepsis | patient_summary$has_bact, na.rm = TRUE), "\n")

# --- Optional exports -----------------------------------------------------
write_xlsx(group_counts, "patient_group_counts_HNC.xlsx")

# --- Extract all rows for patients with sepsis and/or bacteremia ---------

# Identify patient IDs with sepsis or bacteremia
sepsis_bact_ids <- patient_summary %>%
  filter(has_sepsis | has_bact) %>%
  pull(new_id)

# Filter the original long table to keep all diagnoses of those patients
dx_sepsis_bact <- dx_long %>%
  filter(new_id %in% sepsis_bact_ids)

# Check dimensions and preview
dim(dx_sepsis_bact)
head(dx_sepsis_bact)
dim(dx_sepsis_bact)

# Save to Excel
write_xlsx(dx_sepsis_bact, "diagnoses_patients_with_sepsis_or_bact.xlsx")

###############################################################################
# Explanation:
# - 'sepsis_bact_ids' = list of patient IDs who ever had sepsis or bacteremia.
# - 'dx_sepsis_bact' keeps *all* diagnosis rows of those patients (not just sepsis/bact).
# - This preserves diagnostic context for each patient.
###############################################################################

###############################################################################
# Explanation:
#  - str_detect() with tolower() ensures case-insensitive matching.
#  - "\\b" keeps matches on word boundaries (so “sepsis” doesn’t match “antisepsis”).
#  - any() detects if a patient had a diagnosis at least once.
#  - 'both' = patient has sepsis + bacteremia at any time.
#  - 'union' = sepsis OR bacteremia (either or both).
###############################################################################
