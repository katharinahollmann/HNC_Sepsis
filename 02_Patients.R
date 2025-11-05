###############################################################################
# Project: [ENT Sepsis]
# Script:  01_Prep.R
# Author:  KH
# Date:    [11-5-2025]
# Purpose: Looking at the sepsis patients, exploring their excel sheet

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

setwd("/Users/katharinahollmann/Documents/research/ENTSepsis/HNC_Sepsis")
dir()

#the excel with patients with spesis and/or bact and all their diagnosis is called "diagnoses_patients_with_sepsis_or_bact.xlsx"
pat <- read_xlsx("diagnoses_patients_with_sepsis_or_bact.xlsx")
dim(pat)
names(pat)
pat$prob_dx_names <- as.character(pat$prob_dx_names)
print(pat$prob_dx_names)
print(pat$new_id)
length(pat$prob_dx_names) # how many elements in colummn
length(pat$new_id)

# count unique patient ids 
n_distinct(pat$new_id)

# count frequency of each diagnostic term 
diagn_counts <- pat %>% 
  count(prob_dx_names, sort = TRUE)

print(diagn_counts)
view(diagn_counts)

write_xlsx(diagn_counts, "freq_of_diagnosis_of_sepsis_or_bact_patients.xlsx")
