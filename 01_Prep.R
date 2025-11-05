t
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
