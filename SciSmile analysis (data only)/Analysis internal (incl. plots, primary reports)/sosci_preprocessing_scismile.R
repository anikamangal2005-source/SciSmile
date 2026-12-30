# Script for Processing SoSci Questionnaire Data — SCISMILE
# Version: 2.0
# Date: 2026-08-06
#
# Pipeline: RAW SoSci export  -->  cleaned final dataset (96 participants)
#
# This script:
#   1. Reads the raw SoSci Excel export
#   2. Cleans and applies inclusion rules to define the study sample
#   3. Builds demographics and PHQ-9 / PSQ-30 scores (T1 & T2)
#   4. Adds intervention group (WL/SM/SS from Participant_list) and filter flags
#   5. Exports the final dataset + refreshes filter list files in PROCESSED/
#
# Flags derived from SoSci where possible:
#   Randomization           — PID 101-182 = Randomized; 183-200 = Non-Randomized (PID rule only)
#   Group (WL/SM/SS)        — from Participant_list (intervention assignment, not randomization)
#   Major_event             — SI05 = 1 at T2
#   Other_stress_management — SI10 at T2 (any technique selected)
#
# Non_compliant is NOT in SoSci (app compliance data).
#   Edit PROCESSED/Non_compliant_PIDs.csv to update; script reads it if present.
#
# Filter flexibly in analysis scripts, e.g.:
#   analysis_data <- processed %>%
#     filter(Randomization == "Randomized", Major_event == "No", Non_compliant == "No")
#
# Before running:
#   install.packages(c("dplyr", "tidyr", "readxl", "writexl"))
#   Update input_file when you download a new SoSci export.

#---- Setup -------------------------------------------------------------------
rm(list = ls())
options(scipen = 100, digits = 5)
options(stringsAsFactors = FALSE)

library(dplyr)
library(tidyr)
library(readxl)

#---- Paths -------------------------------------------------------------------
proj_dir   <- "/Users/anikamangal/Desktop/DATA SCISMILE"
sosci_dir  <- file.path(proj_dir, "SOSCI")
proc_dir   <- file.path(proj_dir, "PROCESSED")
demo_dir   <- file.path(proc_dir, "DEMO")
lists_dir  <- proc_dir

# Raw SoSci export — update this path for a new download
input_file <- file.path(sosci_dir, "data_smartphone-studie_2026-06-26_07-02.xlsx")

# Optional: non-compliance list (from app data, not SoSci)
non_compliant_file <- file.path(lists_dir, "Non_compliant_PIDs.csv")

# Intervention group assignment (WL / SM / SS) — source of truth
participant_list_file <- file.path(proj_dir, "Data cleaning", "Participant_list.xlsx")

#---- Inclusion / exclusion rules ---------------------------------------------
VALID_PID_MIN         <- 101L
VALID_PID_MAX         <- 200L
RANDOMIZED_PID_MAX    <- 182L   # PIDs 183-200 were not randomized

# PIDs excluded from the study sample entirely
EXCLUDED_PIDS         <- c(300, 401, 412, 480, 489, 499)

# Default non-compliant PIDs if no external file exists (<80% app compliance)
DEFAULT_NON_COMPLIANT <- c(112, 113, 121, 126, 155, 163, 171, 200)

dir.create(demo_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(lists_dir, recursive = TRUE, showWarnings = FALSE)

#---- Helper functions --------------------------------------------------------
recode_sex <- function(x) {
  dplyr::recode(x, `1` = "Male", `2` = "Female", .default = NA_character_)
}

recode_marital <- function(x) {
  dplyr::recode(
    x,
    `1` = "Single",
    `2` = "Registered partnership",
    `3` = "Married",
    `4` = "Divorced",
    `5` = "Widowed",
    .default = NA_character_
  )
}

recode_education <- function(x) {
  dplyr::recode(
    x,
    `1` = "None",
    `2` = "Compulsory school (9y)",
    `3` = "10th school year",
    `4` = "Vocational training",
    `5` = "Matura",
    `6` = "Vocational matura/FMS",
    `7` = "Higher vocational (HF)",
    `8` = "Bachelor or equivalent",
    `9` = "Master or equivalent",
    `10` = "Other education",
    .default = NA_character_
  )
}

checkbox_selected <- function(x) !is.na(x) & x == 2

mother_tongue <- function(row) {
  labels <- c(
    SZ05_01 = "German", SZ05_02 = "English", SZ05_03 = "French",
    SZ05_05 = "Italian", SZ05_06 = "Spanish", SZ05_04 = "Other"
  )
  selected <- names(labels)[vapply(names(labels), function(col) {
    checkbox_selected(row[[col]])
  }, logical(1))]
  if (length(selected) == 0) return(NA_character_)
  out <- unname(labels[selected])
  if (checkbox_selected(row[["SZ05_04"]]) && !is.na(row[["SZ05_04a"]])) {
    out[out == "Other"] <- paste0("Other (", row[["SZ05_04a"]], ")")
  }
  paste(out, collapse = "; ")
}

ethnicity <- function(row) {
  labels <- c(
    SZ06_01 = "European", SZ06_02 = "Asian",
    SZ06_03 = "Black-African", SZ06_04 = "Other"
  )
  selected <- names(labels)[vapply(names(labels), function(col) {
    checkbox_selected(row[[col]])
  }, logical(1))]
  if (length(selected) == 0) return(NA_character_)
  out <- unname(labels[selected])
  if (checkbox_selected(row[["SZ06_04"]]) && !is.na(row[["SZ06_04a"]])) {
    out[out == "Other"] <- paste0("Other (", row[["SZ06_04a"]], ")")
  }
  paste(out, collapse = "; ")
}

phq_total <- function(row) {
  cols <- paste0("P901_0", 1:9)
  sum(vapply(cols, function(col) {
    val <- row[[col]]
    if (is.na(val)) 0 else val - 1
  }, numeric(1)))
}

psq_total <- function(row) {
  cols <- paste0("PSQ_", 1:30)
  sum(row[cols], na.rm = TRUE)
}

has_other_stress <- function(row) {
  # "Nein, habe ich nicht" selected (SI10_01 = 2) => no other stress management
  if (!is.na(row[["SI10_01"]]) && row[["SI10_01"]] == 2) return(FALSE)
  any(vapply(paste0("SI10_0", 2:6), function(col) {
    checkbox_selected(row[[col]])
  }, logical(1)))
}

other_stress_techniques <- function(row) {
  labels <- c(
    SI10_02 = "Meditation/Yoga", SI10_03 = "Sport",
    SI10_04 = "Psychotherapy", SI10_05 = "Medication/phytopharmaca",
    SI10_06 = "Other"
  )
  techs <- labels[vapply(names(labels), function(col) {
    checkbox_selected(row[[col]])
  }, logical(1))]
  if (length(techs) == 0) return(NA_character_)
  out <- unname(techs)
  if (checkbox_selected(row[["SI10_06"]]) && !is.na(row[["SI10_06a"]])) {
    out[out == "Other"] <- paste0("Other (", row[["SI10_06a"]], ")")
  }
  paste(out, collapse = "; ")
}

#---- 1. Load raw SoSci data --------------------------------------------------
cat("Reading raw data:", input_file, "\n")
raw <- read_excel(input_file, sheet = 1)

# Drop duplicate SoSci header row
raw <- raw %>% filter(CASE != "Interview-Nummer (fortlaufend)")

# Coerce numeric fields
num_cols <- c(
  "CASE", "FINISHED", "LASTPAGE",
  "SD28_01", "SD31_01", "SD32_01", "SD35_01",
  "SZ1", "SZ22", "SZ03", "SZ07", "SI05", "SI10_01",
  paste0("P901_0", 1:9),
  paste0("PSQ_", 1:30),
  paste0("SZ05_0", c(1:4, 5, 6)),
  paste0("SZ06_0", 1:4),
  paste0("SI10_0", 2:6)
)
for (col in num_cols) {
  if (col %in% names(raw)) {
    raw[[col]] <- suppressWarnings(as.numeric(raw[[col]]))
  }
}

# SoSci missing code -> NA
raw <- raw %>% mutate(across(where(is.numeric), ~ na_if(., -9)))

cat("Raw rows loaded:", nrow(raw), "\n")

#---- 2. Define eligible sample from raw data ---------------------------------
# Require: valid PID, finished T1 with full demographics, finished T2

t1_sessions <- raw %>%
  filter(
    QUESTNNR == "T1_Screening",
    FINISHED == 1,
    !is.na(SD31_01),
    SD31_01 >= VALID_PID_MIN,
    SD31_01 <= VALID_PID_MAX,
    !SD31_01 %in% EXCLUDED_PIDS,
    !is.na(SZ1), !is.na(SZ22), !is.na(SZ03), !is.na(SZ07)
  ) %>%
  transmute(PID = as.integer(SD31_01))

t2_sessions <- raw %>%
  filter(
    QUESTNNR == "T2_Follow-Up",
    FINISHED == 1,
    !is.na(SD31_01),
    SD31_01 >= VALID_PID_MIN,
    SD31_01 <= VALID_PID_MAX,
    !SD31_01 %in% EXCLUDED_PIDS
  ) %>%
  transmute(PID = as.integer(SD31_01))

eligible_pids <- intersect(t1_sessions$PID, t2_sessions$PID)
cat("Eligible PIDs (finished T1 + T2, valid PID range):", length(eligible_pids), "\n")

#---- 3. Demographics (from T1) -------------------------------------------------
demo_base <- raw %>%
  filter(
    QUESTNNR == "T1_Screening",
    FINISHED == 1,
    SD31_01 %in% eligible_pids
  )

demographics <- demo_base %>%
  mutate(
    PID = as.integer(SD31_01),
    CASE = as.integer(CASE),
    Age = as.integer(SZ1),
    Sex = recode_sex(SZ22),
    Marital_status = recode_marital(SZ03),
    Education = recode_education(SZ07)
  ) %>%
  rowwise() %>%
  mutate(
    Mother_tongue = mother_tongue(pick(everything())),
    Ethnicity = ethnicity(pick(everything()))
  ) %>%
  ungroup() %>%
  transmute(
    PID, CASE, Age, Sex, Marital_status, Education,
    Mother_tongue, Ethnicity,
    Started = STARTED,
    LastPage = as.integer(LASTPAGE)
  )

#---- 4. PHQ / PSQ scores (T1 & T2) -------------------------------------------
scores_long <- raw %>%
  filter(
    FINISHED == 1,
    QUESTNNR %in% c("T1_Screening", "T2_Follow-Up"),
    SD31_01 %in% eligible_pids
  ) %>%
  mutate(
    PID = as.integer(SD31_01),
    Timepoint = if_else(QUESTNNR == "T1_Screening", "T1", "T2")
  ) %>%
  rowwise() %>%
  mutate(
    PHQ_total = phq_total(pick(everything())),
    PSQ_total = psq_total(pick(everything()))
  ) %>%
  ungroup() %>%
  select(PID, Timepoint, PHQ_total, PSQ_total)

scores_wide <- scores_long %>%
  pivot_wider(
    names_from = Timepoint,
    values_from = c(PHQ_total, PSQ_total),
    names_sep = "_"
  ) %>%
  rename(
    PHQ_T1 = PHQ_total_T1,
    PHQ_T2 = PHQ_total_T2,
    PSQ_T1 = PSQ_total_T1,
    PSQ_T2 = PSQ_total_T2
  )

#---- 5. Filter flags -----------------------------------------------------------
# Randomization (study design rule)
randomization_flag <- function(pid) {
  if (pid <= RANDOMIZED_PID_MAX) "Randomized" else "Non-Randomized"
}

# Major event & other stress (from T2 SoSci items)
t2_flags <- raw %>%
  filter(QUESTNNR == "T2_Follow-Up", FINISHED == 1, SD31_01 %in% eligible_pids) %>%
  mutate(PID = as.integer(SD31_01)) %>%
  rowwise() %>%
  mutate(
    Major_event = if_else(!is.na(SI05) & SI05 == 1, "Yes", "No"),
    Major_event_description = if_else(
      !is.na(SI05) & SI05 == 1, as.character(SI05_01), NA_character_
    ),
    Other_stress_management = if_else(has_other_stress(pick(everything())), "Yes", "No"),
    Techniques = if_else(has_other_stress(pick(everything())), other_stress_techniques(pick(everything())), NA_character_)
  ) %>%
  ungroup() %>%
  select(PID, Major_event, Major_event_description, Other_stress_management, Techniques)

# Non-compliance (external — from app data, not SoSci)
if (file.exists(non_compliant_file)) {
  non_compliant_pids <- read.csv(non_compliant_file)$PID
  cat("Non-compliant PIDs loaded from:", non_compliant_file, "\n")
} else {
  non_compliant_pids <- DEFAULT_NON_COMPLIANT
  cat("Using default non-compliant PIDs (no file found).\n")
}

# Intervention group + compliance tracking from Participant_list (not randomization)
participant_list <- read_excel(participant_list_file, skip = 1) %>%
  transmute(
    PID = as.integer(PID),
    Group = as.character(Group),
    Compliance_list = as.character(Compliance),
    Missing_T2_list = as.character(`Missing data (e.g. T2)`)
  ) %>%
  filter(!is.na(PID))

#---- 6. Merge final dataset ----------------------------------------------------
processed <- demographics %>%
  left_join(scores_wide, by = "PID") %>%
  left_join(t2_flags, by = "PID") %>%
  left_join(participant_list, by = "PID") %>%
  mutate(
    Randomization = vapply(PID, randomization_flag, character(1)),
    Non_compliant = if_else(PID %in% non_compliant_pids, "Yes", "No")
  ) %>%
  arrange(PID) %>%
  select(
    PID, CASE, Age, Sex, Marital_status, Education,
    Mother_tongue, Ethnicity, Group,
    Randomization, Compliance_list, Missing_T2_list,
    Major_event, Major_event_description,
    Non_compliant, Other_stress_management, Techniques,
    PHQ_T1, PHQ_T2, PSQ_T1, PSQ_T2,
    Started, LastPage
  )

#---- 7. Quality checks -------------------------------------------------------
stopifnot(nrow(processed) == length(eligible_pids))
stopifnot(anyDuplicated(processed$PID) == 0)

missing_scores <- processed %>%
  filter(if_any(c(PHQ_T1, PHQ_T2, PSQ_T1, PSQ_T2), is.na))
if (nrow(missing_scores) > 0) {
  warning("Missing PHQ/PSQ scores for PIDs: ",
          paste(missing_scores$PID, collapse = ", "))
}

missing_group <- processed %>% filter(is.na(Group))
if (nrow(missing_group) > 0) {
  stop("Missing Group from Participant_list for PIDs: ",
       paste(missing_group$PID, collapse = ", "))
}

#---- 8. Export final dataset -------------------------------------------------
current_date <- Sys.Date()

csv_out <- file.path(demo_dir, paste0("Demographics_master_", nrow(processed), "_", current_date, ".csv"))
write.csv(processed, csv_out, row.names = FALSE)
write.csv(processed, file.path(demo_dir, "Demographics_master_96.csv"), row.names = FALSE)
write.csv(processed, file.path(proc_dir, paste0("Demographics_master_96_with_scores_", current_date, ".csv")), row.names = FALSE)
save(processed, file = file.path(demo_dir, paste0("processed_scismile_", current_date, ".Rda")))

#---- 9. Refresh filter list files (outputs, not inputs) -----------------------
write.csv(
  processed %>% select(PID, CASE, Age, Sex),
  file.path(lists_dir, "master_PID_list.csv"),
  row.names = FALSE
)
write.csv(
  processed %>% filter(Randomization == "Randomized") %>% select(PID, CASE, Age, Sex),
  file.path(lists_dir, "Randomized.csv"),
  row.names = FALSE
)
write.csv(
  processed %>% filter(Randomization == "Non-Randomized") %>% select(PID, CASE, Age, Sex),
  file.path(lists_dir, "Non-Randomized.csv"),
  row.names = FALSE
)
write.csv(
  processed %>% filter(Major_event == "Yes") %>% select(PID, Major_event, Major_event_description),
  file.path(lists_dir, "Major_event_PIDs.csv"),
  row.names = FALSE
)
write.csv(
  processed %>% filter(Non_compliant == "Yes") %>% select(PID, Non_compliant),
  file.path(lists_dir, "Non_compliant_PIDs.csv"),
  row.names = FALSE
)
write.csv(
  processed %>% filter(Other_stress_management == "Yes") %>% select(PID, Other_stress_management, Techniques),
  file.path(lists_dir, "Other_stress_management_PIDs.csv"),
  row.names = FALSE
)
write.csv(
  processed %>% select(PID, Group, Randomization, Major_event, Non_compliant, Other_stress_management),
  file.path(lists_dir, "master_PID_list_with_flags.csv"),
  row.names = FALSE
)

#---- 10. Summary -------------------------------------------------------------
cat("\n=== Processing complete ===\n")
cat("Final dataset N:", nrow(processed), "\n")
cat("  Waitlist (WL):            ", sum(processed$Group == "WL"), "\n")
cat("  SciMem (SM):              ", sum(processed$Group == "SM"), "\n")
cat("  SciSmile (SS):            ", sum(processed$Group == "SS"), "\n")
cat("  Randomized:               ", sum(processed$Randomization == "Randomized"), "\n")
cat("  Non-Randomized:           ", sum(processed$Randomization == "Non-Randomized"), "\n")
cat("  Major event:              ", sum(processed$Major_event == "Yes"), "\n")
cat("  Non-compliant:            ", sum(processed$Non_compliant == "Yes"), "\n")
cat("  Other stress management:  ", sum(processed$Other_stress_management == "Yes"), "\n")
cat("\nFinal dataset saved:", csv_out, "\n")
cat("Filter list files refreshed in:", lists_dir, "\n")

if (requireNamespace("writexl", quietly = TRUE)) {
  xlsx_out <- file.path(demo_dir, paste0("Demographics_master_", nrow(processed), "_", current_date, ".xlsx"))
  writexl::write_xlsx(
    list(
      All = processed,
      Waitlist = filter(processed, Group == "WL"),
      SciMem = filter(processed, Group == "SM"),
      SciSmile = filter(processed, Group == "SS"),
      Randomized = filter(processed, Randomization == "Randomized"),
      Non_Randomized = filter(processed, Randomization == "Non-Randomized"),
      Major_event = filter(processed, Major_event == "Yes"),
      Non_compliant = filter(processed, Non_compliant == "Yes"),
      Other_stress = filter(processed, Other_stress_management == "Yes")
    ),
    path = xlsx_out
  )
  writexl::write_xlsx(processed, file.path(demo_dir, "Demographics_master_96.xlsx"))
  cat("Excel saved:", xlsx_out, "\n")
}

cat("\nDone.\n")
