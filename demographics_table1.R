# Demographics Table 1 — SCISMILE (WL / SM / SS)
# Model: Demographics_examples.jpg
#   - Continuous: mean (SD)
#   - Categorical: header row + indented levels, n (pct) without "%" sign
#   - Female: single row (female count only)
#
# Input:  PROCESSED/DEMO/Demographics_master_96.csv
# Output: PROCESSED/DEMO/Table1_demographics.html (and .docx if flextable installed)
#
# Before running:
#   install.packages(c("dplyr", "gtsummary", "gt"))
#   Optional (Word export): install.packages(c("flextable", "officer"))

library(dplyr)
library(gtsummary)

proj_dir   <- "/Users/anikamangal/Desktop/DATA SCISMILE"
input_file <- file.path(proj_dir, "PROCESSED", "DEMO", "Demographics_master_96.csv")
out_dir    <- file.path(proj_dir, "PROCESSED", "DEMO")

#---- Filter settings (edit before running) ------------------------------------
# Set TRUE to exclude that group from Table 1.
EXCLUDE_MAJOR_EVENT       <- TRUE    # 5 PIDs: 108, 144, 158, 163, 178
EXCLUDE_NON_COMPLIANT     <- TRUE    # 8 PIDs: 112, 113, 121, 126, 155, 163, 171, 200 (163 also major event)
EXCLUDE_OTHER_STRESS      <- FALSE   # keep participants with other stress management
EXCLUDE_NON_RANDOMIZED    <- TRUE    # PID >= 183
EXCLUDE_PIDS              <- c()

# Mother tongue / ethnicity: flag if option appears in semicolon-separated text
has_option <- function(text, pattern, fixed = TRUE) {
  ifelse(is.na(text), FALSE, grepl(pattern, text, fixed = fixed))
}

dat <- read.csv(input_file, stringsAsFactors = FALSE)

n_start <- nrow(dat)

if (EXCLUDE_MAJOR_EVENT) {
  dat <- dat %>% filter(Major_event == "No")
}
if (EXCLUDE_NON_COMPLIANT) {
  dat <- dat %>% filter(Non_compliant == "No")
}
if (EXCLUDE_OTHER_STRESS) {
  dat <- dat %>% filter(Other_stress_management == "No")
}
if (EXCLUDE_NON_RANDOMIZED) {
  dat <- dat %>% filter(Randomization == "Randomized")
}
if (length(EXCLUDE_PIDS) > 0) {
  dat <- dat %>% filter(!PID %in% EXCLUDE_PIDS)
}

cat("Table 1 sample:", nrow(dat), "of", n_start, "participants\n")
if (nrow(dat) == 0) stop("No participants left after filters — check EXCLUDE_* settings.")

dat <- dat %>%
  mutate(
    Group = factor(
      Group,
      levels = c("WL", "SM", "SS"),
      labels = c("Waitlist (WL)", "SciMem (SM)", "SciSmile (SS)")
    ),

    # Female only — like example table (one row, not Male/Female breakdown)
    Female = factor(
      ifelse(Sex == "Female", "Yes", "No"),
      levels = c("No", "Yes")
    ),

    # Education — 5 SoSci levels present in this sample
    Education = factor(
      Education,
      levels = c(
        "Matura",
        "Bachelor or equivalent",
        "Vocational matura/FMS",
        "Master or equivalent",
        "Vocational training"
      )
    ),

    # Marital status — all SoSci levels
    Marital_status = factor(
      Marital_status,
      levels = c(
        "Single", "Registered partnership", "Married", "Divorced", "Widowed"
      )
    ),

    # Mother tongue — one row per SoSci option (multi-select; may sum >100%)
    MT_German  = factor(has_option(Mother_tongue, "German") | Mother_tongue == "German",
                        levels = c(FALSE, TRUE), labels = c("No", "Yes")),
    MT_English = factor(has_option(Mother_tongue, "English"), levels = c(FALSE, TRUE),
                        labels = c("No", "Yes")),
    MT_French  = factor(has_option(Mother_tongue, "French"), levels = c(FALSE, TRUE),
                        labels = c("No", "Yes")),
    MT_Italian = factor(has_option(Mother_tongue, "Italian"), levels = c(FALSE, TRUE),
                        labels = c("No", "Yes")),
    MT_Spanish = factor(has_option(Mother_tongue, "Spanish"), levels = c(FALSE, TRUE),
                        labels = c("No", "Yes")),
    MT_Other   = factor(has_option(Mother_tongue, "Other") | grepl("Other \\(", Mother_tongue),
                        levels = c(FALSE, TRUE), labels = c("No", "Yes")),

    # Ethnicity — one row per SoSci option (multi-select)
    ETH_European     = factor(has_option(Ethnicity, "European"),
                              levels = c(FALSE, TRUE), labels = c("No", "Yes")),
    ETH_Asian        = factor(has_option(Ethnicity, "Asian"),
                              levels = c(FALSE, TRUE), labels = c("No", "Yes")),
    ETH_BlackAfrican = factor(has_option(Ethnicity, "Black-African"),
                              levels = c(FALSE, TRUE), labels = c("No", "Yes")),
    ETH_Other        = factor(has_option(Ethnicity, "Other") | grepl("Other \\(", Ethnicity),
                              levels = c(FALSE, TRUE), labels = c("No", "Yes"))
  )

# Variables shown as dichotomous Yes-rows only (example: Female, No. [%])
dichot_vars <- c(
  "Female",
  "MT_German", "MT_English", "MT_French", "MT_Italian", "MT_Spanish", "MT_Other",
  "ETH_European", "ETH_Asian", "ETH_BlackAfrican", "ETH_Other"
)

# Insert an empty section header row (like Education, No. [%]) before sub-levels
insert_section_header <- function(tbl, before_label, header_text) {
  modify_table_body(
    tbl,
    ~ {
      idx <- which(.x$label == before_label)[1]
      if (is.na(idx)) {
        return(.x)
      }
      header_row <- .x[idx, , drop = FALSE]
      header_row$row_type <- "label"
      header_row$variable <- paste0("header_", gsub("[^a-zA-Z0-9]", "_", header_text))
      header_row$var_label <- header_text
      header_row$label <- header_text
      stat_cols <- grep("^stat_", names(.x), value = TRUE)
      header_row[stat_cols] <- NA_character_
      dplyr::bind_rows(
        .x[seq_len(idx - 1), , drop = FALSE],
        header_row,
        .x[idx:nrow(.x), , drop = FALSE]
      )
    }
  )
}

table1 <- dat %>%
  select(
    Group, Age, Female,
    Education, Marital_status,
    MT_German, MT_English, MT_French, MT_Italian, MT_Spanish, MT_Other,
    ETH_European, ETH_Asian, ETH_BlackAfrican, ETH_Other,
    PHQ_T1, PSQ_T1
  ) %>%
  tbl_summary(
    by = Group,
    type = list(all_of(dichot_vars) ~ "dichotomous"),
    value = list(all_of(dichot_vars) ~ "Yes"),
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p})"
    ),
    digits = list(
      all_continuous() ~ 2,
      all_categorical() ~ c(0, 2)
    ),
    label = list(
      Age ~ "Age, mean (SD), y",
      Female ~ "Female, No. (%)",
      Education ~ "Education, No. (%)",
      Marital_status ~ "Marital status, No. (%)",
      MT_German ~ "    German",
      MT_English ~ "    English",
      MT_French ~ "    French",
      MT_Italian ~ "    Italian",
      MT_Spanish ~ "    Spanish",
      MT_Other ~ "    Other",
      ETH_European ~ "    European",
      ETH_Asian ~ "    Asian",
      ETH_BlackAfrican ~ "    Black-African",
      ETH_Other ~ "    Other",
      PHQ_T1 ~ "PHQ-9, mean (SD)",
      PSQ_T1 ~ "PSQ-30, mean (SD)"
    ),
    missing = "no"
  ) %>%
  add_overall(last = TRUE) %>%
  insert_section_header("    German", "Mother tongue, No. (%)") %>%
  insert_section_header("    European", "Ethnicity, No. (%)") %>%
  modify_caption("**Table 1. Demographic and Baseline Characteristics**") %>%
  modify_header(label ~ "**Measure**") %>%
  modify_footnote(
    abbreviation = TRUE,
    footnote = "Mother tongue and ethnicity: participants could select multiple options."
  )

print(table1)

html_out <- file.path(out_dir, "Table1_demographics.html")
table1 %>% as_gt() %>% gt::gtsave(html_out)
cat("Saved:", html_out, "\n")

if (requireNamespace("flextable", quietly = TRUE) &&
    requireNamespace("officer", quietly = TRUE)) {
  docx_out <- file.path(out_dir, "Table1_demographics.docx")
  table1 %>%
    as_flex_table() %>%
    flextable::save_as_docx(path = docx_out)
  cat("Saved:", docx_out, "\n")
} else {
  cat("Install flextable + officer for Word export.\n")
}
