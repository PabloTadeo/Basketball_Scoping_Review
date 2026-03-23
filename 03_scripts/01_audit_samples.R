###############################################################################
# 01_audit_samples.R — PRISMA-ScR Quality Audit Sampling
# -------------------------------------------------------
# Generates stratified random samples for human QA of automated screening.
# Outputs: 04_audit_QA/audit_INCLUDE_75.csv, audit_MAYBE_75.csv,
#          audit_EXCLUDE_no_basketball_75.csv, audit_instructions.md
###############################################################################

library(tidyverse)
library(stringr)
library(janitor)
library(readr)

source(file.path("03_scripts", "project_paths.R"))
assert_project_root()
ensure_dirs(PATH)

set.seed(2025)

cat("============================================================\n")
cat("  01_audit_samples.R — PRISMA-ScR Quality Audit Sampling\n")
cat("============================================================\n\n")

# ===========================================================================
# 1. READ INPUTS
# ===========================================================================
f_include <- file.path(PATH$screening_outputs, "basket_screened_INCLUDE.csv")
f_maybe   <- file.path(PATH$screening_outputs, "basket_screened_MAYBE.csv")
f_exclude <- file.path(PATH$screening_outputs, "basket_screened_EXCLUDE.csv")

for (f in c(f_include, f_maybe, f_exclude)) {
  if (!file.exists(f)) stop("Missing input: ", f, " — run screening_script.R first.")
}

df_include <- read_csv(f_include, show_col_types = FALSE)
df_maybe   <- read_csv(f_maybe,   show_col_types = FALSE)
df_exclude <- read_csv(f_exclude, show_col_types = FALSE)

cat("Records loaded — INCLUDE:", nrow(df_include),
    "| MAYBE:", nrow(df_maybe),
    "| EXCLUDE:", nrow(df_exclude), "\n\n")

# ===========================================================================
# 2. DEFINE AUDIT COLUMNS
# ===========================================================================
audit_cols <- c("label", "type", "year", "language", "title", "abstract",
                "keywords", "doi", "url", "screen_decision",
                "exclusion_reason", "maybe_reason", "domain_count",
                "basketball_flag", "domain_wearables", "domain_neuromuscular",
                "domain_ai", "domain_vr", "domain_markerless",
                "review_flag", "context_flag", "outcome_flag")

safe_select <- function(df, cols) {
  # Ensure all desired columns exist; create NA for missing ones
  for (col in cols) {
    if (!col %in% colnames(df)) {
      df[[col]] <- NA
    }
  }
  df %>% select(all_of(cols))
}

# ===========================================================================
# 3. SAMPLING FUNCTION
# ===========================================================================
sample_audit <- function(df, n_target, seed_offset = 0) {
  set.seed(2025 + seed_offset)
  n_avail <- nrow(df)
  n_sample <- min(n_target, n_avail)
  if (n_avail < n_target) {
    cat("  WARNING: Only", n_avail, "records available (target:", n_target, ")\n")
  }
  df %>%
    slice_sample(n = n_sample) %>%
    distinct(label, .keep_all = TRUE)
}

# ===========================================================================
# 4. DRAW SAMPLES
# ===========================================================================
cat("--- Sampling ---\n")

# 4a. INCLUDE sample (75)
audit_include <- df_include %>%
  sample_audit(75, seed_offset = 1) %>%
  safe_select(audit_cols)
cat("  INCLUDE sample:", nrow(audit_include), "rows\n")

# 4b. MAYBE sample (75)
audit_maybe <- df_maybe %>%
  sample_audit(75, seed_offset = 2) %>%
  safe_select(audit_cols)
cat("  MAYBE sample  :", nrow(audit_maybe), "rows\n")

# 4c. EXCLUDE — "No basketball population detected" (75)
# Find records with that exact exclusion reason; fallback to closest match
no_bball_exact <- df_exclude %>%
  filter(exclusion_reason == "No basketball population detected")

if (nrow(no_bball_exact) >= 5) {
  cat("  EXCLUDE 'No basketball' pool:", nrow(no_bball_exact), "records\n")
  audit_exclude <- no_bball_exact %>%
    sample_audit(75, seed_offset = 3) %>%
    safe_select(audit_cols)
} else {
  # Fallback: try regex match
  no_bball_regex <- df_exclude %>%
    filter(str_detect(str_to_lower(coalesce(exclusion_reason, "")),
                      "no basketball|basketball.*not detected|population"))
  if (nrow(no_bball_regex) >= 5) {
    cat("  EXCLUDE fallback (regex 'no basketball'):", nrow(no_bball_regex), "records\n")
    audit_exclude <- no_bball_regex %>%
      sample_audit(75, seed_offset = 3) %>%
      safe_select(audit_cols)
  } else {
    cat("  EXCLUDE fallback: using all EXCLUDE records (no basketball subset too small)\n")
    audit_exclude <- df_exclude %>%
      sample_audit(75, seed_offset = 3) %>%
      safe_select(audit_cols)
  }
}
cat("  EXCLUDE sample:", nrow(audit_exclude), "rows\n")

# ===========================================================================
# 5. ADD HUMAN REVIEW COLUMNS
# ===========================================================================
add_review_cols <- function(df) {
  df %>%
    mutate(
      human_decision = NA_character_,
      human_reason   = NA_character_,
      reviewer_initials = NA_character_,
      review_date    = NA_character_
    )
}

audit_include <- add_review_cols(audit_include)
audit_maybe   <- add_review_cols(audit_maybe)
audit_exclude <- add_review_cols(audit_exclude)

# ===========================================================================
# 6. EXPORT CSVs
# ===========================================================================
write_csv(audit_include, file.path(PATH$audit, "audit_INCLUDE_75.csv"))
write_csv(audit_maybe,   file.path(PATH$audit, "audit_MAYBE_75.csv"))
write_csv(audit_exclude, file.path(PATH$audit, "audit_EXCLUDE_no_basketball_75.csv"))

cat("\nCSVs exported to", PATH$audit, "\n")

# ===========================================================================
# 7. VALIDATION
# ===========================================================================
cat("\n--- Validation ---\n")
cat("  audit_INCLUDE_75.csv         :", nrow(audit_include), "rows |",
    n_distinct(audit_include$label), "unique labels\n")
cat("  audit_MAYBE_75.csv           :", nrow(audit_maybe), "rows |",
    n_distinct(audit_maybe$label), "unique labels\n")
cat("  audit_EXCLUDE_no_basketball  :", nrow(audit_exclude), "rows |",
    n_distinct(audit_exclude$label), "unique labels\n")

# Cross-check: no overlap between samples
all_labels <- c(audit_include$label, audit_maybe$label, audit_exclude$label)
dupes <- sum(duplicated(all_labels))
cat("  Cross-sample duplicates      :", dupes,
    ifelse(dupes == 0, "(OK — no overlap)", "(WARNING: overlapping labels)"), "\n")

# ===========================================================================
# 8. AUDIT INSTRUCTIONS MARKDOWN
# ===========================================================================
instructions <- c(
  "# Audit Instructions — Screening Quality Assurance",
  "",
  paste0("**Date generated:** ", Sys.Date()),
  paste0("**Seed:** 2025 (reproducible)"),
  "",
  "---",
  "",
  "## 1. Purpose",
  "",
  "This audit evaluates the accuracy of the automated title/abstract screening",
  "by having a human reviewer independently classify a random sample of records.",
  "The goal is to estimate **false inclusion** and **false exclusion** rates,",
  "consistent with PRISMA-ScR reporting requirements.",
  "",
  "## 2. Files to Review",
  "",
  "| File | N | Source pool |",
  "|------|---|-------------|",
  sprintf("| `audit_INCLUDE_75.csv` | %d | Records classified as INCLUDE |", nrow(audit_include)),
  sprintf("| `audit_MAYBE_75.csv` | %d | Records classified as MAYBE |", nrow(audit_maybe)),
  sprintf("| `audit_EXCLUDE_no_basketball_75.csv` | %d | Records excluded for 'No basketball population' |", nrow(audit_exclude)),
  "",
  "## 3. Review Procedure",
  "",
  "For **each record** in each CSV file:",
  "",
  "1. Read the `title`, `abstract`, and `keywords` columns.",
  "2. Apply the PCC criteria below to make an independent decision.",
  "3. Fill in the following columns:",
  "   - **`human_decision`**: `INCLUDE`, `MAYBE`, or `EXCLUDE`",
  "   - **`human_reason`**: Brief free-text reason (e.g., 'no S&C outcome', 'VR training protocol')",
  "   - **`reviewer_initials`**: Your initials",
  "   - **`review_date`**: Date of review (YYYY-MM-DD)",
  "",
  "## 4. PCC Criteria Checklist",
  "",
  "### Population",
  "- [ ] Study involves basketball players (any level: elite, collegiate, amateur, youth)?",
  "- [ ] NOT animal models, purely computational simulations?",
  "",
  "### Concept (at least 1 domain required)",
  "- [ ] Wearables / athlete monitoring?",
  "- [ ] Neuromuscular training innovations (flywheel, plyometrics, VBT)?",
  "- [ ] AI-driven conditioning / data-driven training?",
  "- [ ] VR / AR / MR skill training?",
  "- [ ] Markerless motion capture / advanced biomechanics?",
  "",
  "### Context",
  "- [ ] Applied training, competition, rehab, lab, or court/field protocol?",
  "- [ ] NOT purely sociological, fan engagement, or epidemiological without S&C component?",
  "",
  "### Design",
  "- [ ] Empirical study (RCT, quasi, cross-sectional, cohort, technical validation)?",
  "- [ ] NOT review, editorial, patent, opinion, commentary?",
  "- [ ] Sample n >= 5 (or not stated explicitly)?",
  "- [ ] Published January 2021 to May 2025?",
  "",
  "### Outcomes",
  "- [ ] Quantitative performance, workload, neuromuscular, biomechanical, injury-risk, or validity metrics?",
  "- [ ] NOT outcomes only psychological, tactical, or fan engagement without S&C link?",
  "",
  "## 5. Decision Rules",
  "",
  "- **INCLUDE**: Clearly meets ALL PCC criteria based on title/abstract/keywords.",
  "- **MAYBE**: Cannot verify one or more criteria from title/abstract alone (needs full text).",
  "- **EXCLUDE**: Clearly fails at least one PCC criterion.",
  "",
  "## 6. Calculating Error Rates",
  "",
  "After completing all 3 audit files, compute:",
  "",
  "```",
  "# For audit_INCLUDE_75.csv:",
  "False Include Rate = (records where human_decision != 'INCLUDE') / N_sample",
  "",
  "# For audit_EXCLUDE_no_basketball_75.csv:",
  "False Exclude Rate = (records where human_decision != 'EXCLUDE') / N_sample",
  "",
  "# For audit_MAYBE_75.csv:",
  "MAYBE Reclassification Rate = (records resolved to INCLUDE or EXCLUDE) / N_sample",
  "",
  "# Overall agreement (Cohen's kappa recommended):",
  "# Use R: irr::kappa2() or psych::cohen.kappa() after coding",
  "```",
  "",
  "## 7. Acceptable Thresholds (PRISMA-ScR guidance)",
  "",
  "| Metric | Acceptable | Action if exceeded |",
  "|--------|------------|-------------------|",
  "| False Include Rate | < 5% | Review INCLUDE criteria specificity |",
  "| False Exclude Rate | < 3% | Review EXCLUDE criteria sensitivity |",
  "| Cohen's kappa | > 0.80 | Substantial agreement |",
  "",
  "## 8. After Audit",
  "",
  "1. Save completed CSVs with human columns filled in.",
  "2. Calculate error rates using formulas above.",
  "3. If error rates exceed thresholds, refine regex rules in `02_regex_refinement_diagnostics.R`.",
  "4. Document inter-rater disagreements for PRISMA-ScR reporting.",
  "",
  "---",
  "",
  "*Generated by 01_audit_samples.R*"
)

writeLines(instructions, file.path(PATH$audit, "audit_instructions.md"))
cat("\naudit_instructions.md exported to", PATH$audit, "\n")

# ===========================================================================
# RUN SUMMARY
# ===========================================================================
cat("\n============ RUN SUMMARY ============\n")
cat("  Input INCLUDE pool      :", nrow(df_include), "\n")
cat("  Input MAYBE pool        :", nrow(df_maybe), "\n")
cat("  Input EXCLUDE pool      :", nrow(df_exclude), "\n")
cat("  EXCLUDE 'No basketball' :", nrow(no_bball_exact), "\n")
cat("  ---\n")
cat("  Audit INCLUDE sample    :", nrow(audit_include), "\n")
cat("  Audit MAYBE sample      :", nrow(audit_maybe), "\n")
cat("  Audit EXCLUDE sample    :", nrow(audit_exclude), "\n")
cat("  Cross-sample duplicates :", dupes, "\n")
cat("  ---\n")
cat("  Files written:\n")
cat("   ", file.path(PATH$audit, "audit_INCLUDE_75.csv"), "\n")
cat("   ", file.path(PATH$audit, "audit_MAYBE_75.csv"), "\n")
cat("   ", file.path(PATH$audit, "audit_EXCLUDE_no_basketball_75.csv"), "\n")
cat("   ", file.path(PATH$audit, "audit_instructions.md"), "\n")
cat("=====================================\n")
cat("Done.\n")
