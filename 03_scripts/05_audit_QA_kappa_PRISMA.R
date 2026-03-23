###############################################################################
# 05_audit_QA_kappa_PRISMA.R — Audit QA, Cohen's kappa & PRISMA-Ready Report
# -----------------------------------------------------------------------
# Merges human audit files, computes confusion matrices, kappa, sensitivity,
# specificity, false-exclude/include rates, and generates PRISMA-ready
# documentation plus a full-text screening template.
#
# Inputs:  04_audit_QA/audit_INCLUDE_75.csv, audit_MAYBE_75.csv,
#          audit_EXCLUDE_no_basketball_75.csv
#          05_maybe_triage/basket_MAYBE_triaged.csv (or screening fallback)
#
# Outputs: 04_audit_QA/audit_QA_merged.csv, audit_confusion_algo_vs_r1.csv,
#          audit_confusion_r1_vs_r2.csv (if R2 exists),
#          audit_metrics_summary.csv, audit_QA_report.md
#          06_fulltext/fulltext_screening_template.csv,
#          fulltext_exclusion_vocab.md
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
cat("  05_audit_QA_kappa_PRISMA.R — Audit QA & Kappa Report\n")
cat("============================================================\n\n")

# ===========================================================================
# 1. READ AUDIT FILES
# ===========================================================================
f_inc <- file.path(PATH$audit, "audit_INCLUDE_75.csv")
f_may <- file.path(PATH$audit, "audit_MAYBE_75.csv")
f_exc <- file.path(PATH$audit, "audit_EXCLUDE_no_basketball_75.csv")

files_exist <- c(
  INCLUDE = file.exists(f_inc),
  MAYBE   = file.exists(f_may),
  EXCLUDE = file.exists(f_exc)
)

if (!all(files_exist)) {
  missing <- names(files_exist)[!files_exist]
  stop("Missing audit files: ", paste(missing, collapse = ", "),
       "\n  Run 01_audit_samples.R first.")
}

df_inc <- read_csv(f_inc, show_col_types = FALSE) %>% mutate(.source_file = "INCLUDE")
df_may <- read_csv(f_may, show_col_types = FALSE) %>% mutate(.source_file = "MAYBE")
df_exc <- read_csv(f_exc, show_col_types = FALSE) %>% mutate(.source_file = "EXCLUDE")

cat("  Audit INCLUDE:", nrow(df_inc), "rows\n")
cat("  Audit MAYBE  :", nrow(df_may), "rows\n")
cat("  Audit EXCLUDE:", nrow(df_exc), "rows\n")

# ===========================================================================
# 2. MERGE & NORMALISE
# ===========================================================================
# Harmonise column names across files before binding
all_cols <- union(union(colnames(df_inc), colnames(df_may)), colnames(df_exc))

pad_cols <- function(df, target_cols) {
  for (col in target_cols) {
    if (!col %in% colnames(df)) df[[col]] <- NA
  }
  df %>% select(all_of(target_cols))
}

df_audit <- bind_rows(
  pad_cols(df_inc, all_cols),
  pad_cols(df_may, all_cols),
  pad_cols(df_exc, all_cols)
)

cat("  Merged total :", nrow(df_audit), "rows\n\n")

# --- Ensure screen_decision exists ----------------------------------------
if (!"screen_decision" %in% colnames(df_audit)) {
  cat("  WARNING: screen_decision not found. Inferring from source file.\n")
  df_audit <- df_audit %>%
    mutate(screen_decision = .source_file)
}

# --- Detect reviewer columns (flexible naming) ----------------------------
# Support: human_decision, human_decision_r1, human_decision_r2
detect_reviewer_col <- function(df, patterns) {
  for (p in patterns) {
    matches <- colnames(df)[str_detect(colnames(df), regex(p, ignore_case = TRUE))]
    if (length(matches) > 0) return(matches[1])
  }
  return(NA_character_)
}

r1_col <- detect_reviewer_col(df_audit, c("^human_decision_r1$", "^human_decision$"))
r2_col <- detect_reviewer_col(df_audit, c("^human_decision_r2$"))

r1_reason_col <- detect_reviewer_col(df_audit, c("^human_reason_r1$", "^human_reason$"))
r2_reason_col <- detect_reviewer_col(df_audit, c("^human_reason_r2$"))

has_r1 <- !is.na(r1_col)
has_r2 <- !is.na(r2_col)

cat("  Reviewer 1 column:", ifelse(has_r1, r1_col, "NOT FOUND"), "\n")
cat("  Reviewer 2 column:", ifelse(has_r2, r2_col, "NOT FOUND"), "\n\n")

# --- Normalise reviewer decisions -----------------------------------------
normalise_decision <- function(x) {
  cleaned <- x %>%
    str_trim() %>%
    str_to_upper() %>%
    str_replace_all("[^A-Z]", "")
  ifelse(cleaned %in% c("INCLUDE", "MAYBE", "EXCLUDE"), cleaned, NA_character_)
}

if (has_r1) {
  df_audit$r1_decision <- normalise_decision(df_audit[[r1_col]])
} else {
  df_audit$r1_decision <- NA_character_
}

if (has_r2) {
  df_audit$r2_decision <- normalise_decision(df_audit[[r2_col]])
} else {
  df_audit$r2_decision <- NA_character_
}

df_audit$algo_decision <- normalise_decision(df_audit$screen_decision)

# --- Copy reason columns to standardised names ----------------------------
if (!is.na(r1_reason_col)) {
  df_audit$r1_reason <- df_audit[[r1_reason_col]]
} else {
  df_audit$r1_reason <- NA_character_
}

if (!is.na(r2_reason_col)) {
  df_audit$r2_reason <- df_audit[[r2_reason_col]]
} else {
  df_audit$r2_reason <- NA_character_
}

# ===========================================================================
# 3. COMPLETENESS CHECK
# ===========================================================================
n_total     <- nrow(df_audit)
n_expected  <- 225
n_r1_filled <- sum(!is.na(df_audit$r1_decision))
n_r2_filled <- sum(!is.na(df_audit$r2_decision))

r1_complete <- n_r1_filled > 0
r2_complete <- n_r2_filled > 0

cat("--- Completeness ---\n")
cat("  Total audit records :", n_total, "(expected:", n_expected, ")\n")
cat("  R1 decisions filled :", n_r1_filled, "/", n_total, "\n")
cat("  R2 decisions filled :", n_r2_filled, "/", n_total, "\n")

per_file_completeness <- df_audit %>%
  group_by(.source_file) %>%
  summarise(
    n = n(),
    r1_filled = sum(!is.na(r1_decision)),
    r2_filled = sum(!is.na(r2_decision)),
    .groups = "drop"
  )
cat("\n  Per-file completeness:\n")
print(as.data.frame(per_file_completeness), row.names = FALSE)
cat("\n")

# ===========================================================================
# 4. COHEN'S KAPPA — MANUAL IMPLEMENTATION (no package dependency)
# ===========================================================================
# Cohen's kappa for two categorical vectors with matching factor levels
cohens_kappa_manual <- function(rater1, rater2, levels = NULL) {
  # Remove pairs where either is NA
  valid <- !is.na(rater1) & !is.na(rater2)
  r1 <- rater1[valid]
  r2 <- rater2[valid]
  n  <- length(r1)

  if (n < 2) {
    return(list(kappa = NA_real_, n = n, po = NA_real_, pe = NA_real_,
                interpretation = "Insufficient data"))
  }

  if (is.null(levels)) levels <- sort(unique(c(r1, r2)))
  r1 <- factor(r1, levels = levels)
  r2 <- factor(r2, levels = levels)

  cm <- table(r1, r2)
  po <- sum(diag(cm)) / n   # Observed agreement
  # Expected agreement
  pe <- sum((rowSums(cm) / n) * (colSums(cm) / n))

  if (pe == 1) {
    kappa_val <- 1
  } else {
    kappa_val <- (po - pe) / (1 - pe)
  }

  interp <- case_when(
    kappa_val > 0.80  ~ "Almost perfect",
    kappa_val > 0.60  ~ "Substantial",
    kappa_val > 0.40  ~ "Moderate",
    kappa_val > 0.20  ~ "Fair",
    kappa_val > 0.00  ~ "Slight",
    TRUE              ~ "Poor/No agreement"
  )

  list(kappa = round(kappa_val, 4), n = n, po = round(po, 4),
       pe = round(pe, 4), interpretation = interp)
}

# Also try using irr or psych if available
compute_kappa <- function(r1, r2, levels = NULL) {
  # Attempt irr::kappa2 first
  if (requireNamespace("irr", quietly = TRUE)) {
    valid <- !is.na(r1) & !is.na(r2)
    if (sum(valid) >= 2) {
      mat <- cbind(as.numeric(factor(r1[valid], levels = levels)),
                   as.numeric(factor(r2[valid], levels = levels)))
      tryCatch({
        res <- irr::kappa2(mat, weight = "unweighted")
        manual <- cohens_kappa_manual(r1, r2, levels)
        return(list(kappa = round(res$value, 4), n = manual$n,
                    po = manual$po, pe = manual$pe,
                    interpretation = manual$interpretation,
                    method = "irr::kappa2"))
      }, error = function(e) NULL)
    }
  }

  # Attempt psych::cohen.kappa
  if (requireNamespace("psych", quietly = TRUE)) {
    valid <- !is.na(r1) & !is.na(r2)
    if (sum(valid) >= 2) {
      mat <- table(factor(r1[valid], levels = levels),
                   factor(r2[valid], levels = levels))
      tryCatch({
        res <- psych::cohen.kappa(mat)
        manual <- cohens_kappa_manual(r1, r2, levels)
        return(list(kappa = round(res$kappa, 4), n = manual$n,
                    po = manual$po, pe = manual$pe,
                    interpretation = manual$interpretation,
                    method = "psych::cohen.kappa"))
      }, error = function(e) NULL)
    }
  }

  # Fallback: manual
  res <- cohens_kappa_manual(r1, r2, levels)
  res$method <- "manual (base R)"
  res
}

# ===========================================================================
# 5. CONFUSION MATRIX BUILDER
# ===========================================================================
build_confusion <- function(actual, predicted, levels = c("INCLUDE", "MAYBE", "EXCLUDE")) {
  valid <- !is.na(actual) & !is.na(predicted)
  a <- factor(actual[valid],    levels = levels)
  p <- factor(predicted[valid], levels = levels)
  cm <- table(Actual = a, Predicted = p)
  as.data.frame.matrix(cm)
}

# Binary metrics (INCLUDE as positive vs rest)
binary_metrics <- function(actual, predicted) {
  valid <- !is.na(actual) & !is.na(predicted)
  a <- actual[valid]
  p <- predicted[valid]

  tp <- sum(a == "INCLUDE" & p == "INCLUDE")
  fp <- sum(a != "INCLUDE" & p == "INCLUDE")
  fn <- sum(a == "INCLUDE" & p != "INCLUDE")
  tn <- sum(a != "INCLUDE" & p != "INCLUDE")

  n <- tp + fp + fn + tn
  accuracy    <- if (n > 0) round((tp + tn) / n, 4) else NA
  sensitivity <- if ((tp + fn) > 0) round(tp / (tp + fn), 4) else NA
  specificity <- if ((tn + fp) > 0) round(tn / (tn + fp), 4) else NA
  ppv         <- if ((tp + fp) > 0) round(tp / (tp + fp), 4) else NA
  npv         <- if ((tn + fn) > 0) round(tn / (tn + fn), 4) else NA

  # False excludes/includes (most critical for PRISMA)
  false_excludes <- sum(a == "INCLUDE" & p == "EXCLUDE")
  false_includes <- sum(a == "EXCLUDE" & p == "INCLUDE")

  tibble(
    metric = c("N", "TP", "FP", "FN", "TN",
               "Accuracy", "Sensitivity (Recall)", "Specificity",
               "PPV (Precision)", "NPV",
               "False Excludes (human=INCLUDE, algo=EXCLUDE)",
               "False Includes (human=EXCLUDE, algo=INCLUDE)"),
    value = c(n, tp, fp, fn, tn,
              accuracy, sensitivity, specificity, ppv, npv,
              false_excludes, false_includes)
  )
}

# Macro-F1 for 3 classes
macro_f1 <- function(actual, predicted, levels = c("INCLUDE", "MAYBE", "EXCLUDE")) {
  valid <- !is.na(actual) & !is.na(predicted)
  a <- actual[valid]
  p <- predicted[valid]

  f1s <- map_dbl(levels, function(cls) {
    tp <- sum(a == cls & p == cls)
    fp <- sum(a != cls & p == cls)
    fn <- sum(a == cls & p != cls)
    prec <- if ((tp + fp) > 0) tp / (tp + fp) else 0
    rec  <- if ((tp + fn) > 0) tp / (tp + fn) else 0
    if (prec + rec > 0) 2 * prec * rec / (prec + rec) else 0
  })

  round(mean(f1s), 4)
}

# ===========================================================================
# 6. COMPUTE ALL METRICS
# ===========================================================================
decision_levels <- c("INCLUDE", "MAYBE", "EXCLUDE")
metrics_list <- list()

# --- 6a. Algorithm vs R1 --------------------------------------------------
cat("--- Computing metrics: Algorithm vs R1 ---\n")
if (r1_complete) {
  cm_algo_r1 <- build_confusion(
    actual    = df_audit$r1_decision,
    predicted = df_audit$algo_decision,
    levels    = decision_levels
  )
  cat("  Confusion matrix (rows=Human R1, cols=Algorithm):\n")
  print(cm_algo_r1)

  kappa_algo_r1 <- compute_kappa(
    df_audit$r1_decision, df_audit$algo_decision, decision_levels
  )
  cat(sprintf("  kappa (Algo vs R1): %.4f (%s) [method: %s]\n",
              kappa_algo_r1$kappa, kappa_algo_r1$interpretation, kappa_algo_r1$method))

  bin_algo_r1 <- binary_metrics(
    actual    = df_audit$r1_decision,
    predicted = df_audit$algo_decision
  )
  mf1_algo_r1 <- macro_f1(df_audit$r1_decision, df_audit$algo_decision)

  metrics_list$algo_vs_r1 <- bind_rows(
    bin_algo_r1,
    tibble(metric = "Macro-F1", value = mf1_algo_r1),
    tibble(metric = "Cohen's kappa", value = kappa_algo_r1$kappa),
    tibble(metric = "Kappa interpretation", value = NA_real_)
  ) %>%
    mutate(comparison = "Algorithm vs R1")

  write_csv(cm_algo_r1 %>% rownames_to_column("Human_R1"),
            file.path(PATH$audit, "audit_confusion_algo_vs_r1.csv"))
  cat("  audit_confusion_algo_vs_r1.csv exported.\n")
} else {
  cat("  SKIPPED: No R1 decisions available.\n")
  cm_algo_r1     <- NULL
  kappa_algo_r1  <- list(kappa = NA, interpretation = "No data", method = "N/A",
                         n = 0, po = NA, pe = NA)
  metrics_list$algo_vs_r1 <- tibble(
    metric = "Status", value = NA_real_, comparison = "Algorithm vs R1"
  )
}

# --- 6b. Algorithm vs R2 --------------------------------------------------
cat("\n--- Computing metrics: Algorithm vs R2 ---\n")
if (r2_complete) {
  cm_algo_r2 <- build_confusion(
    actual    = df_audit$r2_decision,
    predicted = df_audit$algo_decision,
    levels    = decision_levels
  )
  kappa_algo_r2 <- compute_kappa(
    df_audit$r2_decision, df_audit$algo_decision, decision_levels
  )
  cat(sprintf("  kappa (Algo vs R2): %.4f (%s)\n",
              kappa_algo_r2$kappa, kappa_algo_r2$interpretation))

  bin_algo_r2 <- binary_metrics(
    actual    = df_audit$r2_decision,
    predicted = df_audit$algo_decision
  )
  mf1_algo_r2 <- macro_f1(df_audit$r2_decision, df_audit$algo_decision)

  metrics_list$algo_vs_r2 <- bind_rows(
    bin_algo_r2,
    tibble(metric = "Macro-F1", value = mf1_algo_r2),
    tibble(metric = "Cohen's kappa", value = kappa_algo_r2$kappa)
  ) %>%
    mutate(comparison = "Algorithm vs R2")
} else {
  cat("  SKIPPED: No R2 decisions available.\n")
  kappa_algo_r2 <- list(kappa = NA, interpretation = "No data", method = "N/A",
                        n = 0, po = NA, pe = NA)
}

# --- 6c. R1 vs R2 ---------------------------------------------------------
cat("\n--- Computing metrics: R1 vs R2 ---\n")
if (r1_complete && r2_complete) {
  cm_r1_r2 <- build_confusion(
    actual    = df_audit$r1_decision,
    predicted = df_audit$r2_decision,
    levels    = decision_levels
  )
  cat("  Confusion matrix (rows=R1, cols=R2):\n")
  print(cm_r1_r2)

  kappa_r1_r2 <- compute_kappa(
    df_audit$r1_decision, df_audit$r2_decision, decision_levels
  )
  cat(sprintf("  kappa (R1 vs R2): %.4f (%s)\n",
              kappa_r1_r2$kappa, kappa_r1_r2$interpretation))

  write_csv(cm_r1_r2 %>% rownames_to_column("R1"),
            file.path(PATH$audit, "audit_confusion_r1_vs_r2.csv"))
  cat("  audit_confusion_r1_vs_r2.csv exported.\n")

  metrics_list$r1_vs_r2 <- tibble(
    metric = c("Cohen's kappa", "Kappa interpretation", "N pairs"),
    value  = c(kappa_r1_r2$kappa, NA_real_, kappa_r1_r2$n),
    comparison = "R1 vs R2"
  )
} else {
  cat("  SKIPPED: Need both R1 and R2 for inter-rater comparison.\n")
  kappa_r1_r2 <- list(kappa = NA, interpretation = "No data", method = "N/A",
                      n = 0, po = NA, pe = NA)
}

# ===========================================================================
# 7. CRITICAL DISCORDANCES (top 20)
# ===========================================================================
if (r1_complete) {
  discordances <- df_audit %>%
    filter(!is.na(r1_decision), algo_decision != r1_decision) %>%
    mutate(
      severity = case_when(
        algo_decision == "EXCLUDE" & r1_decision == "INCLUDE" ~ 3,  # worst
        algo_decision == "INCLUDE" & r1_decision == "EXCLUDE" ~ 2,
        TRUE ~ 1
      )
    ) %>%
    arrange(desc(severity)) %>%
    slice_head(n = 20) %>%
    select(any_of(c("label", "title", "year", "type",
                     "algo_decision", "r1_decision",
                     "exclusion_reason", "r1_reason")))
} else {
  discordances <- tibble()
}

# ===========================================================================
# 8. EXPORT audit_QA_merged.csv
# ===========================================================================
df_audit_export <- df_audit %>%
  select(-any_of(c(".source_file")))

write_csv(df_audit_export, file.path(PATH$audit, "audit_QA_merged.csv"))
cat("\naudit_QA_merged.csv exported (", nrow(df_audit_export), "rows) to", PATH$audit, "\n")

# ===========================================================================
# 9. EXPORT audit_metrics_summary.csv
# ===========================================================================
metrics_all <- bind_rows(metrics_list)
write_csv(metrics_all, file.path(PATH$audit, "audit_metrics_summary.csv"))
cat("audit_metrics_summary.csv exported to", PATH$audit, "\n")

# ===========================================================================
# 10. FULL-TEXT SCREENING TEMPLATE
# ===========================================================================
cat("\n--- Creating full-text screening template ---\n")

f_triaged <- file.path(PATH$triage, "basket_MAYBE_triaged.csv")
f_maybe   <- file.path(PATH$screening_outputs, "basket_screened_MAYBE.csv")
f_include <- file.path(PATH$screening_outputs, "basket_screened_INCLUDE.csv")

# Prioritise triaged MAYBE (has tiers), then plain MAYBE, then INCLUDE
if (file.exists(f_triaged)) {
  df_ft_source <- read_csv(f_triaged, show_col_types = FALSE)
  cat("  Source: basket_MAYBE_triaged.csv (", nrow(df_ft_source), "rows)\n")
  has_tier <- "maybe_tier" %in% colnames(df_ft_source)
} else if (file.exists(f_maybe)) {
  df_ft_source <- read_csv(f_maybe, show_col_types = FALSE)
  cat("  Source: basket_screened_MAYBE.csv (", nrow(df_ft_source), "rows)\n")
  has_tier <- FALSE
} else {
  df_ft_source <- tibble()
  cat("  WARNING: No MAYBE file found for template.\n")
  has_tier <- FALSE
}

# Also include INCLUDE records (they also need full-text confirmation)
if (file.exists(f_include)) {
  df_inc_ft <- read_csv(f_include, show_col_types = FALSE)
  cat("  Also including INCLUDE records (", nrow(df_inc_ft), "rows)\n")
  if (!"maybe_tier" %in% colnames(df_inc_ft)) {
    df_inc_ft$maybe_tier <- "INCLUDE_AT_TITLE_ABSTRACT"
  }
  if (has_tier && !"maybe_tier" %in% colnames(df_ft_source)) {
    df_ft_source$maybe_tier <- NA_character_
  }
  if (!has_tier && "maybe_tier" %in% colnames(df_inc_ft)) {
    has_tier <- TRUE
  }
  # Harmonise columns before binding
  common_cols <- intersect(colnames(df_ft_source), colnames(df_inc_ft))
  df_ft_source <- bind_rows(
    df_ft_source %>% select(all_of(common_cols)),
    df_inc_ft %>% select(all_of(common_cols))
  )
}

# Build template
ensure_col_ft <- function(df, col) {
  if (!col %in% colnames(df)) df[[col]] <- NA
  df
}

for (col in c("label", "title", "year", "doi", "url", "maybe_tier")) {
  df_ft_source <- ensure_col_ft(df_ft_source, col)
}

df_template <- df_ft_source %>%
  select(label, title, year, doi, url, maybe_tier) %>%
  mutate(
    fulltext_retrieved      = NA_character_,
    fulltext_decision       = NA_character_,
    fulltext_exclusion_reason = NA_character_,
    notes                   = NA_character_
  )

# Sort: INCLUDE first, then by tier priority
tier_order <- c("INCLUDE_AT_TITLE_ABSTRACT", "MAYBE_TECH_STRONG",
                "MAYBE_TECH_WEAK", "MAYBE_REVIEW_CITATION_CHASE",
                "MAYBE_NON_SNC_LIKELY")

df_template <- df_template %>%
  mutate(
    tier_rank = match(maybe_tier, tier_order, nomatch = 99)
  ) %>%
  arrange(tier_rank, year) %>%
  select(-tier_rank)

write_csv(df_template, file.path(PATH$fulltext, "fulltext_screening_template.csv"))
cat("  fulltext_screening_template.csv exported (", nrow(df_template), "rows) to", PATH$fulltext, "\n")

# ===========================================================================
# 11. FULL-TEXT EXCLUSION VOCABULARY
# ===========================================================================
vocab_lines <- c(
  "# Full-Text Exclusion Reason Vocabulary (Controlled)",
  "",
  paste0("**Date generated:** ", Sys.Date()),
  "",
  "Use EXACTLY one of the following reasons when excluding a study at full-text stage.",
  "Do not create new categories. If uncertain, use the closest match and add a note.",
  "",
  "---",
  "",
  "## Permitted Values for `fulltext_exclusion_reason`",
  "",
  "| Code | Reason | Description |",
  "|------|--------|-------------|",
  "| 1 | Not basketball players (wrong population) | Study does not involve basketball players at any level |",
  "| 2 | Not S&C technology domain (wrong concept) | No wearable, neuromuscular innovation, AI, VR/AR, or markerless/biomech technology |",
  "| 3 | Not empirical / no data (opinion/editorial) | Opinion piece, editorial, commentary, patent, or letter without original data |",
  "| 4 | Wrong context (no applied training/competition/rehab) | Pure epidemiology, sociology, fan engagement without S&C component |",
  "| 5 | Outcomes not relevant to S&C (psych/tactics-only) | Only psychological, tactical, or fan engagement outcomes; no S&C link |",
  "| 6 | Study design not eligible / n<5 | Single case (n<5), purely qualitative, or ineligible design |",
  "| 7 | Outside date window (pre-2021 / post-May 2025) | Published before January 2021 or after May 2025 |",
  "| 8 | Language not eligible | Full text not available in English |",
  "| 9 | Full text not retrievable | Full text could not be obtained despite reasonable effort |",
  "",
  "---",
  "",
  "## Usage",
  "",
  "In `fulltext_screening_template.csv`:",
  "",
  "- Set `fulltext_retrieved` = `Y` or `N`",
  "- If `N`, set `fulltext_exclusion_reason` = `Full text not retrievable`",
  "- If retrieved and eligible: set `fulltext_decision` = `INCLUDE`",
  "- If retrieved and not eligible: set `fulltext_decision` = `EXCLUDE` and",
  "  set `fulltext_exclusion_reason` to one of the 9 values above",
  "",
  "## Validation",
  "",
  "After filling in the template, run the following R code to check consistency:",
  "",
  "```r",
  "source(file.path('03_scripts', '05_audit_QA_kappa_PRISMA.R'))",
  "# Or run directly:",
  "validate_fulltext_reasons(file.path('06_fulltext', 'fulltext_screening_template.csv'))",
  "```",
  "",
  "---",
  "",
  "*Generated by 05_audit_QA_kappa_PRISMA.R*"
)

writeLines(vocab_lines, file.path(PATH$fulltext, "fulltext_exclusion_vocab.md"))
cat("  fulltext_exclusion_vocab.md exported to", PATH$fulltext, "\n")

# ===========================================================================
# 12. VALIDATION FUNCTION (define in global scope for later use)
# ===========================================================================
validate_fulltext_reasons <- function(csv_path = file.path(PATH$fulltext, "fulltext_screening_template.csv")) {
  if (!file.exists(csv_path)) {
    cat("File not found:", csv_path, "\n")
    return(invisible(NULL))
  }

  permitted <- c(
    "Not basketball players (wrong population)",
    "Not S&C technology domain (wrong concept)",
    "Not empirical / no data (opinion/editorial)",
    "Wrong context (no applied training/competition/rehab)",
    "Outcomes not relevant to S&C (psych/tactics-only)",
    "Study design not eligible / n<5",
    "Outside date window (pre-2021 / post-May 2025)",
    "Language not eligible",
    "Full text not retrievable"
  )

  df <- read_csv(csv_path, show_col_types = FALSE)

  if (!"fulltext_exclusion_reason" %in% colnames(df)) {
    cat("Column 'fulltext_exclusion_reason' not found.\n")
    return(invisible(NULL))
  }

  filled <- df %>%
    filter(!is.na(fulltext_exclusion_reason),
           fulltext_exclusion_reason != "")

  if (nrow(filled) == 0) {
    cat("No exclusion reasons filled in yet.\n")
    return(invisible(NULL))
  }

  invalid <- filled %>%
    filter(!fulltext_exclusion_reason %in% permitted)

  if (nrow(invalid) == 0) {
    cat("All", nrow(filled), "exclusion reasons are valid.\n")
  } else {
    cat("INVALID reasons found (", nrow(invalid), "records):\n")
    print(table(invalid$fulltext_exclusion_reason))
    cat("\nPermitted values:\n")
    cat(paste(" -", permitted), sep = "\n")
  }

  # Summary
  cat("\n--- Full-text screening progress ---\n")
  cat("  Total records          :", nrow(df), "\n")
  cat("  Retrieved (Y)          :", sum(df$fulltext_retrieved == "Y", na.rm = TRUE), "\n")
  cat("  Not retrieved (N)      :", sum(df$fulltext_retrieved == "N", na.rm = TRUE), "\n")
  cat("  Not yet screened       :", sum(is.na(df$fulltext_retrieved)), "\n")
  cat("  INCLUDE at full-text   :", sum(df$fulltext_decision == "INCLUDE", na.rm = TRUE), "\n")
  cat("  EXCLUDE at full-text   :", sum(df$fulltext_decision == "EXCLUDE", na.rm = TRUE), "\n")

  if (nrow(invalid) > 0) {
    return(invisible(invalid))
  }
  return(invisible(NULL))
}

# ===========================================================================
# 13. AUDIT QA REPORT (Markdown)
# ===========================================================================
cat("\n--- Generating audit_QA_report.md ---\n")

# Helper: format confusion matrix as markdown table
cm_to_md <- function(cm, row_label = "Human", col_label = "Algorithm") {
  if (is.null(cm)) return(c("*Not available — reviewer data missing.*", ""))
  rnames <- rownames(cm)
  if (is.null(rnames)) rnames <- decision_levels[1:nrow(cm)]
  header <- paste0("| ", row_label, " \\ ", col_label, " | ",
                   paste(colnames(cm), collapse = " | "), " |")
  separator <- paste0("|", paste(rep("---|", ncol(cm) + 1), collapse = ""))
  rows <- map_chr(seq_len(nrow(cm)), function(i) {
    paste0("| **", rnames[i], "** | ",
           paste(cm[i, ], collapse = " | "), " |")
  })
  c(header, separator, rows, "")
}

# False exclude / include counts
if (r1_complete) {
  fe_count <- sum(df_audit$r1_decision == "INCLUDE" &
                  df_audit$algo_decision == "EXCLUDE", na.rm = TRUE)
  fi_count <- sum(df_audit$r1_decision == "EXCLUDE" &
                  df_audit$algo_decision == "INCLUDE", na.rm = TRUE)
  fe_rate  <- round(fe_count / max(n_r1_filled, 1) * 100, 1)
  fi_rate  <- round(fi_count / max(n_r1_filled, 1) * 100, 1)
} else {
  fe_count <- NA; fi_count <- NA; fe_rate <- NA; fi_rate <- NA
}

# Reason distribution from R1
if (r1_complete && !is.na(r1_reason_col)) {
  r1_reasons_dist <- df_audit %>%
    filter(!is.na(r1_reason)) %>%
    count(r1_reason, sort = TRUE) %>%
    slice_head(n = 15)
} else {
  r1_reasons_dist <- tibble(r1_reason = character(), n = integer())
}

# Build the report
report <- c(
  "# Audit QA Report — Screening Quality Assessment",
  "",
  paste0("**Date generated:** ", Sys.Date()),
  paste0("**Audit records:** ", n_total, " (expected: ", n_expected, ")"),
  "",
  "---",
  "",
  "## 1. Executive Summary",
  ""
)

if (!r1_complete) {
  report <- c(report,
    "**Human review has not been completed yet.** The audit CSV files have been",
    "generated (01_audit_samples.R) but the `human_decision` columns are still",
    "empty (all NA). Once a reviewer fills in `human_decision` (and optionally",
    "renames it to `human_decision_r1`), re-run this script to compute metrics.",
    "",
    "**Current status:**",
    sprintf("- %d audit records across 3 strata (INCLUDE/MAYBE/EXCLUDE)", n_total),
    sprintf("- R1 decisions completed: %d / %d (%.0f%%)",
            n_r1_filled, n_total,
            ifelse(n_total > 0, n_r1_filled / n_total * 100, 0)),
    sprintf("- R2 decisions completed: %d / %d (%.0f%%)",
            n_r2_filled, n_total,
            ifelse(n_total > 0, n_r2_filled / n_total * 100, 0)),
    "",
    "**Action required:** Complete human review of:",
    sprintf("- `%s`", file.path(PATH$audit, "audit_INCLUDE_75.csv")),
    sprintf("- `%s`", file.path(PATH$audit, "audit_MAYBE_75.csv")),
    sprintf("- `%s`", file.path(PATH$audit, "audit_EXCLUDE_no_basketball_75.csv")),
    "",
    "Then re-run `source(file.path('03_scripts', '05_audit_QA_kappa_PRISMA.R'))`.",
    ""
  )
} else {
  report <- c(report,
    sprintf("The automated screening algorithm was audited against %d human-reviewed", n_r1_filled),
    "records across 3 strata (INCLUDE, MAYBE, EXCLUDE). Key findings:",
    "",
    sprintf("- **Cohen's kappa (Algo vs R1):** %.4f (%s)",
            kappa_algo_r1$kappa, kappa_algo_r1$interpretation),
    sprintf("- **False Exclude Rate:** %d / %d = %.1f%%", fe_count, n_r1_filled, fe_rate),
    sprintf("- **False Include Rate:** %d / %d = %.1f%%", fi_count, n_r1_filled, fi_rate),
    ""
  )

  if (!is.na(fe_rate) && fe_rate > 5) {
    report <- c(report,
      "**WARNING:** False exclude rate exceeds 5% threshold. Recommend:",
      "1. Review and update lexicons/regex rules (see 02_regex_refinement_diagnostics.R)",
      "2. Re-screen records from 2021-2025 with updated rules",
      "3. Conduct a second audit round after updates",
      ""
    )
  }

  if (!is.na(kappa_algo_r1$kappa) && kappa_algo_r1$kappa < 0.60) {
    report <- c(report,
      "**NOTE:** Kappa below 0.60 (moderate). Consider PCC calibration session",
      "between reviewers before proceeding to full-text screening.",
      ""
    )
  }
}

report <- c(report,
  "---",
  "",
  "## 2. Completeness",
  "",
  "| Stratum | Records | R1 filled | R2 filled |",
  "|---------|---------|-----------|-----------|",
  sprintf("| %s | %d | %d | %d |",
          per_file_completeness$.source_file,
          per_file_completeness$n,
          per_file_completeness$r1_filled,
          per_file_completeness$r2_filled),
  sprintf("| **Total** | **%d** | **%d** | **%d** |",
          n_total, n_r1_filled, n_r2_filled),
  "",
  "---",
  "",
  "## 3. Confusion Matrices",
  "",
  "### 3a. Algorithm vs Human R1",
  ""
)

if (r1_complete) {
  report <- c(report, cm_to_md(cm_algo_r1, "Human R1", "Algorithm"))
} else {
  report <- c(report, "*Not available — R1 review pending.*", "")
}

report <- c(report,
  "### 3b. R1 vs R2 (Inter-Rater)",
  ""
)

if (r1_complete && r2_complete) {
  report <- c(report, cm_to_md(cm_r1_r2, "R1", "R2"))
} else {
  report <- c(report, "*Not available — requires both R1 and R2 data.*", "")
}

report <- c(report,
  "---",
  "",
  "## 4. Cohen's Kappa",
  "",
  "| Comparison | kappa | Interpretation | N pairs | Method |",
  "|-----------|-----|---------------|---------|--------|",
  sprintf("| Algorithm vs R1 | %s | %s | %d | %s |",
          ifelse(is.na(kappa_algo_r1$kappa), "—", sprintf("%.4f", kappa_algo_r1$kappa)),
          kappa_algo_r1$interpretation, kappa_algo_r1$n, kappa_algo_r1$method),
  sprintf("| Algorithm vs R2 | %s | %s | %d | %s |",
          ifelse(is.na(kappa_algo_r2$kappa), "—", sprintf("%.4f", kappa_algo_r2$kappa)),
          kappa_algo_r2$interpretation, kappa_algo_r2$n, kappa_algo_r2$method),
  sprintf("| R1 vs R2 | %s | %s | %d | %s |",
          ifelse(is.na(kappa_r1_r2$kappa), "—", sprintf("%.4f", kappa_r1_r2$kappa)),
          kappa_r1_r2$interpretation, kappa_r1_r2$n, kappa_r1_r2$method),
  "",
  "**Interpretation scale:** <0.20 Slight | 0.21-0.40 Fair | 0.41-0.60 Moderate | 0.61-0.80 Substantial | 0.81-1.00 Almost perfect",
  "",
  "---",
  "",
  "## 5. Error Rates",
  ""
)

if (r1_complete) {
  report <- c(report,
    "| Metric | Value | Threshold | Status |",
    "|--------|-------|-----------|--------|",
    sprintf("| False Exclude Rate | %.1f%% (%d/%d) | <3%% | %s |",
            fe_rate, fe_count, n_r1_filled,
            ifelse(fe_rate <= 3, "PASS", "**REVIEW NEEDED**")),
    sprintf("| False Include Rate | %.1f%% (%d/%d) | <5%% | %s |",
            fi_rate, fi_count, n_r1_filled,
            ifelse(fi_rate <= 5, "PASS", "**REVIEW NEEDED**")),
    ""
  )
} else {
  report <- c(report,
    "*Error rates cannot be computed until human review is complete.*",
    ""
  )
}

report <- c(report,
  "---",
  "",
  "## 6. Critical Discordances (Top 20)",
  ""
)

if (nrow(discordances) > 0) {
  disc_cols <- intersect(
    c("label", "title", "year", "type", "algo_decision", "r1_decision",
      "exclusion_reason", "r1_reason"),
    colnames(discordances)
  )
  report <- c(report,
    "| # | Year | Type | Algorithm | Human R1 | Title (truncated) |",
    "|---|------|------|-----------|----------|-------------------|"
  )
  for (i in seq_len(nrow(discordances))) {
    report <- c(report,
      sprintf("| %d | %s | %s | %s | %s | %s |",
              i,
              coalesce(as.character(discordances$year[i]), "—"),
              coalesce(discordances$type[i], "—"),
              coalesce(discordances$algo_decision[i], "—"),
              coalesce(discordances$r1_decision[i], "—"),
              str_trunc(coalesce(discordances$title[i], "—"), 60))
    )
  }
  report <- c(report, "")
} else if (!r1_complete) {
  report <- c(report, "*Pending human review.*", "")
} else {
  report <- c(report, "*No discordances found — perfect agreement.*", "")
}

# R1 reason distribution
report <- c(report,
  "---",
  "",
  "## 7. Human Reviewer Reason Distribution (R1)",
  ""
)

if (nrow(r1_reasons_dist) > 0) {
  report <- c(report,
    "| Reason | n |",
    "|--------|---|",
    sprintf("| %s | %d |", r1_reasons_dist$r1_reason, r1_reasons_dist$n),
    ""
  )
} else {
  report <- c(report, "*No reasons recorded yet.*", "")
}

# Actionable recommendations
report <- c(report,
  "---",
  "",
  "## 8. Recommendations",
  ""
)

if (!r1_complete) {
  report <- c(report,
    "1. **Complete human review** of the 3 audit CSV files.",
    "2. For each record, fill in `human_decision` with: INCLUDE, MAYBE, or EXCLUDE.",
    "3. Optionally rename to `human_decision_r1` and add `human_decision_r2` for a second reviewer.",
    "4. Re-run this script after review is complete.",
    ""
  )
} else {
  report <- c(report,
    sprintf("1. **Agreement level:** kappa = %s (%s).",
            ifelse(is.na(kappa_algo_r1$kappa), "N/A",
                   sprintf("%.4f", kappa_algo_r1$kappa)),
            kappa_algo_r1$interpretation),
    ""
  )
  if (!is.na(fe_rate) && fe_rate > 5) {
    report <- c(report,
      "2. **False Exclude Rate exceeds threshold (>5%).** Actions:",
      "   - Update lexicons in `lexicons_config.R`",
      "   - Re-run screening with updated rules (screening_script.R)",
      "   - Focus on 2021-2025 records only",
      "   - Conduct second audit round",
      ""
    )
  }
  if (!is.na(fe_rate) && fe_rate <= 3) {
    report <- c(report,
      "2. **False Exclude Rate is acceptable (<3%).** Proceed to full-text screening.",
      ""
    )
  }
  if (r2_complete && !is.na(kappa_r1_r2$kappa) && kappa_r1_r2$kappa < 0.60) {
    report <- c(report,
      "3. **Inter-rater agreement is below moderate.** Conduct a PCC calibration session",
      "   and resolve disagreements before full-text screening.",
      ""
    )
  }
  report <- c(report,
    sprintf("%d. **Full-text screening template** generated: `fulltext_screening_template.csv` (%d records).",
            ifelse(r2_complete && !is.na(kappa_r1_r2$kappa) && kappa_r1_r2$kappa < 0.60, 4, 3),
            nrow(df_template)),
    "   Use `fulltext_exclusion_vocab.md` as controlled vocabulary for exclusion reasons.",
    "   Run `validate_fulltext_reasons()` after filling in the template.",
    ""
  )
}

report <- c(report,
  "---",
  "",
  "## 9. Output Files",
  "",
  "| File | Description |",
  "|------|-------------|",
  sprintf("| `audit_QA_merged.csv` | Merged audit data (%d rows) |", nrow(df_audit_export)),
  "| `audit_confusion_algo_vs_r1.csv` | Confusion matrix: Algorithm vs R1 |",
  "| `audit_confusion_r1_vs_r2.csv` | Confusion matrix: R1 vs R2 (if applicable) |",
  "| `audit_metrics_summary.csv` | All computed metrics |",
  sprintf("| `fulltext_screening_template.csv` | Full-text screening template (%d rows) |", nrow(df_template)),
  "| `fulltext_exclusion_vocab.md` | Controlled vocabulary for exclusion reasons |",
  "| `audit_QA_report.md` | This report |",
  "",
  "---",
  "",
  "*Generated by 05_audit_QA_kappa_PRISMA.R*"
)

writeLines(report, file.path(PATH$audit, "audit_QA_report.md"))
cat("audit_QA_report.md exported to", PATH$audit, "\n")

# ===========================================================================
# RUN SUMMARY
# ===========================================================================
cat("\n============ RUN SUMMARY ============\n")
cat("  Audit records merged     :", n_total, "\n")
cat("  R1 decisions available   :", n_r1_filled, "/", n_total, "\n")
cat("  R2 decisions available   :", n_r2_filled, "/", n_total, "\n")
cat("  ---\n")
if (r1_complete) {
  cat(sprintf("  kappa (Algo vs R1)       : %.4f (%s)\n",
              kappa_algo_r1$kappa, kappa_algo_r1$interpretation))
  cat(sprintf("  False Exclude Rate       : %.1f%% (%d)\n", fe_rate, fe_count))
  cat(sprintf("  False Include Rate       : %.1f%% (%d)\n", fi_rate, fi_count))
  cat(sprintf("  Critical discordances    : %d\n", nrow(discordances)))
} else {
  cat("  Metrics: PENDING (human review not yet complete)\n")
}
if (r1_complete && r2_complete) {
  cat(sprintf("  kappa (R1 vs R2)         : %.4f (%s)\n",
              kappa_r1_r2$kappa, kappa_r1_r2$interpretation))
}
cat("  ---\n")
cat("  Full-text template       :", nrow(df_template), "records\n")
cat("  ---\n")
cat("  Files written:\n")
cat("   ", file.path(PATH$audit, "audit_QA_merged.csv"), "\n")
cat("   ", file.path(PATH$audit, "audit_confusion_algo_vs_r1.csv"), "\n")
if (r1_complete && r2_complete) cat("   ", file.path(PATH$audit, "audit_confusion_r1_vs_r2.csv"), "\n")
cat("   ", file.path(PATH$audit, "audit_metrics_summary.csv"), "\n")
cat("   ", file.path(PATH$audit, "audit_QA_report.md"), "\n")
cat("   ", file.path(PATH$fulltext, "fulltext_screening_template.csv"), "\n")
cat("   ", file.path(PATH$fulltext, "fulltext_exclusion_vocab.md"), "\n")
cat("=====================================\n")
cat("Done.\n")
