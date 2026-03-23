###############################################################################
# 03_maybe_second_layer_triage.R — Second-Layer MAYBE Classification
# ------------------------------------------------------------------
# Applies sub-classification within MAYBE to prioritise full-text screening.
# Outputs: 05_maybe_triage/basket_MAYBE_triaged.csv + 4 tier CSVs +
#          05_maybe_triage/maybe_triage_report.md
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
cat("  03_maybe_second_layer_triage.R — MAYBE Second Layer Triage\n")
cat("============================================================\n\n")

# ===========================================================================
# 1. READ INPUTS
# ===========================================================================
f_maybe <- file.path(PATH$screening_outputs, "basket_screened_MAYBE.csv")
f_lexicons <- file.path(PATH$scripts, "lexicons_config.R")

if (!file.exists(f_maybe)) stop("Missing input: ", f_maybe, " — run screening_script.R first.")

df_maybe <- read_csv(f_maybe, show_col_types = FALSE)
cat("MAYBE records loaded:", nrow(df_maybe), "\n")

# Source lexicons if available; otherwise define inline fallback
if (file.exists(f_lexicons)) {
  source(f_lexicons, local = TRUE)
  cat("Lexicons loaded from:", f_lexicons, "\n\n")
} else {
  cat("WARNING:", f_lexicons, "not found. Using built-in fallback terms.\n\n")
  non_snc_terms <- c(
    "betting", "odds", "gambling", "wagering",
    "winner prediction", "match outcome prediction",
    "game outcome", "win probability",
    "play by play", "shot chart", "shot selection",
    "lineup optimization", "rotation",
    "draft pick", "draft prediction", "salary",
    "fan engagement", "fan experience", "spectator",
    "ticket", "attendance", "broadcast", "media",
    "fantasy sports", "fantasy basketball",
    "social media", "twitter", "instagram",
    "sentiment analysis", "opinion mining",
    "tactics only", "tactical analysis",
    "notational analysis", "passing network",
    "spatial analysis", "court coverage"
  )
}

# ===========================================================================
# 2. ENSURE KEY COLUMNS EXIST
# ===========================================================================
ensure_col <- function(df, col, default = NA) {
  if (!col %in% colnames(df)) {
    df[[col]] <- default
    cat("  Created missing column:", col, "\n")
  }
  df
}

needed_cols <- c("domain_count", "domain_wearables", "domain_neuromuscular",
                 "domain_ai", "domain_vr", "domain_markerless",
                 "context_flag", "outcome_flag", "review_flag",
                 "basketball_flag", "maybe_reason",
                 "title", "abstract", "keywords", "type")

for (col in needed_cols) {
  df_maybe <- ensure_col(df_maybe, col)
}

# ===========================================================================
# 3. NORMALISE TEXT
# ===========================================================================
normalise_text <- function(x) {
  x %>%
    coalesce("") %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9 ]", " ") %>%
    str_squish()
}

df_maybe <- df_maybe %>%
  mutate(
    text_blob = paste(
      normalise_text(title),
      normalise_text(abstract),
      normalise_text(keywords),
      sep = " "
    ),
    type_clean = normalise_text(type)
  )

# ===========================================================================
# 4. NON-S&C DETECTION (betting / tactics-only / fan analytics)
# ===========================================================================
non_snc_rx <- paste0("\\b(", paste(non_snc_terms, collapse = "|"), ")\\b")

# S&C positive signals (to override non-S&C flag when both appear)
snc_positive_rx <- paste0("\\b(", paste(c(
  "strength", "conditioning", "training load", "workload",
  "neuromuscular", "plyometric", "force", "power output",
  "injury prevention", "injury risk", "rehabilitation",
  "biomechanics", "kinematics", "wearable", "acceleromet",
  "imu", "gps", "heart rate", "vo2", "lactate",
  "jump height", "sprint", "agility", "velocity based",
  "motion capture", "force plate"
), collapse = "|"), ")\\b")

df_maybe <- df_maybe %>%
  mutate(
    non_snc_detected = str_detect(text_blob, non_snc_rx),
    snc_positive     = str_detect(text_blob, snc_positive_rx)
  )

# ===========================================================================
# 5. REVIEW / EDITORIAL DETECTION (enhanced)
# ===========================================================================
review_editorial_rx <- paste0("\\b(", paste(c(
  "systematic review", "meta analysis", "meta-analysis",
  "scoping review", "narrative review", "literature review",
  "umbrella review", "integrative review", "critical review",
  "review article", "state of the art",
  "editorial", "commentary", "comment on",
  "letter to the editor", "correspondence",
  "opinion", "perspective", "viewpoint",
  "patent", "erratum", "corrigendum"
), collapse = "|"), ")\\b")

review_type_rx <- "\\b(review|editorial|patent|book chapter)\\b"

df_maybe <- df_maybe %>%
  mutate(
    review_text_hit = str_detect(text_blob, review_editorial_rx),
    review_type_hit = str_detect(type_clean, review_type_rx),
    is_review_like  = coalesce(review_flag, FALSE) | review_text_hit | review_type_hit
  )

# ===========================================================================
# 6. TIER CLASSIFICATION
# ===========================================================================
df_maybe <- df_maybe %>%
  mutate(
    # Coerce logical flags (handle NAs as FALSE)
    d_count  = coalesce(as.numeric(domain_count), 0),
    c_flag   = coalesce(context_flag, FALSE),
    o_flag   = coalesce(outcome_flag, FALSE),

    maybe_tier = case_when(

      # TIER 1: Review/editorial with potential for citation chasing
      is_review_like ~
        "MAYBE_REVIEW_CITATION_CHASE",

      # TIER 2: Non-S&C likely (betting/tactics/fan) WITHOUT S&C positive signals
      non_snc_detected & !snc_positive & d_count == 0 ~
        "MAYBE_NON_SNC_LIKELY",

      # TIER 3: Tech domain strong — domain + context + outcome all present
      d_count >= 1 & c_flag & o_flag ~
        "MAYBE_TECH_STRONG",

      # TIER 4: Tech domain weak — domain present but context or outcome missing
      d_count >= 1 & (!c_flag | !o_flag) ~
        "MAYBE_TECH_WEAK",

      # TIER 5: Non-S&C likely — non_snc detected even with some S&C signal but no domain
      non_snc_detected & d_count == 0 ~
        "MAYBE_NON_SNC_LIKELY",

      # DEFAULT: everything else goes to TECH_WEAK (conservative)
      TRUE ~ "MAYBE_TECH_WEAK"
    )
  )

# ===========================================================================
# 7. COUNTS & SUMMARIES
# ===========================================================================
tier_counts <- df_maybe %>%
  count(maybe_tier, sort = TRUE) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

cat("\n--- Tier Distribution ---\n")
print(as.data.frame(tier_counts), row.names = FALSE)
cat("\nTotal:", sum(tier_counts$n), "\n")

# Validation
stopifnot(sum(tier_counts$n) == nrow(df_maybe))

# ===========================================================================
# 8. TOP KEYWORDS PER TIER (for report)
# ===========================================================================
stopwords_en <- c(
  "the", "a", "an", "and", "or", "but", "in", "on", "at", "to", "for",
  "of", "with", "by", "from", "up", "about", "into", "through", "during",
  "before", "after", "above", "below", "between", "out", "off", "over",
  "under", "again", "further", "then", "once", "here", "there", "when",
  "where", "why", "how", "all", "both", "each", "few", "more", "most",
  "other", "some", "such", "no", "nor", "not", "only", "own", "same",
  "so", "than", "too", "very", "s", "t", "can", "will", "just",
  "should", "now", "also", "using", "based", "study", "results",
  "research", "analysis", "method", "methods", "data", "paper",
  "proposed", "approach", "however", "may", "use", "used",
  "show", "showed", "shows", "conclusion", "purpose", "aim",
  "basketball", "players", "player", "sport", "sports", "team",
  "game", "games", "performance", "training"
)

extract_top_tokens <- function(texts, top_n = 15) {
  tokens <- texts %>%
    str_split("\\s+") %>%
    unlist()
  tibble(token = tokens) %>%
    filter(nchar(token) >= 3, !token %in% stopwords_en,
           !str_detect(token, "^[0-9]+$")) %>%
    count(token, sort = TRUE) %>%
    slice_head(n = top_n)
}

tier_tokens <- df_maybe %>%
  group_by(maybe_tier) %>%
  group_map(~ {
    tier_name <- .y$maybe_tier
    tokens <- extract_top_tokens(.x$text_blob, 15)
    tokens$tier <- tier_name
    tokens
  }) %>%
  bind_rows()

# ===========================================================================
# 9. EXPORT CSVs
# ===========================================================================
# Select columns for export (drop internal helper columns)
export_drop <- c("text_blob", "type_clean", "non_snc_detected", "snc_positive",
                 "review_text_hit", "review_type_hit", "is_review_like",
                 "d_count", "c_flag", "o_flag")

df_export <- df_maybe %>%
  select(-any_of(export_drop))

write_csv(df_export, file.path(PATH$triage, "basket_MAYBE_triaged.csv"))

# Split by tier
tiers <- unique(df_export$maybe_tier)
for (tier in tiers) {
  tier_df <- df_export %>% filter(maybe_tier == tier)
  fname <- file.path(PATH$triage, paste0(tier, ".csv"))
  write_csv(tier_df, fname)
  cat("  Exported:", fname, "(", nrow(tier_df), "rows )\n")
}

cat("\nbasket_MAYBE_triaged.csv exported (", nrow(df_export), "rows) to", PATH$triage, "\n")

# ===========================================================================
# 10. TRIAGE REPORT
# ===========================================================================
# Build tier keyword tables for report
tier_keyword_lines <- function(tier_name) {
  tk <- tier_tokens %>% filter(tier == tier_name)
  if (nrow(tk) == 0) return(c("No tokens extracted.", ""))
  c(
    "| Token | n |",
    "|-------|---|",
    sprintf("| %s | %d |", tk$token, tk$n),
    ""
  )
}

report <- c(
  "# MAYBE Triage Report — Second Layer Classification",
  "",
  paste0("**Date generated:** ", Sys.Date()),
  paste0("**Input:** `basket_screened_MAYBE.csv` (n = ", nrow(df_maybe), ")"),
  "",
  "---",
  "",
  "## 1. Tier Counts",
  "",
  "| Tier | n | % | Full-text Priority |",
  "|------|---|---|-------------------|",
  sprintf("| %s | %d | %.1f | %s |",
          tier_counts$maybe_tier,
          tier_counts$n,
          tier_counts$pct,
          case_when(
            tier_counts$maybe_tier == "MAYBE_TECH_STRONG" ~ "1 — HIGH (screen first)",
            tier_counts$maybe_tier == "MAYBE_TECH_WEAK" ~ "2 — MEDIUM",
            tier_counts$maybe_tier == "MAYBE_REVIEW_CITATION_CHASE" ~ "3 — Check references only",
            tier_counts$maybe_tier == "MAYBE_NON_SNC_LIKELY" ~ "4 — LOW (likely exclude)",
            TRUE ~ "—"
          )),
  "",
  sprintf("**Total:** %d (validation: %s)",
          sum(tier_counts$n),
          ifelse(sum(tier_counts$n) == nrow(df_maybe), "matches input", "MISMATCH")),
  "",
  "---",
  "",
  "## 2. Recommended Full-Text Screening Order",
  "",
  "1. **MAYBE_TECH_STRONG** — Records with technology domain + S&C context + S&C outcome all detected.",
  "   These are most likely to be included after full-text review.",
  "",
  "2. **MAYBE_TECH_WEAK** — Technology domain detected but missing context or outcome confirmation.",
  "   Likely includes many relevant records whose abstracts lack detail.",
  "",
  "3. **MAYBE_REVIEW_CITATION_CHASE** — Reviews/editorials with relevant technology domains.",
  "   Screen reference lists for additional primary studies (backward citation chasing).",
  "",
  "4. **MAYBE_NON_SNC_LIKELY** — Records with betting, fan analytics, tactics-only signals",
  "   and no S&C technology domain. Lowest priority; most will be excluded.",
  "",
  "---",
  "",
  "## 3. Top Keywords by Tier",
  ""
)

for (tier in sort(unique(tier_tokens$tier))) {
  report <- c(report,
    paste0("### ", tier),
    "",
    tier_keyword_lines(tier),
    ""
  )
}

# Domain overlap within TECH_STRONG
tech_strong <- df_maybe %>% filter(maybe_tier == "MAYBE_TECH_STRONG")
if (nrow(tech_strong) > 0) {
  domain_overlap_strong <- tech_strong %>%
    summarise(
      wearables     = sum(coalesce(domain_wearables, FALSE)),
      neuromuscular = sum(coalesce(domain_neuromuscular, FALSE)),
      ai            = sum(coalesce(domain_ai, FALSE)),
      vr            = sum(coalesce(domain_vr, FALSE)),
      markerless    = sum(coalesce(domain_markerless, FALSE))
    ) %>%
    pivot_longer(everything(), names_to = "domain", values_to = "n") %>%
    arrange(desc(n))

  report <- c(report,
    "---",
    "",
    "## 4. Domain Distribution within TECH_STRONG",
    "",
    "| Domain | n |",
    "|--------|---|",
    sprintf("| %s | %d |", domain_overlap_strong$domain, domain_overlap_strong$n),
    "",
    "*(Records may appear in multiple domains)*",
    ""
  )
}

# Year distribution per tier
year_by_tier <- df_maybe %>%
  filter(!is.na(year)) %>%
  count(maybe_tier, year) %>%
  pivot_wider(names_from = maybe_tier, values_from = n, values_fill = 0) %>%
  arrange(year)

if (nrow(year_by_tier) > 0) {
  report <- c(report,
    "---",
    "",
    "## 5. Year Distribution by Tier",
    "",
    paste0("| Year | ", paste(colnames(year_by_tier)[-1], collapse = " | "), " |"),
    paste0("|------|", paste(rep("---:|", ncol(year_by_tier) - 1), collapse = ""), ""),
    apply(year_by_tier, 1, function(row) {
      paste0("| ", paste(row, collapse = " | "), " |")
    }),
    ""
  )
}

report <- c(report,
  "---",
  "",
  "## 6. Output Files",
  "",
  "| File | Records |",
  "|------|--------:|",
  sprintf("| `basket_MAYBE_triaged.csv` | %d |", nrow(df_export))
)

for (tier in sort(tiers)) {
  n_tier <- sum(df_export$maybe_tier == tier)
  report <- c(report,
    sprintf("| `%s.csv` | %d |", tier, n_tier)
  )
}

report <- c(report,
  "",
  "---",
  "",
  "*Generated by 03_maybe_second_layer_triage.R*"
)

writeLines(report, file.path(PATH$triage, "maybe_triage_report.md"))
cat("\nmaybe_triage_report.md exported to", PATH$triage, "\n")

# ===========================================================================
# RUN SUMMARY
# ===========================================================================
cat("\n============ RUN SUMMARY ============\n")
cat("  Input MAYBE records  :", nrow(df_maybe), "\n")
for (i in seq_len(nrow(tier_counts))) {
  cat(sprintf("  %-30s: %d (%.1f%%)\n",
              tier_counts$maybe_tier[i], tier_counts$n[i], tier_counts$pct[i]))
}
cat("  ---\n")
cat("  Validation:", sum(tier_counts$n), "==", nrow(df_maybe),
    ifelse(sum(tier_counts$n) == nrow(df_maybe), "OK", "MISMATCH"), "\n")
cat("  ---\n")
cat("  Files written:\n")
cat("   ", file.path(PATH$triage, "basket_MAYBE_triaged.csv"), "\n")
for (tier in sort(tiers)) cat("   ", file.path(PATH$triage, paste0(tier, ".csv")), "\n")
cat("   ", file.path(PATH$triage, "maybe_triage_report.md"), "\n")
cat("=====================================\n")
cat("Done.\n")
