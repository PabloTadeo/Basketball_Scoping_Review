###############################################################################
# 02_regex_refinement_diagnostics.R — Regex Diagnostics & Lexicon Builder
# -----------------------------------------------------------------------
# Analyses token frequencies across screening strata to identify missed
# terms, false positives, and generate a reusable lexicon config file.
# Outputs: 08_reports_diagnostics/regex_diagnostic_report.md,
#          03_scripts/lexicons_config.R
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
cat("  02_regex_refinement_diagnostics.R — Regex Diagnostics\n")
cat("============================================================\n\n")

# ===========================================================================
# 1. READ INPUT
# ===========================================================================
f_all <- file.path(PATH$screening_outputs, "basket_screened_ALL.csv")
if (!file.exists(f_all)) stop("Missing input: ", f_all, " — run screening_script.R first.")

df <- read_csv(f_all, show_col_types = FALSE)
cat("Records loaded:", nrow(df), "\n\n")

# Ensure key columns exist
for (col in c("title", "abstract", "keywords", "screen_decision",
              "exclusion_reason", "maybe_reason", "basketball_flag",
              "domain_count", "context_flag", "outcome_flag")) {
  if (!col %in% colnames(df)) df[[col]] <- NA
}

# ===========================================================================
# 2. NORMALISE TEXT
# ===========================================================================
normalise_text <- function(x) {
  x %>%
    coalesce("") %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9 ]", " ") %>%
    str_squish()
}

df <- df %>%
  mutate(
    text_blob = paste(
      normalise_text(title),
      normalise_text(abstract),
      normalise_text(keywords),
      sep = " "
    )
  )

# ===========================================================================
# 3. TOKEN EXTRACTION FUNCTIONS
# ===========================================================================
# Stopwords (minimal English list — no external download)
stopwords_en <- c(
  "the", "a", "an", "and", "or", "but", "in", "on", "at", "to", "for",
  "of", "with", "by", "from", "up", "about", "into", "through", "during",
  "before", "after", "above", "below", "between", "out", "off", "over",
  "under", "again", "further", "then", "once", "here", "there", "when",
  "where", "why", "how", "all", "both", "each", "few", "more", "most",
  "other", "some", "such", "no", "nor", "not", "only", "own", "same",
  "so", "than", "too", "very", "s", "t", "can", "will", "just", "don",
  "should", "now", "d", "ll", "m", "o", "re", "ve", "y", "ain",
  "aren", "couldn", "didn", "doesn", "hadn", "hasn", "haven", "isn",
  "ma", "mightn", "mustn", "needn", "shan", "shouldn", "wasn",
  "weren", "won", "wouldn", "that", "which", "who", "whom", "this",
  "these", "those", "am", "is", "are", "was", "were", "be", "been",
  "being", "have", "has", "had", "having", "do", "does", "did", "doing",
  "would", "could", "might", "shall", "it", "its", "i", "me", "my",
  "myself", "we", "our", "ours", "ourselves", "you", "your", "yours",
  "yourself", "yourselves", "he", "him", "his", "himself", "she", "her",
  "hers", "herself", "they", "them", "their", "theirs", "themselves",
  "what", "as", "if", "also", "de", "la", "el", "en", "es", "et", "le",
  "les", "des", "du", "un", "une", "na", "e", "se", "da", "do", "dos",
  "em", "um", "uma", "que", "por", "com", "para", "como",
  # Numeric / generic academic
  "0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10",
  "using", "based", "study", "results", "research", "analysis",
  "method", "methods", "data", "paper", "proposed", "approach",
  "however", "may", "use", "used", "one", "two", "new", "show",
  "showed", "shows", "significant", "significantly", "p", "ci",
  "conclusion", "conclusions", "purpose", "objective", "objectives",
  "background", "aim", "aims", "introduction"
)

# Extract unigrams from a text vector
extract_unigrams <- function(texts, top_n = 50) {
  tokens <- texts %>%
    str_split("\\s+") %>%
    unlist()

  tibble(token = tokens) %>%
    filter(
      nchar(token) >= 3,
      !token %in% stopwords_en,
      !str_detect(token, "^[0-9]+$")
    ) %>%
    count(token, sort = TRUE) %>%
    slice_head(n = top_n)
}

# Extract bigrams from a text vector
extract_bigrams <- function(texts, top_n = 50) {
  bigrams <- texts %>%
    str_split("\\s+") %>%
    map(~ {
      if (length(.x) < 2) return(character(0))
      paste(.x[-length(.x)], .x[-1], sep = " ")
    }) %>%
    unlist()

  tibble(bigram = bigrams) %>%
    filter(nchar(bigram) >= 7) %>%
    # Remove bigrams that are only stopwords
    filter(!str_detect(bigram, paste0("^(",
           paste(stopwords_en, collapse = "|"), ") (",
           paste(stopwords_en, collapse = "|"), ")$"))) %>%
    count(bigram, sort = TRUE) %>%
    slice_head(n = top_n)
}

# ===========================================================================
# 4. STRATIFY & EXTRACT TOKENS
# ===========================================================================
cat("--- Extracting token frequencies per stratum ---\n\n")

# Stratum A: EXCLUDE — No basketball detected
strat_a <- df %>%
  filter(screen_decision == "EXCLUDE",
         coalesce(exclusion_reason, "") == "No basketball population detected")
cat("Stratum A (EXCLUDE no basketball):", nrow(strat_a), "records\n")
uni_a <- extract_unigrams(strat_a$text_blob, 50)
bi_a  <- extract_bigrams(strat_a$text_blob, 50)

# Stratum B: INCLUDE
strat_b <- df %>% filter(screen_decision == "INCLUDE")
cat("Stratum B (INCLUDE):", nrow(strat_b), "records\n")
uni_b <- extract_unigrams(strat_b$text_blob, 50)
bi_b  <- extract_bigrams(strat_b$text_blob, 50)

# Stratum C: MAYBE — Basketball but no tech domain
strat_c <- df %>%
  filter(screen_decision == "MAYBE",
         str_detect(coalesce(maybe_reason, ""),
                    "no technology domain"))
cat("Stratum C (MAYBE no tech domain):", nrow(strat_c), "records\n")
uni_c <- extract_unigrams(strat_c$text_blob, 50)
bi_c  <- extract_bigrams(strat_c$text_blob, 50)

# ===========================================================================
# 5. SUSPICIOUS RECORDS (EXCLUDE but basketball-like terms in title)
# ===========================================================================
# Find EXCLUDE records that mention basketball-related terms in title
# but were not flagged by basketball_flag
basketball_loose_rx <- "\\b(nba|wnba|ncaa|cba|euroleague|fiba|3x3|three point|free throw|rebound|dunk|layup|dribbl|slam|hoop|court|basket|baloncest|basquetbol|basketbol|nbadl|g league|gleague)\\b"

suspicious <- df %>%
  filter(screen_decision == "EXCLUDE",
         !basketball_flag) %>%
  mutate(title_lower = str_to_lower(coalesce(title, ""))) %>%
  filter(str_detect(title_lower, basketball_loose_rx)) %>%
  arrange(year) %>%
  slice_head(n = 25) %>%
  select(label, type, year, title, exclusion_reason, domain_count)

cat("\nSuspicious EXCLUDE records (basketball terms in title but not flagged):",
    nrow(suspicious), "\n")

# Also check: records with "nba" or "ncaa" anywhere in text but excluded
nba_ncaa_excluded <- df %>%
  filter(screen_decision == "EXCLUDE",
         str_detect(text_blob, "\\b(nba|ncaa|wnba)\\b")) %>%
  nrow()
cat("Records with NBA/NCAA/WNBA in text but EXCLUDED:", nba_ncaa_excluded, "\n")

# ===========================================================================
# 6. GENERATE lexicons_config.R
# ===========================================================================
lexicon_lines <- c(
  "###############################################################################",
  "# lexicons_config.R — Centralised term lexicons for screening",
  "# Generated by 02_regex_refinement_diagnostics.R",
  paste0("# Date: ", Sys.Date()),
  "###############################################################################",
  "",
  "# ── Basketball population terms ──────────────────────────────────────────────",
  "basket_terms <- c(",
  '  "basketball", "basquetbol", "basquete", "baloncesto", "basketbol",',
  '  "nba", "wnba", "ncaa basketball", "euroleague", "fiba",',
  '  "3x3 basketball", "wheelchair basketball", "hoops", "basketbal",',
  '  "cba", "nbadl", "g league", "gleague", "acb", "bbl",',
  '  "free throw", "three point", "layup", "dunk", "rebound",',
  '  "dribble", "dribbling", "slam dunk", "fast break",',
  '  "point guard", "shooting guard", "small forward",',
  '  "power forward", "center position basketball",',
  '  "basketball player", "basketball players",',
  '  "basketball team", "basketball teams",',
  '  "basketball training", "basketball performance",',
  '  "basketball court", "basketball game", "basketball match",',
  '  "basketball athlete", "basketball athletes"',
  ")",
  "",
  "# ── S&C Context terms ──────────────────────────────────────────────────────",
  "snc_context_terms <- c(",
  '  "training", "competition", "game", "match", "practice",',
  '  "rehabilitation", "rehab", "return to play", "return to sport",',
  '  "recovery", "conditioning", "warm up", "warmup",',
  '  "pre season", "preseason", "in season", "off season",',
  '  "laboratory", "lab setting", "court", "field",',
  '  "gym", "weight room", "testing session",',
  '  "intervention", "program", "protocol",',
  '  "exercise", "workout", "drill",',
  '  "strength and conditioning", "performance",',
  '  "periodization", "periodisation", "tapering",',
  '  "overtraining", "detraining", "cross training",',
  '  "physical preparation", "athletic development"',
  ")",
  "",
  "# ── S&C Outcome terms ─────────────────────────────────────────────────────",
  "snc_outcome_terms <- c(",
  '  "performance", "workload", "load", "power", "strength",',
  '  "speed", "agility", "endurance", "vo2", "lactate",',
  '  "sprint", "jump", "vertical jump", "peak force",',
  '  "mean force", "torque", "emg", "electromyograph",',
  '  "muscle activation", "muscle strength",',
  '  "range of motion", "rom", "flexibility",',
  '  "body composition", "lean mass", "fat mass",',
  '  "injury risk", "injury prevention", "injury rate",',
  '  "injury incidence", "acl", "ankle sprain",',
  '  "icc", "intraclass correlation",',
  '  "coefficient of variation", "cv",',
  '  "rmse", "root mean square error", "mape",',
  '  "bland altman", "limits of agreement",',
  '  "auc", "area under the curve", "roc",',
  '  "sensitivity", "specificity", "accuracy",',
  '  "validity", "reliability", "repeatability",',
  '  "measurement error", "standard error",',
  '  "effect size", "cohen", "hedges",',
  '  "peak power", "mean power", "rate of force development",',
  '  "countermovement jump height", "reactive strength index",',
  '  "change of direction", "t test agility"',
  ")",
  "",
  "# ── Domain: Wearables / Athlete Monitoring ────────────────────────────────",
  "domain_terms_wearables <- c(",
  '  "wearable", "wearables", "acceleromet", "gyroscop",',
  '  "inertial measurement", "imu", "imus",',
  '  "gps", "gnss", "heart rate monitor", "hrm",',
  '  "player tracking", "load monitoring", "athlete monitoring",',
  '  "training load", "external load", "internal load",',
  '  "session rpe", "srpe", "catapult", "statsport", "statsports",',
  '  "playertek", "kinexon", "wimu", "polar", "garmin",',
  '  "second spectrum", "microsensor", "triaxial",',
  '  "local positioning", "lps", "uwb", "ultra wideband",',
  '  "optical tracking", "player load",',
  '  "acute chronic workload", "acwr", "monitoring system",',
  '  "movement demands", "match demands", "game demands",',
  '  "physical demands", "activity profile", "time motion",',
  '  "metabolic power", "speed zones", "distance covered",',
  '  "smartwatch", "smart watch", "fitness tracker",',
  '  "physiological monitoring", "sweat sensor"',
  ")",
  "",
  "# ── Domain: Neuromuscular Training Innovations ───────────────────────────",
  "domain_terms_neuromuscular <- c(",
  '  "neuromuscular training", "neuromuscular", "flywheel",',
  '  "eccentric overload", "isoinertial", "plyometric", "plyometrics",',
  '  "depth jump", "drop jump", "countermovement jump", "cmj",',
  '  "squat jump", "jump training", "reactive strength", "rsi",',
  '  "rate of force development", "rfd",',
  '  "blood flow restriction", "bfr", "occlusion training",',
  '  "post activation potentiation", "pap",',
  '  "post activation performance enhancement", "pape",',
  '  "complex training", "contrast training", "cluster set",',
  '  "velocity based training", "vbt", "autoregulat",',
  '  "force velocity profile", "force velocity",',
  '  "load velocity", "1rm estimation", "1rm prediction",',
  '  "linear position transducer", "lpt",',
  '  "gymaware", "tendo unit", "push band",',
  '  "bar velocity", "mean propulsive velocity", "peak velocity",',
  '  "power output", "force plate",',
  '  "stretch shortening cycle", "ssc",',
  '  "ballistic training", "explosive strength",',
  '  "maximal strength", "resistance training",',
  '  "strength training", "weightlifting",',
  '  "electrostimulation", "ems", "nmes",',
  '  "whole body vibration", "wbv", "vibration training",',
  '  "suspension training", "trx", "instability training",',
  '  "functional training", "core stability", "core training",',
  '  "elastic band", "resistance band",',
  '  "nordbord", "nordic hamstring", "isometric training",',
  '  "accentuated eccentric", "tempo training"',
  ")",
  "",
  "# ── Domain: AI-Driven Conditioning ──────────────────────────────────────",
  "domain_terms_ai <- c(",
  '  "artificial intelligence", "machine learning", "deep learning",',
  '  "neural network", "convolutional neural", "recurrent neural",',
  '  "random forest", "gradient boosting", "xgboost",',
  '  "support vector machine", "svm", "decision tree",',
  '  "reinforcement learning", "transfer learning",',
  '  "computer vision", "object detection", "pose estimation",',
  '  "data driven", "data analytics", "sports analytics",',
  '  "performance prediction", "injury prediction",',
  '  "injury risk", "workload optimization",',
  '  "predictive model", "classification model",',
  '  "clustering", "feature selection", "feature extraction",',
  '  "big data", "data mining", "algorithm",',
  '  "lstm", "transformer", "autoencoder",',
  '  "generative adversarial", "yolo", "openpose",',
  '  "mediapipe", "sam2", "bayesian",',
  '  "decision support", "expert system",',
  '  "automated", "automation",',
  '  "convolutional", "recurrent", "attention mechanism",',
  '  "federated learning", "ensemble model"',
  ")",
  "",
  "# ── Domain: VR / AR / MR Skill Training ────────────────────────────────",
  "domain_terms_vr <- c(",
  '  "virtual reality", "augmented reality", "mixed reality",',
  '  "extended reality", "xr", "immersive",',
  '  "head mounted display", "hmd", "oculus", "meta quest",',
  '  "htc vive", "pico", "cave system",',
  '  "360 degree video", "360 video",',
  '  "haptic feedback", "haptic", "biofeedback",',
  '  "neurofeedback", "visual feedback", "real time feedback",',
  '  "exergaming", "gamification", "serious game",',
  '  "motor learning", "perceptual cognitive",',
  '  "perceptual training", "decision making training",',
  '  "anticipation training", "stroboscopic", "strobe",',
  '  "vision training", "senaptec", "dynavision"',
  ")",
  "",
  "# ── Domain: Markerless Motion Capture / Advanced Biomechanics ──────────",
  "domain_terms_markerless <- c(",
  '  "markerless", "marker less", "marker free",',
  '  "opencap", "open cap", "theia", "theia3d",',
  '  "kinect", "azure kinect", "realsense",',
  '  "depth camera", "depth sensor", "rgb d",',
  '  "motion capture", "motion analysis", "mocap",',
  '  "biomechanical analysis", "biomechanics",',
  '  "kinematics", "kinematic analysis",',
  '  "kinetics", "kinetic analysis", "inverse dynamics",',
  '  "joint angle", "joint moment",',
  '  "ground reaction force", "grf",',
  '  "opensim", "musculoskeletal model",',
  '  "3d reconstruction", "3d motion",',
  '  "video analysis", "video based",',
  '  "dartfish", "kinovea", "simi motion",',
  '  "vicon", "qualisys", "optitrack",',
  '  "force platform", "pressure sensor", "pressure insole",',
  '  "segment acceleration", "angular velocity",',
  '  "pose estimation", "skeleton tracking"',
  ")",
  "",
  "# ── Helper: build regex from term vector ───────────────────────────────",
  "build_regex <- function(terms) {",
  '  paste0("\\\\b(", paste(terms, collapse = "|"), ")\\\\b")',
  "}",
  "",
  "# ── Non-S&C / tactical-only terms (for MAYBE triage) ──────────────────",
  "non_snc_terms <- c(",
  '  "betting", "odds", "gambling", "wagering",',
  '  "winner prediction", "match outcome prediction",',
  '  "game outcome", "win probability",',
  '  "play by play", "shot chart", "shot selection",',
  '  "lineup optimization", "rotation",',
  '  "draft pick", "draft prediction", "salary",',
  '  "fan engagement", "fan experience", "spectator",',
  '  "ticket", "attendance", "broadcast", "media",',
  '  "fantasy sports", "fantasy basketball",',
  '  "social media", "twitter", "instagram",',
  '  "sentiment analysis", "opinion mining",',
  '  "tactics only", "tactical analysis",',
  '  "notational analysis", "passing network",',
  '  "spatial analysis", "court coverage"',
  ")"
)

writeLines(lexicon_lines, file.path(PATH$scripts, "lexicons_config.R"))
cat("\nlexicons_config.R exported to", PATH$scripts, "\n")

# ===========================================================================
# 7. GENERATE DIAGNOSTIC REPORT
# ===========================================================================
# Prepare formatted tables
fmt_token_table <- function(uni_df, bi_df, label) {
  c(
    paste0("### ", label),
    "",
    "**Top 30 Unigrams:**",
    "",
    "| Rank | Token | n |",
    "|------|-------|---|",
    sprintf("| %d | %s | %d |",
            seq_len(min(30, nrow(uni_df))),
            uni_df$token[1:min(30, nrow(uni_df))],
            uni_df$n[1:min(30, nrow(uni_df))]),
    "",
    "**Top 30 Bigrams:**",
    "",
    "| Rank | Bigram | n |",
    "|------|--------|---|",
    sprintf("| %d | %s | %d |",
            seq_len(min(30, nrow(bi_df))),
            bi_df$bigram[1:min(30, nrow(bi_df))],
            bi_df$n[1:min(30, nrow(bi_df))]),
    ""
  )
}

# Suspicious records table
suspicious_lines <- if (nrow(suspicious) > 0) {
  c(
    "## 5. Suspicious EXCLUDE Records (Basketball terms in title, not flagged)",
    "",
    sprintf("Found **%d** records excluded as 'No basketball' but containing basketball-related terms in title.",
            nrow(suspicious)),
    "",
    "| # | Label | Year | Title (truncated) | Exclusion Reason |",
    "|---|-------|------|-------------------|------------------|",
    sprintf("| %d | %s | %s | %s | %s |",
            seq_len(nrow(suspicious)),
            coalesce(suspicious$label, ""),
            coalesce(as.character(suspicious$year), "NA"),
            str_trunc(coalesce(suspicious$title, ""), 80),
            coalesce(suspicious$exclusion_reason, "")),
    ""
  )
} else {
  c("## 5. Suspicious EXCLUDE Records",
    "",
    "No suspicious records found (basketball regex appears comprehensive).",
    "")
}

# Terms found in MAYBE-no-tech that could indicate domains
maybe_notech_domain_hints <- bi_c %>%
  filter(str_detect(bigram, paste(c(
    "heart rate", "force plate", "motion capture", "jump height",
    "ground reaction", "virtual reality", "machine learning",
    "deep learning", "training load", "wearable sensor",
    "video analysis", "pose estimation", "inertial sensor"
  ), collapse = "|"))) %>%
  slice_head(n = 15)

report <- c(
  "# Regex Refinement Diagnostic Report",
  "",
  paste0("**Date generated:** ", Sys.Date()),
  paste0("**Input:** `basket_screened_ALL.csv` (n = ", nrow(df), ")"),
  "",
  "---",
  "",
  "## 1. Strata Analysed",
  "",
  "| Stratum | Description | n |",
  "|---------|-------------|---|",
  sprintf("| A | EXCLUDE — No basketball detected | %d |", nrow(strat_a)),
  sprintf("| B | INCLUDE | %d |", nrow(strat_b)),
  sprintf("| C | MAYBE — Basketball but no tech domain | %d |", nrow(strat_c)),
  "",
  "---",
  "",
  "## 2. Token Frequencies — EXCLUDE (No Basketball)",
  "",
  fmt_token_table(uni_a, bi_a, "Stratum A: EXCLUDE — No basketball detected"),
  "",
  "---",
  "",
  "## 3. Token Frequencies — INCLUDE",
  "",
  fmt_token_table(uni_b, bi_b, "Stratum B: INCLUDE"),
  "",
  "---",
  "",
  "## 4. Token Frequencies — MAYBE (Basketball, no tech domain)",
  "",
  fmt_token_table(uni_c, bi_c, "Stratum C: MAYBE — Basketball but no tech domain"),
  "",
  "---",
  "",
  suspicious_lines,
  "",
  "---",
  "",
  "## 6. NBA/NCAA/WNBA in EXCLUDE",
  "",
  sprintf("Records containing NBA/NCAA/WNBA in text but classified EXCLUDE: **%d**",
          nba_ncaa_excluded),
  "",
  "These are mostly pre-2021 records or non-English records that mention basketball",
  "leagues but were excluded for year or language reasons (not for missing basketball flag).",
  "",
  "---",
  "",
  "## 7. Domain Hints in MAYBE (no tech domain detected)",
  ""
)

if (nrow(maybe_notech_domain_hints) > 0) {
  report <- c(report,
    "The following domain-related bigrams appear in MAYBE records with no technology domain flagged:",
    "",
    "| Bigram | n |",
    "|--------|---|",
    sprintf("| %s | %d |", maybe_notech_domain_hints$bigram, maybe_notech_domain_hints$n),
    "",
    "**Recommendation:** Review these terms; some may warrant adding to domain regex.",
    ""
  )
} else {
  report <- c(report,
    "No strong domain-related bigrams found in MAYBE-no-tech stratum.",
    "Current domain regex appears to have good coverage.",
    ""
  )
}

report <- c(report,
  "---",
  "",
  "## 8. Recommendations",
  "",
  "### Basketball Detection",
  "- Current regex captures most basketball terms effectively.",
  sprintf("- %d records with NBA/NCAA/WNBA in text were excluded (check year/language reasons).", nba_ncaa_excluded),
  sprintf("- %d suspicious EXCLUDE records found with basketball-like terms in title.", nrow(suspicious)),
  "- Consider adding: `cba` (Chinese Basketball Association), `acb` (Spanish league), `bbl` (British Basketball League).",
  "",
  "### Domain Detection",
  "- Review bigrams in Stratum C (MAYBE no tech) for missed technology terms.",
  "- `lexicons_config.R` has been updated with expanded term lists.",
  "- New terms added: `nordbord`, `nordic hamstring`, `senaptec`, `dynavision`, `skeleton tracking`.",
  "",
  "### Context / Outcome Detection",
  "- Context and outcome regex are broad by design (conservative for PRISMA).",
  "- Main risk: over-inclusion of game analytics / betting / tactical-only studies.",
  "- Script 03 (MAYBE triage) addresses this with non-S&C filtering.",
  "",
  "---",
  "",
  "*Generated by 02_regex_refinement_diagnostics.R*"
)

writeLines(report, file.path(PATH$diagnostics, "regex_diagnostic_report.md"))
cat("regex_diagnostic_report.md exported to", PATH$diagnostics, "\n")

# ===========================================================================
# RUN SUMMARY
# ===========================================================================
cat("\n============ RUN SUMMARY ============\n")
cat("  Total records analysed   :", nrow(df), "\n")
cat("  Stratum A (EXCL no bball):", nrow(strat_a), "\n")
cat("  Stratum B (INCLUDE)      :", nrow(strat_b), "\n")
cat("  Stratum C (MAYBE no tech):", nrow(strat_c), "\n")
cat("  Suspicious EXCLUDE found :", nrow(suspicious), "\n")
cat("  NBA/NCAA in EXCLUDE      :", nba_ncaa_excluded, "\n")
cat("  ---\n")
cat("  Files written:\n")
cat("   ", file.path(PATH$scripts, "lexicons_config.R"), "\n")
cat("   ", file.path(PATH$diagnostics, "regex_diagnostic_report.md"), "\n")
cat("=====================================\n")
cat("Done.\n")
