###############################################################################
# SCOPING REVIEW SCREENING SCRIPT — PRISMA-ScR / PCC CRITERIA
# Basketball S&C Technology (Jan 2021 – May 2025)
# ----------------------------------------------------------
# Input : 01_input_raw/basket_ASREVIEW_FINAL.csv
# Output: 02_screening_outputs/basket_screened_ALL.csv
#         02_screening_outputs/basket_screened_INCLUDE.csv
#         02_screening_outputs/basket_screened_MAYBE.csv
#         02_screening_outputs/basket_screened_EXCLUDE.csv
#         02_screening_outputs/basket_screening_report.md
###############################################################################

# ===========================================================================
# 0. LIBRARIES & PROJECT PATHS
# ===========================================================================
library(tidyverse)
library(stringr)
library(janitor)
library(readr)

source(file.path("03_scripts", "project_paths.R"))
assert_project_root()
ensure_dirs(PATH)

# ===========================================================================
# 1. READ & CLEAN
# ===========================================================================
input_file <- file.path(PATH$input_raw, "basket_ASREVIEW_FINAL.csv")

df_raw <- read_csv(input_file, show_col_types = FALSE) %>%
  clean_names()

cat("Rows read:", nrow(df_raw), "\n")
cat("Columns :", paste(colnames(df_raw), collapse = ", "), "\n\n")

# Ensure expected columns exist (create empty if missing) -----------------
expected_cols <- c("label", "type", "title", "author", "journal", "abstract",
                   "year", "pages", "language", "url", "keywords",
                   "publisher", "accession", "institution", "doi", "issn", "volume")

for (col in expected_cols) {
  if (!col %in% colnames(df_raw)) {
    df_raw[[col]] <- NA_character_
    cat("  >> Column created (was missing):", col, "\n")
  }
}

# Coerce year to numeric
df_raw <- df_raw %>%
  mutate(year = suppressWarnings(as.numeric(year)))

# ===========================================================================
# 2. NORMALISED TEXT FIELDS
# ===========================================================================
normalise_text <- function(x) {

  x %>%
    coalesce("") %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9 ]", " ") %>%
    str_squish()
}

df <- df_raw %>%
  mutate(
    title_clean    = normalise_text(title),
    abstract_clean = normalise_text(abstract),
    keywords_clean = normalise_text(keywords),
    type_clean     = normalise_text(type),
    journal_clean  = normalise_text(journal),
    text_blob      = paste(title_clean, abstract_clean, keywords_clean, sep = " ")
  )

# ===========================================================================
# 3. FLAGS — POPULATION (Basketball)
# ===========================================================================
basketball_terms <- paste0(
  "\\b(",
  paste(c(
    "basketball", "basquetbol", "basquete", "baloncesto",
    "nba", "wnba", "ncaa basketball", "euroleague",
    "fiba", "3x3 basketball", "wheelchair basketball",
    "hoops", "basketbal"
  ), collapse = "|"),
  ")\\b"
)

df <- df %>%
  mutate(basketball_flag = str_detect(text_blob, basketball_terms))

# Exclusion: animal models / purely computational with no basketball
animal_sim_terms <- "\\b(mouse|mice|rat|rats|murine|canine|porcine|in vitro|cell line|cell culture)\\b"
df <- df %>%
  mutate(animal_model_flag = str_detect(text_blob, animal_sim_terms) & !basketball_flag)

# ===========================================================================
# 4. FLAGS — CONCEPT DOMAINS (5 pillars)
# ===========================================================================

# --- 4.1 Wearables / Athlete Monitoring -----------------------------------
wearable_rx <- paste0("\\b(", paste(c(
  "wearable", "wearables", "acceleromet", "gyroscop", "inertial measurement",
  "imu", "imus", "gps", "gnss", "heart rate monitor", "hrm",
  "player tracking", "load monitoring", "athlete monitoring",
  "training load", "external load", "internal load",
  "session rpe", "srpe", "catapult", "statsport", "statsports",
  "playertek", "kinexon", "wimu", "polar", "garmin", "second spectrum",
  "microsensor", "triaxial", "local positioning", "lps", "uwb",
  "ultra wideband", "optical tracking", "player load",
  "rate of perceived exertion", "perceived exertion",
  "acute chronic workload", "acwr", "monitoring system",
  "movement demands", "match demands", "game demands",
  "physical demands", "activity profile", "time motion",
  "metabolic power", "speed zones", "distance covered"
), collapse = "|"), ")\\b")

# --- 4.2 Neuromuscular Training Innovations --------------------------------
neuromusc_rx <- paste0("\\b(", paste(c(
  "neuromuscular training", "neuromuscular", "flywheel",
  "eccentric overload", "isoinertial", "plyometric",
  "plyometrics", "depth jump", "drop jump", "countermovement jump",
  "cmj", "squat jump", "jump training", "reactive strength",
  "rsi", "rate of force development", "rfd",
  "blood flow restriction", "bfr", "occlusion training",
  "post activation potentiation", "pap", "post activation performance enhancement",
  "pape", "complex training", "contrast training",
  "cluster set", "velocity based training", "vbt",
  "autoregulat", "force velocity profile", "force velocity",
  "load velocity", "1rm estimation", "1rm prediction",
  "linear position transducer", "lpt", "gymaware",
  "tendo unit", "push band", "bar velocity", "mean propulsive velocity",
  "peak velocity", "power output", "force plate",
  "stretch shortening cycle", "ssc",
  "ballistic training", "explosive strength",
  "maximal strength", "resistance training",
  "strength training", "weightlifting",
  "electrostimulation", "ems", "nmes",
  "whole body vibration", "wbv", "vibration training",
  "suspension training", "trx", "instability training",
  "functional training", "core stability", "core training",
  "elastic band", "resistance band"
), collapse = "|"), ")\\b")

# --- 4.3 AI-Driven Conditioning / Data-Driven Training --------------------
ai_rx <- paste0("\\b(", paste(c(
  "artificial intelligence", "machine learning", "deep learning",
  "neural network", "convolutional neural", "recurrent neural",
  "random forest", "gradient boosting", "xgboost",
  "support vector machine", "svm", "decision tree",
  "reinforcement learning", "transfer learning",
  "natural language processing", "nlp",
  "computer vision", "object detection", "pose estimation",
  "data driven", "data analytics", "sports analytics",
  "performance prediction", "injury prediction",
  "injury risk", "workload optimization",
  "predictive model", "classification model",
  "clustering", "feature selection", "feature extraction",
  "big data", "data mining", "algorithm",
  "lstm", "transformer", "autoencoder", "generative adversarial",
  "yolo", "openpose", "mediapipe", "sam2",
  "bayesian", "logistic regression model",
  "decision support", "expert system",
  "automated", "automation"
), collapse = "|"), ")\\b")

# --- 4.4 VR / AR / MR Skill Training --------------------------------------
vr_rx <- paste0("\\b(", paste(c(
  "virtual reality", "augmented reality", "mixed reality",
  "extended reality", "xr", "immersive",
  "head mounted display", "hmd", "oculus", "meta quest",
  "htc vive", "pico", "cave system",
  "360 degree video", "360 video",
  "haptic feedback", "haptic", "biofeedback",
  "neurofeedback", "visual feedback", "real time feedback",
  "exergaming", "gamification", "serious game",
  "motor learning", "perceptual cognitive", "perceptual training",
  "decision making training", "anticipation training",
  "stroboscopic", "strobe", "vision training"
), collapse = "|"), ")\\b")

# --- 4.5 Markerless Motion Capture / Advanced Biomechanics -----------------
marker_rx <- paste0("\\b(", paste(c(
  "markerless", "marker less", "marker free",
  "opencap", "open cap", "theia", "theia3d",
  "kinect", "azure kinect", "realsense",
  "depth camera", "depth sensor", "rgb d",
  "motion capture", "motion analysis", "mocap",
  "biomechanical analysis", "biomechanics",
  "kinematics", "kinematic analysis",
  "kinetics", "kinetic analysis", "inverse dynamics",
  "joint angle", "joint moment", "ground reaction force", "grf",
  "opensim", "musculoskeletal model",
  "3d reconstruction", "3d motion",
  "video analysis", "video based",
  "dartfish", "kinovea", "simi motion",
  "vicon", "qualisys", "optitrack",
  "force platform", "pressure sensor", "pressure insole",
  "inertial sensor", "imu based biomech",
  "segment acceleration", "angular velocity"
), collapse = "|"), ")\\b")

df <- df %>%
  mutate(
    domain_wearables    = str_detect(text_blob, wearable_rx),
    domain_neuromuscular = str_detect(text_blob, neuromusc_rx),
    domain_ai           = str_detect(text_blob, ai_rx),
    domain_vr           = str_detect(text_blob, vr_rx),
    domain_markerless   = str_detect(text_blob, marker_rx),
    domain_count        = domain_wearables + domain_neuromuscular +
                          domain_ai + domain_vr + domain_markerless
  )

# ===========================================================================
# 5. FLAGS — YEAR / LANGUAGE / TYPE
# ===========================================================================
df <- df %>%
  mutate(
    year_missing  = is.na(year),
    year_in_range = !is.na(year) & year >= 2021 & year <= 2025,

    # Language: keep English and missing (conservative)
    language_norm = str_to_lower(coalesce(language, "")),
    language_flag = case_when(
      language_norm %in% c("", "en", "eng", "english") ~ "ok",
      TRUE ~ "non_english"
    ),

    # Type flags
    type_unknown = is.na(type) | type == ""
  )

# ===========================================================================
# 6. FLAG — REVIEW / EDITORIAL / PATENT / OPINION
# ===========================================================================
review_editorial_rx <- paste0("\\b(", paste(c(
  "systematic review", "meta analysis", "meta-analysis",
  "scoping review", "narrative review", "literature review",
  "umbrella review", "integrative review", "critical review",
  "review article", "review of literature", "state of the art review",
  "editorial", "commentary", "comment on",
  "letter to the editor", "correspondence",
  "opinion", "perspective", "viewpoint",
  "patent", "erratum", "corrigendum", "retraction",
  "book review", "preface", "foreword", "obituary"
), collapse = "|"), ")\\b")

# Also check type field for review/editorial patterns
review_type_rx <- "\\b(review|editorial|patent|book chapter)\\b"

df <- df %>%
  mutate(
    review_text_flag = str_detect(text_blob, review_editorial_rx),
    review_type_flag = str_detect(type_clean, review_type_rx),
    review_flag      = review_text_flag | review_type_flag
  )

# ===========================================================================
# 7. FLAG — SMALL SAMPLE (only if explicitly stated n < 5)
# ===========================================================================
# Conservative: only flag if abstract explicitly says n=1, n=2, n=3, n=4
# or "single case", "case study", "case report", "one participant",
# "one player", "one athlete"
small_n_rx <- paste0("\\b(", paste(c(
  "case study", "case report", "single case", "single subject",
  "n 1\\b", "n 2\\b", "n 3\\b", "n 4\\b",
  "one participant", "one player", "one athlete",
  "two participants", "two players", "two athletes",
  "three participants", "three players", "three athletes",
  "four participants", "four players", "four athletes",
  "a single", "1 participant", "2 participant", "3 participant",
  "4 participant"
), collapse = "|"), ")")

df <- df %>%
  mutate(
    small_sample_flag = str_detect(text_blob, small_n_rx)
  )

# ===========================================================================
# 8. FLAGS — CONTEXT & OUTCOME
# ===========================================================================
# Context: applied training / competition / rehab / lab / court / field
context_rx <- paste0("\\b(", paste(c(
  "training", "competition", "game", "match", "practice",
  "rehabilitation", "rehab", "return to play", "return to sport",
  "recovery", "conditioning", "warm up", "warmup",
  "pre season", "preseason", "in season", "off season",
  "laboratory", "lab setting", "court", "field",
  "gym", "weight room", "testing session",
  "intervention", "program", "protocol",
  "exercise", "workout", "drill",
  "strength and conditioning", "s c", "performance"
), collapse = "|"), ")\\b")

# Outcome: quantitative perf / workload / neuromusc / biomech / validity
outcome_rx <- paste0("\\b(", paste(c(
  "performance", "workload", "load", "power", "strength",
  "speed", "agility", "endurance", "vo2", "lactate",
  "sprint", "jump", "vertical jump", "peak force",
  "mean force", "torque", "emg", "electromyograph",
  "muscle activation", "muscle strength",
  "range of motion", "rom", "flexibility",
  "body composition", "lean mass", "fat mass",
  "injury risk", "injury prevention", "injury rate",
  "injury incidence", "acl", "ankle sprain",
  "icc", "intraclass correlation", "inter class",
  "coefficient of variation", "cv",
  "rmse", "root mean square error", "mape",
  "bland altman", "limits of agreement",
  "auc", "area under the curve", "roc",
  "sensitivity", "specificity", "accuracy",
  "validity", "reliability", "repeatability",
  "measurement error", "standard error",
  "effect size", "cohen", "hedges",
  "p value", "significant", "significance",
  "pre post", "pretest posttest",
  "mean difference", "confidence interval"
), collapse = "|"), ")\\b")

# Exclusion context: pure epidemiology / sociological without S&C link
excl_context_rx <- paste0("\\b(", paste(c(
  "fan engagement", "fan experience", "spectator",
  "ticket sales", "attendance", "marketing",
  "broadcast", "media coverage", "social media sentiment",
  "doping policy", "governance", "labor relations",
  "salary cap", "draft", "free agency",
  "racial", "gender equity policy", "title ix",
  "sport sociology", "sport law", "sport management",
  "coach burnout", "coaching philosophy",
  "referee bias", "officiating"
), collapse = "|"), ")\\b")

# Exclusion outcome: only psychological/tactical/fan without S&C
excl_outcome_rx <- paste0("\\b(", paste(c(
  "psychological well being", "life satisfaction",
  "burnout questionnaire", "motivation scale",
  "fan loyalty", "brand equity", "sponsorship",
  "tactical analysis only", "play pattern",
  "game theory", "notational analysis only"
), collapse = "|"), ")\\b")

df <- df %>%
  mutate(
    context_flag      = str_detect(text_blob, context_rx),
    outcome_flag      = str_detect(text_blob, outcome_rx),
    excl_context_flag = str_detect(text_blob, excl_context_rx) & !context_flag,
    excl_outcome_flag = str_detect(text_blob, excl_outcome_rx) & !outcome_flag
  )

# ===========================================================================
# 9. PURELY COMPUTATIONAL / GENERIC CV WITHOUT BASKETBALL S&C
# ===========================================================================
# Proceedings about generic multi-sport computer vision, no basketball S&C
generic_cv_rx <- paste0("\\b(", paste(c(
  "image classification", "object recognition",
  "semantic segmentation", "instance segmentation",
  "action recognition dataset", "activity recognition dataset",
  "benchmark dataset", "point cloud",
  "autonomous driving", "pedestrian detection",
  "surveillance", "crowd counting",
  "face recognition", "gesture recognition",
  "sign language", "hand gesture",
  "traffic", "vehicle detection",
  "medical image", "radiology", "pathology",
  "tumor", "lesion", "x ray classification",
  "remote sensing", "satellite imagery",
  "natural language", "text classification",
  "sentiment analysis", "speech recognition",
  "robot", "robotic", "drone navigation"
), collapse = "|"), ")\\b")

df <- df %>%
  mutate(
    generic_cv_flag = str_detect(text_blob, generic_cv_rx) &
                      !basketball_flag &
                      domain_ai
  )

# ===========================================================================
# 10. SCREENING DECISION
# ===========================================================================
df <- df %>%
  mutate(
    screen_decision = case_when(

      # ---------- HARD EXCLUDES ----------------------------------------

      # E1: No basketball mention at all
      !basketball_flag & !animal_model_flag ~
        "EXCLUDE",

      # E2: Animal model / in-vitro (no basketball)
      animal_model_flag ~
        "EXCLUDE",

      # E3: Year before 2021 (and year is known)
      !year_missing & !year_in_range ~
        "EXCLUDE",

      # E4: Review/editorial/patent/opinion flagged AND no domain match
      #     (if it has domain match, goes to MAYBE for citation chasing)
      review_flag & domain_count == 0 ~
        "EXCLUDE",

      # E5: Non-English language (title/abstract not accessible)
      language_flag == "non_english" ~
        "EXCLUDE",

      # E6: Small sample explicitly stated AND no domain match
      small_sample_flag & domain_count == 0 ~
        "EXCLUDE",

      # E7: Generic CV/AI with no basketball
      generic_cv_flag ~
        "EXCLUDE",

      # E8: Purely sociological/fan context with no S&C outcome
      excl_context_flag & domain_count == 0 ~
        "EXCLUDE",

      excl_outcome_flag & domain_count == 0 ~
        "EXCLUDE",

      # ---------- INCLUDES ---------------------------------------------

      # I1: Basketball + at least 1 domain + year OK + not review/small
      basketball_flag &
        domain_count >= 1 &
        (year_in_range | year_missing) &
        !review_flag &
        !small_sample_flag &
        context_flag &
        outcome_flag ~
        "INCLUDE",

      # ---------- MAYBE (cannot verify, conservative) ------------------
      TRUE ~ "MAYBE"
    ),

    exclusion_reason = case_when(
      screen_decision != "EXCLUDE" ~ NA_character_,
      !basketball_flag & !animal_model_flag ~
        "No basketball population detected",
      animal_model_flag ~
        "Animal/in-vitro model",
      !year_missing & !year_in_range & year < 2021 ~
        "Published before 2021",
      !year_missing & !year_in_range & year > 2025 ~
        "Published after May 2025 cutoff (check manually)",
      review_flag & domain_count == 0 ~
        "Review/editorial/patent/opinion piece",
      language_flag == "non_english" ~
        "Non-English language",
      small_sample_flag & domain_count == 0 ~
        "Small sample (n<5) explicitly stated",
      generic_cv_flag ~
        "Generic CV/AI without basketball S&C application",
      excl_context_flag & domain_count == 0 ~
        "Sociological/fan context without S&C component",
      excl_outcome_flag & domain_count == 0 ~
        "Outcomes only psychological/tactical without S&C link",
      TRUE ~ "Other exclusion"
    )
  )

# Add MAYBE reason for records that need full-text
df <- df %>%
  mutate(
    maybe_reason = case_when(
      screen_decision != "MAYBE" ~ NA_character_,

      # Basketball present but no domain detected
      basketball_flag & domain_count == 0 ~
        "Basketball detected but no technology domain matched — Needs full text",

      # Review with domain match — keep for citation chasing
      review_flag & domain_count >= 1 ~
        "Review/editorial with relevant domain — check for citation chasing",

      # Small sample with domain match
      small_sample_flag & domain_count >= 1 ~
        "Small sample flag but relevant domain — Needs full text to verify n",

      # Year missing
      year_missing ~
        "Year missing — Needs full text to verify date",

      # Has domain but missing context or outcome confirmation
      basketball_flag & domain_count >= 1 & (!context_flag | !outcome_flag) ~
        "Domain matched but context/outcome not confirmed — Needs full text",

      TRUE ~ "Needs full text to verify eligibility"
    )
  )

# ===========================================================================
# 11. SANITY CHECKS
# ===========================================================================
n_total   <- nrow(df)
n_include <- sum(df$screen_decision == "INCLUDE")
n_maybe   <- sum(df$screen_decision == "MAYBE")
n_exclude <- sum(df$screen_decision == "EXCLUDE")

cat("\n========= SCREENING SUMMARY =========\n")
cat("Total records  :", n_total, "\n")
cat("INCLUDE        :", n_include, "\n")
cat("MAYBE          :", n_maybe, "\n")
cat("EXCLUDE        :", n_exclude, "\n")
cat("Sum check      :", n_include + n_maybe + n_exclude, "==", n_total,
    ifelse(n_include + n_maybe + n_exclude == n_total, "OK", "MISMATCH"), "\n")
cat("=====================================\n\n")

# ===========================================================================
# 12. SELECT COLUMNS FOR EXPORT
# ===========================================================================
export_cols <- c(
  # Original columns
  "label", "type", "title", "author", "journal", "abstract",
  "year", "pages", "language", "url", "keywords",
  "publisher", "accession", "institution", "doi", "issn", "volume",
  # Screening flags
  "basketball_flag",
  "domain_wearables", "domain_neuromuscular", "domain_ai",
  "domain_vr", "domain_markerless", "domain_count",
  "year_missing", "year_in_range", "language_flag",
  "review_flag", "small_sample_flag",
  "context_flag", "outcome_flag",
  "excl_context_flag", "excl_outcome_flag",
  "generic_cv_flag",
  # Decision
  "screen_decision", "exclusion_reason", "maybe_reason"
)

df_export <- df %>% select(all_of(export_cols))

# ===========================================================================
# 13. EXPORT CSVs
# ===========================================================================
write_csv(df_export, file.path(PATH$screening_outputs, "basket_screened_ALL.csv"))
write_csv(df_export %>% filter(screen_decision == "INCLUDE"), file.path(PATH$screening_outputs, "basket_screened_INCLUDE.csv"))
write_csv(df_export %>% filter(screen_decision == "MAYBE"),   file.path(PATH$screening_outputs, "basket_screened_MAYBE.csv"))
write_csv(df_export %>% filter(screen_decision == "EXCLUDE"), file.path(PATH$screening_outputs, "basket_screened_EXCLUDE.csv"))

cat("CSV files exported to", PATH$screening_outputs, "\n")

# ===========================================================================
# 14. SCREENING REPORT (.md)
# ===========================================================================
# --- Top exclusion reasons
excl_reasons <- df_export %>%
  filter(screen_decision == "EXCLUDE") %>%
  count(exclusion_reason, sort = TRUE)

# --- Top MAYBE reasons
maybe_reasons <- df_export %>%
  filter(screen_decision == "MAYBE") %>%
  count(maybe_reason, sort = TRUE)

# --- Domain summary across INCLUDE + MAYBE
domain_summary <- df_export %>%
  filter(screen_decision %in% c("INCLUDE", "MAYBE")) %>%
  summarise(
    wearables    = sum(domain_wearables, na.rm = TRUE),
    neuromuscular = sum(domain_neuromuscular, na.rm = TRUE),
    ai           = sum(domain_ai, na.rm = TRUE),
    vr           = sum(domain_vr, na.rm = TRUE),
    markerless   = sum(domain_markerless, na.rm = TRUE)
  ) %>%
  pivot_longer(everything(), names_to = "domain", values_to = "n") %>%
  arrange(desc(n))

# --- Missing data summary
missing_pct <- df_raw %>%
  summarise(across(everything(), ~ round(mean(is.na(.) | . == "" | . == "NA") * 100, 1))) %>%
  pivot_longer(everything(), names_to = "column", values_to = "pct_missing") %>%
  arrange(desc(pct_missing))

# --- Duplicate DOIs
doi_dupes <- tibble(doi = character(), n = integer())
if ("doi" %in% colnames(df_raw)) {
  doi_dupes <- df_raw %>%
    filter(!is.na(doi), doi != "", doi != "NA") %>%
    count(doi, sort = TRUE) %>%
    filter(n > 1)
}

# --- Year distribution for INCLUDE + MAYBE
year_dist <- df_export %>%
  filter(screen_decision %in% c("INCLUDE", "MAYBE"), !is.na(year)) %>%
  count(year, sort = FALSE) %>%
  arrange(year)

# --- Build report lines
report <- c(
  "# Screening Report — Basketball S&C Technology Scoping Review",
  "",
  paste0("**Date generated:** ", Sys.Date()),
  "",
  paste0("**Input file:** `", input_file, "`"),
  "",
  "---",
  "",
  "## 1. Overall Counts",
  "",
  "| Category | n | % |",
  "|----------|----:|------:|",
  sprintf("| Total records | %d | 100.0 |", n_total),
  sprintf("| INCLUDE | %d | %.1f |", n_include, n_include / n_total * 100),
  sprintf("| MAYBE | %d | %.1f |", n_maybe, n_maybe / n_total * 100),
  sprintf("| EXCLUDE | %d | %.1f |", n_exclude, n_exclude / n_total * 100),
  "",
  sprintf("**Validation:** INCLUDE + MAYBE + EXCLUDE = %d + %d + %d = %d %s",
          n_include, n_maybe, n_exclude,
          n_include + n_maybe + n_exclude,
          ifelse(n_include + n_maybe + n_exclude == n_total,
                 "(matches total)", "(**MISMATCH**)")),
  "",
  "---",
  "",
  "## 2. Top Exclusion Reasons",
  "",
  "| Reason | n |",
  "|--------|----:|",
  sprintf("| %s | %d |", excl_reasons$exclusion_reason, excl_reasons$n),
  "",
  "---",
  "",
  "## 3. Top MAYBE Reasons",
  "",
  "| Reason | n |",
  "|--------|----:|",
  sprintf("| %s | %d |", maybe_reasons$maybe_reason, maybe_reasons$n),
  "",
  "---",
  "",
  "## 4. Domain Summary (INCLUDE + MAYBE)",
  "",
  "| Domain | Records flagged |",
  "|--------|----------------:|",
  sprintf("| %s | %d |", domain_summary$domain, domain_summary$n),
  "",
  "*(Records can appear in multiple domains)*",
  "",
  "---",
  "",
  "## 5. Year Distribution (INCLUDE + MAYBE)",
  "",
  "| Year | n |",
  "|------|----:|",
  sprintf("| %d | %d |", year_dist$year, year_dist$n),
  "",
  "---",
  "",
  "## 6. Missing Data (% across all records)",
  "",
  "| Column | % missing/empty |",
  "|--------|----------------:|",
  sprintf("| %s | %.1f |", missing_pct$column, missing_pct$pct_missing),
  "",
  "---",
  "",
  "## 7. Possible Duplicate DOIs",
  ""
)

if (nrow(doi_dupes) == 0) {
  report <- c(report, "No duplicate DOIs detected.", "")
} else {
  report <- c(
    report,
    sprintf("**%d DOIs appear more than once:**", nrow(doi_dupes)),
    "",
    "| DOI | n |",
    "|-----|----:|",
    sprintf("| %s | %d |", doi_dupes$doi[1:min(30, nrow(doi_dupes))],
                            doi_dupes$n[1:min(30, nrow(doi_dupes))]),
    "",
    if (nrow(doi_dupes) > 30) sprintf("*(showing top 30 of %d)*", nrow(doi_dupes)) else ""
  )
}

report <- c(
  report,
  "---",
  "",
  "## 8. Output Files",
  "",
  "| File | Records |",
  "|------|--------:|",
  sprintf("| `basket_screened_ALL.csv` | %d |", n_total),
  sprintf("| `basket_screened_INCLUDE.csv` | %d |", n_include),
  sprintf("| `basket_screened_MAYBE.csv` | %d |", n_maybe),
  sprintf("| `basket_screened_EXCLUDE.csv` | %d |", n_exclude),
  "",
  "---",
  "",
  "*Report generated automatically by screening_script.R*"
)

writeLines(report, file.path(PATH$screening_outputs, "basket_screening_report.md"))
cat("Report exported:", file.path(PATH$screening_outputs, "basket_screening_report.md"), "\n")
cat("\nDone.\n")
