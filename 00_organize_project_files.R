###############################################################################
# 00_organize_project_files.R — Project File Organization & Routing
# ------------------------------------------------------------------
# Creates a standardised folder structure for the Basketball S&C Technology
# Scoping Review and moves all existing files to their correct locations.
#
# IDEMPOTENT: safe to run multiple times. Never overwrites; renames with
# timestamp suffix if collision detected. Full log written to CSV.
#
# Outputs: folder structure + 00_admin/file_organization_log.csv
#                            + 00_admin/PROJECT_MAP.md
###############################################################################

library(tidyverse)
library(stringr)
library(readr)

cat("============================================================\n")
cat("  00_organize_project_files.R — Project File Organizer\n")
cat("============================================================\n\n")

# ===========================================================================
# 0. CONFIGURATION
# ===========================================================================
# Working directory = project root
wd <- getwd()
cat("Working directory:", wd, "\n\n")

timestamp_suffix <- format(Sys.time(), "%Y%m%d_%H%M%S")

# ===========================================================================
# 1. DEFINE FOLDER STRUCTURE
# ===========================================================================
folders <- c(
  "00_admin",
  "01_input_raw",
  "01_input_raw/asreview_project",
  "02_screening_outputs",
  "03_scripts",
  "04_audit_QA",
  "05_maybe_triage",
  "06_fulltext",
  "07_prisma",
  "08_reports_diagnostics",
  "99_archive"
)

cat("--- Creating folder structure ---\n")
for (folder in folders) {
  full_path <- file.path(wd, folder)
  if (!dir.exists(full_path)) {
    dir.create(full_path, recursive = TRUE)
    cat("  CREATED:", folder, "\n")
  } else {
    cat("  EXISTS :", folder, "\n")
  }
}
cat("\n")

# ===========================================================================
# 2. INITIALISE LOG
# ===========================================================================
log_df <- tibble(
  timestamp = character(),
  action    = character(),
  file      = character(),
  from      = character(),
  to        = character(),
  status    = character(),
  message   = character()
)

add_log <- function(action, file, from, to, status, message = "") {
  log_df <<- log_df %>% add_row(
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    action    = action,
    file      = file,
    from      = from,
    to        = to,
    status    = status,
    message   = message
  )
}

# ===========================================================================
# 3. DEFINE ROUTING TABLE (file → destination folder)
# ===========================================================================
# Each entry: file name (basename) -> target folder (relative to WD)
routing <- tribble(
  ~file,                                    ~dest,


  # ── 01_input_raw: master deduped dataset ─────────────────────────────────
  "basket_ASREVIEW_FINAL.csv",              "01_input_raw",

  # ── 01_input_raw/asreview_project: upstream ASReview files ───────────────
  "basket_ASREVIEW_FIXED_LOCAL.csv",        "01_input_raw/asreview_project",
  "basket_ASREVIEW_READY.ris",              "01_input_raw/asreview_project",
  "basket_GOLDEN_READY.ris",                "01_input_raw/asreview_project",
  "basket_MASTER_NO_RETRACTED.ris",         "01_input_raw/asreview_project",
  "basket_clean_FINAL.ris",                 "01_input_raw/asreview_project",
  "basket_nuclear_clean.ris",               "01_input_raw/asreview_project",
  "basket_raw.ris",                         "01_input_raw/asreview_project",
  "temp_basket_sanitized.ris",              "01_input_raw/asreview_project",
  "basket_scoping_review.asreview",         "01_input_raw/asreview_project",
  "Review_Agility_Manipulation_2026.asreview", "01_input_raw/asreview_project",

  # ── 02_screening_outputs: results of screening_script.R ──────────────────
  "basket_screened_ALL.csv",                "02_screening_outputs",
  "basket_screened_INCLUDE.csv",            "02_screening_outputs",
  "basket_screened_MAYBE.csv",              "02_screening_outputs",
  "basket_screened_EXCLUDE.csv",            "02_screening_outputs",
  "basket_screening_report.md",             "02_screening_outputs",

  # ── 03_scripts: all R scripts (except this one) ─────────────────────────
  "screening_script.R",                     "03_scripts",
  "01_audit_samples.R",                     "03_scripts",
  "02_regex_refinement_diagnostics.R",      "03_scripts",
  "03_maybe_second_layer_triage.R",         "03_scripts",
  "04_prisma_flow_generator.R",             "03_scripts",
  "05_audit_QA_kappa_PRISMA.R",             "03_scripts",
  "lexicons_config.R",                      "03_scripts",
  "ASReview_Prioritization_Script.R",       "03_scripts",
  "ASReview_Validation_and_Batching.R",     "03_scripts",

  # ── 04_audit_QA: audit samples + QA outputs ─────────────────────────────
  "audit_INCLUDE_75.csv",                   "04_audit_QA",
  "audit_MAYBE_75.csv",                     "04_audit_QA",
  "audit_EXCLUDE_no_basketball_75.csv",     "04_audit_QA",
  "audit_instructions.md",                  "04_audit_QA",
  "audit_QA_merged.csv",                    "04_audit_QA",
  "audit_QA_report.md",                     "04_audit_QA",
  "audit_confusion_algo_vs_r1.csv",         "04_audit_QA",
  "audit_confusion_r1_vs_r2.csv",           "04_audit_QA",
  "audit_metrics_summary.csv",              "04_audit_QA",

  # ── 05_maybe_triage: MAYBE sub-classification ───────────────────────────
  "basket_MAYBE_triaged.csv",               "05_maybe_triage",
  "MAYBE_TECH_STRONG.csv",                  "05_maybe_triage",
  "MAYBE_TECH_WEAK.csv",                    "05_maybe_triage",
  "MAYBE_REVIEW_CITATION_CHASE.csv",        "05_maybe_triage",
  "MAYBE_NON_SNC_LIKELY.csv",               "05_maybe_triage",
  "maybe_triage_report.md",                 "05_maybe_triage",

  # ── 06_fulltext: full-text screening template + vocab ────────────────────
  "fulltext_screening_template.csv",        "06_fulltext",
  "fulltext_exclusion_vocab.md",            "06_fulltext",

  # ── 07_prisma: PRISMA flow outputs ──────────────────────────────────────
  "prisma_counts.csv",                      "07_prisma",
  "prisma_flow_notes.md",                   "07_prisma",
  "prisma_flow_diagram.html",               "07_prisma",

  # ── 08_reports_diagnostics: diagnostic reports ──────────────────────────
  "regex_diagnostic_report.md",             "08_reports_diagnostics",

  # ── 99_archive: legacy / intermediate files ─────────────────────────────
  "analisis_errores_falsos_negativos.csv",  "99_archive",
  "articulos_etiquetados.csv",              "99_archive",
  "lote_1_top50_registro.csv",              "99_archive",
  "lote_para_claude_1.txt",                 "99_archive",
  "metricas_para_manuscrito.csv",           "99_archive",
  "prioridad_para_revisar.csv",             "99_archive",
  "not_revelant_waves_chart.png",           "99_archive",
  "progress_density_chart.png",             "99_archive",
  "progress_recall_chart.png",              "99_archive"
)

# Also route any Rmd files
rmd_routing <- tribble(
  ~file,                    ~dest,
  "Basketball_review.Rmd",  "99_archive"
)
routing <- bind_rows(routing, rmd_routing)

# ===========================================================================
# 4. MOVE FILES (with collision protection)
# ===========================================================================
cat("--- Routing files ---\n")

counters <- list(moved = 0, already_in_place = 0, not_found = 0,
                 collision_renamed = 0, failed = 0)

move_file_safe <- function(filename, dest_folder) {
  # Check multiple source locations (root WD + Parte 1 subfolder)
  source_candidates <- c(
    file.path(wd, filename),
    file.path(wd, "Parte 1", filename)
  )

  source_path <- NA_character_
  for (candidate in source_candidates) {
    if (file.exists(candidate)) {
      source_path <- candidate
      break
    }
  }

  dest_dir  <- file.path(wd, dest_folder)
  dest_path <- file.path(dest_dir, filename)

  # File not found anywhere
 if (is.na(source_path)) {
    # Check if already at destination (moved in a previous run)
    if (file.exists(dest_path)) {
      add_log("skip", filename, dest_folder, dest_folder, "already_in_place",
              "File already at destination")
      counters$already_in_place <<- counters$already_in_place + 1
      cat("  SKIP (already there):", filename, "->", dest_folder, "\n")
      return(invisible(NULL))
    }
    add_log("skip", filename, "?", dest_folder, "not_found",
            "File not found in WD root or Parte 1")
    counters$not_found <<- counters$not_found + 1
    cat("  NOT FOUND:", filename, "\n")
    return(invisible(NULL))
  }

  # Source == Destination (already in place)
  if (normalizePath(source_path, mustWork = FALSE) ==
      normalizePath(dest_path, mustWork = FALSE)) {
    add_log("skip", filename, dest_folder, dest_folder, "already_in_place",
            "Source and destination are the same")
    counters$already_in_place <<- counters$already_in_place + 1
    cat("  SKIP (same path):", filename, "\n")
    return(invisible(NULL))
  }

  # Collision: file exists at destination with same name
  if (file.exists(dest_path)) {
    # Check if identical (same size + modification time close)
    src_info  <- file.info(source_path)
    dest_info <- file.info(dest_path)
    if (!is.na(src_info$size) && !is.na(dest_info$size) &&
        src_info$size == dest_info$size) {
      # Same size — likely duplicate from previous run; skip
      add_log("skip", filename, dirname(source_path), dest_folder,
              "already_in_place", "Identical file already at destination (same size)")
      counters$already_in_place <<- counters$already_in_place + 1
      cat("  SKIP (identical at dest):", filename, "\n")
      return(invisible(NULL))
    }

    # Different file — rename with timestamp
    ext <- tools::file_ext(filename)
    base <- tools::file_path_sans_ext(filename)
    new_name <- paste0(base, "_", timestamp_suffix, ".", ext)
    dest_path <- file.path(dest_dir, new_name)
    add_log("rename", filename, dirname(source_path), dest_folder,
            "collision_renamed",
            paste("Destination existed; renamed to", new_name))
    counters$collision_renamed <<- counters$collision_renamed + 1
    cat("  COLLISION:", filename, "-> renamed to", new_name, "\n")
  }

  # Move: try file.rename first (atomic on same filesystem)
  move_ok <- tryCatch({
    file.rename(source_path, dest_path)
  }, error = function(e) FALSE)

  if (isTRUE(move_ok)) {
    add_log("move", filename, dirname(source_path), dest_folder, "success",
            "Moved via file.rename()")
    counters$moved <<- counters$moved + 1
    cat("  MOVED:", filename, "->", dest_folder, "\n")
  } else {
    # Fallback: copy + remove
    copy_ok <- file.copy(source_path, dest_path, overwrite = FALSE)
    if (copy_ok) {
      file.remove(source_path)
      add_log("move", filename, dirname(source_path), dest_folder, "success",
              "Moved via copy+remove fallback")
      counters$moved <<- counters$moved + 1
      cat("  MOVED (copy):", filename, "->", dest_folder, "\n")
    } else {
      add_log("move", filename, dirname(source_path), dest_folder, "failed",
              "Both file.rename() and file.copy() failed")
      counters$failed <<- counters$failed + 1
      cat("  FAILED:", filename, "\n")
    }
  }
}

# Execute routing
for (i in seq_len(nrow(routing))) {
  move_file_safe(routing$file[i], routing$dest[i])
}

# ===========================================================================
# 5. HANDLE REMAINING UNROUTED FILES
# ===========================================================================
cat("\n--- Checking for unrouted files in root ---\n")

# Files that should stay in root
keep_in_root <- c(
  "00_organize_project_files.R",   # this script
  ".DS_Store",
  ".Rhistory",
  ".Rprofile",
  ".Renviron"
)

root_files <- list.files(wd, all.files = FALSE, recursive = FALSE)
# Exclude directories
root_files <- root_files[!file.info(file.path(wd, root_files))$isdir]
# Exclude files we keep in root
unrouted <- root_files[!root_files %in% keep_in_root]

if (length(unrouted) > 0) {
  cat("  Unrouted files remaining in root:", length(unrouted), "\n")
  for (f in unrouted) {
    cat("    -", f, "\n")
    add_log("unrouted", f, ".", ".", "warning",
            "File remains in root — no routing rule defined")
  }
} else {
  cat("  All files routed successfully.\n")
}

# ===========================================================================
# 6. HANDLE "Parte 1" DIRECTORY
# ===========================================================================
parte1_dir <- file.path(wd, "Parte 1")
if (dir.exists(parte1_dir)) {
  remaining_p1 <- list.files(parte1_dir, all.files = FALSE)
  if (length(remaining_p1) == 0) {
    # Empty — remove it
    unlink(parte1_dir, recursive = TRUE)
    add_log("cleanup", "Parte 1/", ".", ".", "success",
            "Empty 'Parte 1' directory removed")
    cat("\n  Removed empty 'Parte 1/' directory.\n")
  } else {
    cat("\n  'Parte 1/' still has", length(remaining_p1), "files:\n")
    for (f in remaining_p1) {
      cat("    -", f, "\n")
      add_log("unrouted", f, "Parte 1", "Parte 1", "warning",
              "File remains in Parte 1 — no routing rule defined")
    }
  }
}

# ===========================================================================
# 7. WRITE LOG
# ===========================================================================
log_path <- file.path(wd, "00_admin", "file_organization_log.csv")
write_csv(log_df, log_path)
cat("\nLog written:", log_path, "(", nrow(log_df), "entries)\n")

# ===========================================================================
# 8. GENERATE PROJECT_MAP.md
# ===========================================================================
project_map <- c(
  "# PROJECT MAP — Basketball S&C Technology Scoping Review",
  "",
  paste0("**Generated:** ", Sys.Date()),
  paste0("**Working directory:** `", wd, "`"),
  "",
  "---",
  "",
  "## Folder Structure",
  "",
  "```",
  "Basketball_Scoping_Review/",
  "|-- 00_admin/                    Project administration & logs",
  "|   |-- file_organization_log.csv    File routing audit trail",
  "|   |-- PROJECT_MAP.md               This file",
  "|",
  "|-- 01_input_raw/                Raw/master inputs (DO NOT MODIFY)",
  "|   |-- basket_ASREVIEW_FINAL.csv    Source of truth: deduped dataset",
  "|   |-- asreview_project/            ASReview project files (.ris, .asreview)",
  "|",
  "|-- 02_screening_outputs/        Results of automated title/abstract screening",
  "|   |-- basket_screened_ALL.csv      All records + flags + decisions",
  "|   |-- basket_screened_INCLUDE.csv  Records classified INCLUDE",
  "|   |-- basket_screened_MAYBE.csv    Records classified MAYBE",
  "|   |-- basket_screened_EXCLUDE.csv  Records classified EXCLUDE",
  "|   |-- basket_screening_report.md   Screening summary report",
  "|",
  "|-- 03_scripts/                  All R scripts (reproducibility)",
  "|   |-- screening_script.R           Main screening engine",
  "|   |-- 01_audit_samples.R           Audit sample generation",
  "|   |-- 02_regex_refinement_diagnostics.R  Regex diagnostics",
  "|   |-- 03_maybe_second_layer_triage.R     MAYBE sub-classification",
  "|   |-- 04_prisma_flow_generator.R   PRISMA flow counts",
  "|   |-- 05_audit_QA_kappa_PRISMA.R   QA + kappa + full-text template",
  "|   |-- lexicons_config.R            Centralised term lexicons",
  "|   |-- ASReview_*.R                 Legacy ASReview pipeline scripts",
  "|",
  "|-- 04_audit_QA/                 Human audit & inter-rater agreement",
  "|   |-- audit_*_75.csv               Stratified random samples (75 each)",
  "|   |-- audit_instructions.md        Reviewer instructions",
  "|   |-- audit_QA_merged.csv          Merged audit dataset (225 rows)",
  "|   |-- audit_QA_report.md           QA report with kappa & error rates",
  "|   |-- audit_confusion_*.csv        Confusion matrices",
  "|   |-- audit_metrics_summary.csv    Summary metrics table",
  "|",
  "|-- 05_maybe_triage/             Second-layer MAYBE classification",
  "|   |-- basket_MAYBE_triaged.csv     All MAYBE with tier labels",
  "|   |-- MAYBE_TECH_STRONG.csv        Priority 1: tech + context + outcome",
  "|   |-- MAYBE_TECH_WEAK.csv          Priority 2: tech but incomplete",
  "|   |-- MAYBE_REVIEW_CITATION_CHASE.csv  Priority 3: reviews for refs",
  "|   |-- MAYBE_NON_SNC_LIKELY.csv     Priority 4: likely non-S&C",
  "|   |-- maybe_triage_report.md       Triage summary report",
  "|",
  "|-- 06_fulltext/                 Full-text screening workspace",
  "|   |-- fulltext_screening_template.csv  Master template (4230 records)",
  "|   |-- fulltext_exclusion_vocab.md      Controlled exclusion vocabulary",
  "|",
  "|-- 07_prisma/                   PRISMA 2020 / PRISMA-ScR outputs",
  "|   |-- prisma_counts.csv            Machine-readable flow counts",
  "|   |-- prisma_flow_notes.md         Human-readable flow notes",
  "|   |-- prisma_flow_diagram.html     Interactive flow diagram",
  "|",
  "|-- 08_reports_diagnostics/      Diagnostic & refinement reports",
  "|   |-- regex_diagnostic_report.md   Regex coverage analysis",
  "|",
  "|-- 99_archive/                  Legacy / intermediate files (reference only)",
  "|   |-- (ASReview batch files, early pilot outputs, etc.)",
  "|",
  "|-- 00_organize_project_files.R  THIS script (stays in root)",
  "```",
  "",
  "---",
  "",
  "## Source of Truth (per phase)",
  "",
  "| Phase | Source of Truth | Location |",
  "|-------|----------------|----------|",
  "| Raw input | `basket_ASREVIEW_FINAL.csv` | `01_input_raw/` |",
  "| Screening | `basket_screened_ALL.csv` | `02_screening_outputs/` |",
  "| Audit QA | `audit_QA_merged.csv` | `04_audit_QA/` |",
  "| MAYBE triage | `basket_MAYBE_triaged.csv` | `05_maybe_triage/` |",
  "| Full-text | `fulltext_screening_template.csv` | `06_fulltext/` |",
  "| PRISMA flow | `prisma_counts.csv` | `07_prisma/` |",
  "",
  "---",
  "",
  "## Script Execution Order",
  "",
  "```",
  "Step 0:  00_organize_project_files.R   (run once to set up folders)",
  "Step 1:  screening_script.R            (main automated screening)",
  "Step 2:  01_audit_samples.R            (generate audit samples)",
  "Step 3:  02_regex_refinement_diagnostics.R (diagnose regex coverage)",
  "Step 4:  03_maybe_second_layer_triage.R    (sub-classify MAYBE)",
  "Step 5:  04_prisma_flow_generator.R    (PRISMA counts + diagram)",
  "Step 6:  05_audit_QA_kappa_PRISMA.R    (QA metrics + full-text template)",
  "         [HUMAN: review audit CSVs, fill human_decision columns]",
  "Step 7:  05_audit_QA_kappa_PRISMA.R    (re-run after human review)",
  "         [HUMAN: full-text screening using template in 06_fulltext/]",
  "Step 8:  04_prisma_flow_generator.R    (re-run with final counts)",
  "```",
  "",
  "---",
  "",
  "## Important Notes",
  "",
  "1. **Scripts read from organised paths.** After running this organizer,",
  "   update script `setwd()` or use relative paths from the project root.",
  "   Scripts 01-05 expect input CSVs in the working directory. Either:",
  "   - Set WD to `02_screening_outputs/` when running screening scripts, OR",
  "   - Copy needed inputs to WD before running, OR",
  "   - Modify scripts to use `file.path()` with subfolder paths.",
  "",
  "2. **Never modify files in `01_input_raw/`.** This is the immutable source.",
  "",
  "3. **`99_archive/` is reference only.** Do not depend on these files for",
  "   any reproducible pipeline step.",
  "",
  "4. **Audit files in `04_audit_QA/`** will be edited by human reviewers.",
  "   After review, re-run `05_audit_QA_kappa_PRISMA.R` from `04_audit_QA/`",
  "   (or copy the files back to WD).",
  "",
  "---",
  "",
  "*Generated by 00_organize_project_files.R*"
)

map_path <- file.path(wd, "00_admin", "PROJECT_MAP.md")
writeLines(project_map, map_path)
cat("PROJECT_MAP.md written:", map_path, "\n")

# ===========================================================================
# 9. INVENTORY SUMMARY
# ===========================================================================
cat("\n============ INVENTORY SUMMARY ============\n")
cat(sprintf("  Files moved              : %d\n", counters$moved))
cat(sprintf("  Already in place (skip)  : %d\n", counters$already_in_place))
cat(sprintf("  Not found (warning)      : %d\n", counters$not_found))
cat(sprintf("  Collision renamed        : %d\n", counters$collision_renamed))
cat(sprintf("  Failed                   : %d\n", counters$failed))
cat(sprintf("  Unrouted in root         : %d\n", length(unrouted)))
cat(sprintf("  Total routing rules      : %d\n", nrow(routing)))
cat(sprintf("  Log entries              : %d\n", nrow(log_df)))
cat("=============================================\n")

# Final directory listing
cat("\n--- Final folder contents ---\n")
for (folder in folders) {
  full_path <- file.path(wd, folder)
  if (dir.exists(full_path)) {
    files_in <- list.files(full_path, recursive = FALSE)
    cat(sprintf("  %s/ (%d files)\n", folder, length(files_in)))
  }
}

cat("\nDone.\n")
