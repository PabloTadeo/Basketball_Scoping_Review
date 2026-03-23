###############################################################################
# 04_prisma_flow_generator.R — PRISMA 2020 / PRISMA-ScR Flow Generator
# --------------------------------------------------------------------
# Generates PRISMA flow counts, exclusion reason tables, and a
# ready-to-use CSV for PRISMA flow diagram tools.
# Outputs: 07_prisma/prisma_counts.csv, prisma_flow_notes.md,
#          [optional] prisma_flow_diagram.html
###############################################################################

library(tidyverse)
library(stringr)
library(janitor)
library(readr)

source(file.path("03_scripts", "project_paths.R"))
assert_project_root()
ensure_dirs(PATH)

cat("============================================================\n")
cat("  04_prisma_flow_generator.R — PRISMA Flow Generator\n")
cat("============================================================\n\n")

# ===========================================================================
# 1. READ INPUTS
# ===========================================================================
f_all     <- file.path(PATH$screening_outputs, "basket_screened_ALL.csv")
f_include <- file.path(PATH$screening_outputs, "basket_screened_INCLUDE.csv")
f_exclude <- file.path(PATH$screening_outputs, "basket_screened_EXCLUDE.csv")
f_triaged <- file.path(PATH$triage, "basket_MAYBE_triaged.csv")

if (!file.exists(f_all)) stop("Missing input: ", f_all, " — run screening_script.R first.")
if (!file.exists(f_include)) stop("Missing input: ", f_include)
if (!file.exists(f_exclude)) stop("Missing input: ", f_exclude)

df_all     <- read_csv(f_all, show_col_types = FALSE)
df_include <- read_csv(f_include, show_col_types = FALSE)
df_exclude <- read_csv(f_exclude, show_col_types = FALSE)

cat("Records loaded — ALL:", nrow(df_all),
    "| INCLUDE:", nrow(df_include),
    "| EXCLUDE:", nrow(df_exclude), "\n")

# Triaged MAYBE (optional — script runs without it)
has_triage <- file.exists(f_triaged)
if (has_triage) {
  df_triaged <- read_csv(f_triaged, show_col_types = FALSE)
  cat("MAYBE triaged loaded:", nrow(df_triaged), "\n")
} else {
  cat("NOTE: basket_MAYBE_triaged.csv not found — triage section will be omitted.\n")
  df_triaged <- NULL
}

# Compute MAYBE count from ALL
n_total   <- nrow(df_all)
n_include <- nrow(df_include)
n_exclude <- nrow(df_exclude)
n_maybe   <- n_total - n_include - n_exclude

cat("\n--- Validation ---\n")
cat("  INCLUDE + MAYBE + EXCLUDE =", n_include, "+", n_maybe, "+", n_exclude,
    "=", n_include + n_maybe + n_exclude, "\n")
cat("  Total =", n_total, "\n")
cat("  Match:", ifelse(n_include + n_maybe + n_exclude == n_total, "OK", "MISMATCH"), "\n\n")

# ===========================================================================
# 2. EXCLUSION REASON TABLE
# ===========================================================================
excl_reasons <- df_exclude %>%
  mutate(exclusion_reason = coalesce(exclusion_reason, "Reason not specified")) %>%
  count(exclusion_reason, sort = TRUE) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

# ===========================================================================
# 3. TRIAGE BREAKDOWN (if available)
# ===========================================================================
triage_counts <- NULL
if (has_triage && "maybe_tier" %in% colnames(df_triaged)) {
  triage_counts <- df_triaged %>%
    count(maybe_tier, sort = TRUE) %>%
    mutate(pct = round(n / sum(n) * 100, 1))
}

# ===========================================================================
# 4. BUILD PRISMA COUNTS TABLE
# ===========================================================================
# PRISMA 2020 / PRISMA-ScR flow stages
prisma_rows <- tibble(
  stage = character(),
  n     = integer(),
  notes = character()
)

# --- IDENTIFICATION -------------------------------------------------------
prisma_rows <- prisma_rows %>% add_row(
  stage = "Identification: Records identified through database searching",
  n     = n_total,
  notes = "After deduplication (basket_ASREVIEW_FINAL.csv)"
)

prisma_rows <- prisma_rows %>% add_row(
  stage = "Identification: Duplicate records removed",
  n     = NA_integer_,
  notes = "Deduplication performed upstream (see ASReview pipeline). Enter count manually."
)

# --- SCREENING ------------------------------------------------------------
prisma_rows <- prisma_rows %>% add_row(
  stage = "Screening: Records screened (title/abstract)",
  n     = n_total,
  notes = "Automated screening with manual audit (01_audit_samples.R)"
)

prisma_rows <- prisma_rows %>% add_row(
  stage = "Screening: Records excluded at title/abstract",
  n     = n_exclude,
  notes = "Automated exclusion based on PCC criteria (see exclusion reasons below)"
)

# Individual exclusion reasons as sub-rows
for (i in seq_len(nrow(excl_reasons))) {
  prisma_rows <- prisma_rows %>% add_row(
    stage = paste0("  Exclusion reason: ", excl_reasons$exclusion_reason[i]),
    n     = excl_reasons$n[i],
    notes = paste0(excl_reasons$pct[i], "% of exclusions")
  )
}

# --- ELIGIBILITY (full-text) ---------------------------------------------
prisma_rows <- prisma_rows %>% add_row(
  stage = "Eligibility: Reports sought for full-text retrieval",
  n     = n_include + n_maybe,
  notes = "INCLUDE + MAYBE from title/abstract screening"
)

prisma_rows <- prisma_rows %>% add_row(
  stage = "Eligibility: Reports not retrieved",
  n     = NA_integer_,
  notes = "Enter count after full-text retrieval attempt"
)

prisma_rows <- prisma_rows %>% add_row(
  stage = "Eligibility: Reports assessed for eligibility (full-text)",
  n     = NA_integer_,
  notes = "Enter count after full-text screening"
)

prisma_rows <- prisma_rows %>% add_row(
  stage = "Eligibility: Reports excluded at full-text",
  n     = NA_integer_,
  notes = "Enter count and reasons after full-text screening"
)

# --- INCLUDED -------------------------------------------------------------
prisma_rows <- prisma_rows %>% add_row(
  stage = "Included: Studies included in review",
  n     = NA_integer_,
  notes = "Final count after full-text screening (enter manually)"
)

prisma_rows <- prisma_rows %>% add_row(
  stage = "Included: INCLUDE at title/abstract (pre-full-text)",
  n     = n_include,
  notes = "Records meeting all PCC criteria at title/abstract level"
)

prisma_rows <- prisma_rows %>% add_row(
  stage = "Included: MAYBE at title/abstract (pending full-text)",
  n     = n_maybe,
  notes = "Records needing full-text to verify eligibility"
)

# --- TRIAGE (supplementary) -----------------------------------------------
if (!is.null(triage_counts)) {
  prisma_rows <- prisma_rows %>% add_row(
    stage = "Triage: MAYBE sub-classification (second layer)",
    n     = sum(triage_counts$n),
    notes = "Sub-classified by 03_maybe_second_layer_triage.R"
  )
  for (i in seq_len(nrow(triage_counts))) {
    prisma_rows <- prisma_rows %>% add_row(
      stage = paste0("  Triage tier: ", triage_counts$maybe_tier[i]),
      n     = triage_counts$n[i],
      notes = paste0(triage_counts$pct[i], "% of MAYBE")
    )
  }
}

# ===========================================================================
# 5. DOMAIN DISTRIBUTION (for INCLUDE + MAYBE)
# ===========================================================================
domain_cols <- c("domain_wearables", "domain_neuromuscular",
                 "domain_ai", "domain_vr", "domain_markerless")

# Only compute for columns that exist
avail_domain_cols <- intersect(domain_cols, colnames(df_all))

if (length(avail_domain_cols) > 0) {
  included_maybe <- df_all %>%
    filter(screen_decision %in% c("INCLUDE", "MAYBE"))

  domain_dist <- included_maybe %>%
    summarise(across(all_of(avail_domain_cols), ~ sum(., na.rm = TRUE))) %>%
    pivot_longer(everything(), names_to = "domain", values_to = "n") %>%
    mutate(domain = str_remove(domain, "^domain_")) %>%
    arrange(desc(n))
}

# ===========================================================================
# 6. EXPORT prisma_counts.csv
# ===========================================================================
write_csv(prisma_rows, file.path(PATH$prisma, "prisma_counts.csv"))
cat("prisma_counts.csv exported (", nrow(prisma_rows), "rows) to", PATH$prisma, "\n")

# ===========================================================================
# 7. OPTIONAL: DiagrammeR PRISMA diagram
# ===========================================================================
diagram_generated <- FALSE

if (requireNamespace("DiagrammeR", quietly = TRUE)) {
  cat("\nDiagrammeR available — generating PRISMA flow diagram...\n")

  # Build tier text for MAYBE box
  maybe_tier_text <- ""
  if (!is.null(triage_counts)) {
    tier_lines <- paste(
      sprintf("%s: %d", triage_counts$maybe_tier, triage_counts$n),
      collapse = "\\n"
    )
    maybe_tier_text <- paste0("\\n(", tier_lines, ")")
  }

  # Top 3 exclusion reasons for diagram
  top3_excl <- excl_reasons %>% slice_head(n = 3)
  excl_text <- paste(
    sprintf("%s (n=%d)", top3_excl$exclusion_reason, top3_excl$n),
    collapse = "\\n"
  )

  diagram_code <- sprintf('
digraph PRISMA {
  graph [rankdir=TB, fontname="Helvetica", fontsize=11, nodesep=0.4, ranksep=0.6]
  node [shape=box, style="filled,rounded", fillcolor="#E8F4FD",
        fontname="Helvetica", fontsize=10, margin="0.15,0.10"]
  edge [arrowsize=0.7, color="#333333"]

  identification [label="Identification\\nRecords identified\\n(n = %d)", fillcolor="#B3D9FF"]
  screening [label="Screening\\nRecords screened\\n(title/abstract)\\n(n = %d)", fillcolor="#B3D9FF"]
  excluded [label="Records excluded\\nat title/abstract\\n(n = %d)\\n\\n%s", fillcolor="#FFCCCC"]
  sought [label="Reports sought\\nfor full-text\\n(n = %d)", fillcolor="#B3D9FF"]
  include_ta [label="INCLUDE at\\ntitle/abstract\\n(n = %d)", fillcolor="#CCE5CC"]
  maybe_ta [label="MAYBE — Needs\\nfull-text\\n(n = %d)%s", fillcolor="#FFF2CC"]
  fulltext [label="Reports assessed\\nfor eligibility\\n(full-text)\\n(n = ___)", fillcolor="#E8E8E8"]
  included [label="Studies included\\nin review\\n(n = ___)", fillcolor="#66CC66"]

  identification -> screening
  screening -> excluded
  screening -> sought
  sought -> include_ta
  sought -> maybe_ta
  include_ta -> fulltext
  maybe_ta -> fulltext
  fulltext -> included
}',
    n_total, n_total, n_exclude, excl_text,
    n_include + n_maybe, n_include, n_maybe, maybe_tier_text
  )

  tryCatch({
    grv <- DiagrammeR::grViz(diagram_code)
    # Export as HTML widget (saves as self-contained HTML)
    html_file <- file.path(PATH$prisma, "prisma_flow_diagram.html")
    htmlwidgets::saveWidget(grv, html_file, selfcontained = TRUE)
    cat("PRISMA diagram exported:", html_file, "\n")
    diagram_generated <- TRUE
  }, error = function(e) {
    cat("DiagrammeR diagram generation failed:", conditionMessage(e), "\n")
    cat("Continuing without diagram.\n")
  })
} else {
  cat("\nDiagrammeR not installed — skipping diagram generation.\n")
  cat("Use prisma_counts.csv with an online PRISMA flow tool instead.\n")
  cat("Recommended: https://estech.shinyapps.io/prisma_flowdiagram/\n")
}

# ===========================================================================
# 8. PRISMA FLOW NOTES (Markdown)
# ===========================================================================
report <- c(
  "# PRISMA Flow Notes — Basketball S&C Technology Scoping Review",
  "",
  paste0("**Date generated:** ", Sys.Date()),
  "",
  "---",
  "",
  "## 1. PRISMA 2020 / PRISMA-ScR Flow Counts",
  "",
  "### Identification",
  "",
  sprintf("- Records identified through database searching: **%d**", n_total),
  "- Duplicate records removed: **___ (enter manually from deduplication log)**",
  "",
  "### Screening (Title/Abstract)",
  "",
  sprintf("- Records screened: **%d**", n_total),
  sprintf("- Records excluded at title/abstract: **%d** (%.1f%%)",
          n_exclude, n_exclude / n_total * 100),
  sprintf("- Records passing screening: **%d** (INCLUDE: %d + MAYBE: %d)",
          n_include + n_maybe, n_include, n_maybe),
  "",
  "### Eligibility (Full-Text)",
  "",
  sprintf("- Reports sought for full-text retrieval: **%d**", n_include + n_maybe),
  "- Reports not retrieved: **___ (enter after retrieval)**",
  "- Reports assessed for eligibility (full-text): **___ (enter after full-text screening)**",
  "- Reports excluded at full-text: **___ (enter after full-text screening)**",
  "",
  "### Included",
  "",
  "- Studies included in review: **___ (enter after full-text screening)**",
  "",
  "---",
  "",
  "## 2. Title/Abstract Exclusion Reasons",
  "",
  "| Reason | n | % of exclusions |",
  "|--------|---|----------------|",
  sprintf("| %s | %d | %.1f%% |",
          excl_reasons$exclusion_reason, excl_reasons$n, excl_reasons$pct),
  sprintf("| **Total** | **%d** | **100.0%%** |", n_exclude),
  "",
  "---",
  ""
)

# MAYBE triage section
if (!is.null(triage_counts)) {
  report <- c(report,
    "## 3. MAYBE Sub-Classification (Second Layer Triage)",
    "",
    "| Tier | n | % of MAYBE | Full-Text Priority |",
    "|------|---|-----------|-------------------|",
    sprintf("| %s | %d | %.1f%% | %s |",
            triage_counts$maybe_tier,
            triage_counts$n,
            triage_counts$pct,
            case_when(
              triage_counts$maybe_tier == "MAYBE_TECH_STRONG" ~ "1 — HIGH",
              triage_counts$maybe_tier == "MAYBE_TECH_WEAK" ~ "2 — MEDIUM",
              triage_counts$maybe_tier == "MAYBE_REVIEW_CITATION_CHASE" ~ "3 — References only",
              triage_counts$maybe_tier == "MAYBE_NON_SNC_LIKELY" ~ "4 — LOW",
              TRUE ~ "—"
            )),
    sprintf("| **Total** | **%d** | **100.0%%** | |", sum(triage_counts$n)),
    "",
    "---",
    ""
  )
}

# Domain distribution section
if (length(avail_domain_cols) > 0) {
  report <- c(report,
    sprintf("## %d. Domain Distribution (INCLUDE + MAYBE)",
            ifelse(!is.null(triage_counts), 4, 3)),
    "",
    "| Domain | Records flagged |",
    "|--------|----------------|",
    sprintf("| %s | %d |", domain_dist$domain, domain_dist$n),
    "",
    "*(Records can appear in multiple domains)*",
    "",
    "---",
    ""
  )
}

# Full-text exclusion template
ft_section_num <- ifelse(!is.null(triage_counts), 5, 4)
report <- c(report,
  sprintf("## %d. Full-Text Exclusion Reasons (Template)", ft_section_num),
  "",
  "Complete this table after full-text screening:",
  "",
  "| Reason | n |",
  "|--------|---|",
  "| Not basketball population | |",
  "| No S&C technology domain | |",
  "| No quantitative S&C outcomes | |",
  "| Wrong study design (review, editorial, opinion) | |",
  "| Sample size < 5 | |",
  "| Published outside Jan 2021 – May 2025 | |",
  "| Duplicate (not caught in dedup) | |",
  "| Full text not available | |",
  "| Non-English (full text) | |",
  "| Other: ___ | |",
  "| **Total excluded at full-text** | **___** |",
  "",
  "---",
  "",
  sprintf("## %d. Reproducibility Notes", ft_section_num + 1),
  "",
  "- Automated screening script: `screening_script.R`",
  "- Audit samples: `01_audit_samples.R` (seed = 2025)",
  "- Regex diagnostics: `02_regex_refinement_diagnostics.R`",
  "- MAYBE triage: `03_maybe_second_layer_triage.R`",
  "- PRISMA flow: `04_prisma_flow_generator.R` (this script)",
  "- All scripts use `tidyverse`, `stringr`, `janitor`, `readr` (no internet/API)",
  "",
  sprintf("## %d. Output Files", ft_section_num + 2),
  "",
  "| File | Description |",
  "|------|-------------|",
  "| `prisma_counts.csv` | Machine-readable PRISMA flow counts |",
  "| `prisma_flow_notes.md` | This report (human-readable) |"
)

if (diagram_generated) {
  report <- c(report,
    "| `prisma_flow_diagram.html` | Interactive PRISMA flow diagram |"
  )
}

report <- c(report,
  "",
  "### For PRISMA diagram generation:",
  "",
  "- **Online tool:** Upload `prisma_counts.csv` to [PRISMA Flow Diagram Generator](https://estech.shinyapps.io/prisma_flowdiagram/)",
  "- **R package:** `PRISMA2020::PRISMA_flowdiagram()` (install separately if needed)",
  "- **Manual:** Use counts above in any diagramming tool (PowerPoint, draw.io, etc.)",
  "",
  "---",
  "",
  "*Generated by 04_prisma_flow_generator.R*"
)

writeLines(report, file.path(PATH$prisma, "prisma_flow_notes.md"))
cat("\nprisma_flow_notes.md exported to", PATH$prisma, "\n")

# ===========================================================================
# RUN SUMMARY
# ===========================================================================
cat("\n============ RUN SUMMARY ============\n")
cat("  Total records            :", n_total, "\n")
cat("  INCLUDE (title/abstract) :", n_include, "\n")
cat("  MAYBE (needs full-text)  :", n_maybe, "\n")
cat("  EXCLUDE (title/abstract) :", n_exclude, "\n")
cat("  Full-text pool           :", n_include + n_maybe, "\n")
if (!is.null(triage_counts)) {
  cat("  ---\n")
  cat("  MAYBE triage breakdown:\n")
  for (i in seq_len(nrow(triage_counts))) {
    cat(sprintf("    %-30s: %d\n", triage_counts$maybe_tier[i], triage_counts$n[i]))
  }
}
cat("  ---\n")
cat("  Top exclusion reasons:\n")
for (i in seq_len(min(5, nrow(excl_reasons)))) {
  cat(sprintf("    %-45s: %d\n", excl_reasons$exclusion_reason[i], excl_reasons$n[i]))
}
cat("  ---\n")
cat("  PRISMA stages in CSV     :", nrow(prisma_rows), "\n")
cat("  Diagram generated        :", ifelse(diagram_generated, "YES", "NO (use prisma_counts.csv)"), "\n")
cat("  ---\n")
cat("  Files written:\n")
cat("   ", file.path(PATH$prisma, "prisma_counts.csv"), "\n")
cat("   ", file.path(PATH$prisma, "prisma_flow_notes.md"), "\n")
if (diagram_generated) cat("   ", file.path(PATH$prisma, "prisma_flow_diagram.html"), "\n")
cat("=====================================\n")
cat("Done.\n")
