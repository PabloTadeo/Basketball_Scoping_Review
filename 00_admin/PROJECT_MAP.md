# PROJECT MAP — Basketball S&C Technology Scoping Review

**Generated:** 2026-03-23
**Working directory:** `/Volumes/ADATA HD710 PRO/Basketball_Scoping_Review`

---

## Folder Structure

```
Basketball_Scoping_Review/
|-- 00_admin/                    Project administration & logs
|   |-- file_organization_log.csv    File routing audit trail
|   |-- PROJECT_MAP.md               This file
|
|-- 01_input_raw/                Raw/master inputs (DO NOT MODIFY)
|   |-- basket_ASREVIEW_FINAL.csv    Source of truth: deduped dataset
|   |-- asreview_project/            ASReview project files (.ris, .asreview)
|
|-- 02_screening_outputs/        Results of automated title/abstract screening
|   |-- basket_screened_ALL.csv      All records + flags + decisions
|   |-- basket_screened_INCLUDE.csv  Records classified INCLUDE
|   |-- basket_screened_MAYBE.csv    Records classified MAYBE
|   |-- basket_screened_EXCLUDE.csv  Records classified EXCLUDE
|   |-- basket_screening_report.md   Screening summary report
|
|-- 03_scripts/                  All R scripts (reproducibility)
|   |-- screening_script.R           Main screening engine
|   |-- 01_audit_samples.R           Audit sample generation
|   |-- 02_regex_refinement_diagnostics.R  Regex diagnostics
|   |-- 03_maybe_second_layer_triage.R     MAYBE sub-classification
|   |-- 04_prisma_flow_generator.R   PRISMA flow counts
|   |-- 05_audit_QA_kappa_PRISMA.R   QA + kappa + full-text template
|   |-- lexicons_config.R            Centralised term lexicons
|   |-- ASReview_*.R                 Legacy ASReview pipeline scripts
|
|-- 04_audit_QA/                 Human audit & inter-rater agreement
|   |-- audit_*_75.csv               Stratified random samples (75 each)
|   |-- audit_instructions.md        Reviewer instructions
|   |-- audit_QA_merged.csv          Merged audit dataset (225 rows)
|   |-- audit_QA_report.md           QA report with kappa & error rates
|   |-- audit_confusion_*.csv        Confusion matrices
|   |-- audit_metrics_summary.csv    Summary metrics table
|
|-- 05_maybe_triage/             Second-layer MAYBE classification
|   |-- basket_MAYBE_triaged.csv     All MAYBE with tier labels
|   |-- MAYBE_TECH_STRONG.csv        Priority 1: tech + context + outcome
|   |-- MAYBE_TECH_WEAK.csv          Priority 2: tech but incomplete
|   |-- MAYBE_REVIEW_CITATION_CHASE.csv  Priority 3: reviews for refs
|   |-- MAYBE_NON_SNC_LIKELY.csv     Priority 4: likely non-S&C
|   |-- maybe_triage_report.md       Triage summary report
|
|-- 06_fulltext/                 Full-text screening workspace
|   |-- fulltext_screening_template.csv  Master template (4230 records)
|   |-- fulltext_exclusion_vocab.md      Controlled exclusion vocabulary
|
|-- 07_prisma/                   PRISMA 2020 / PRISMA-ScR outputs
|   |-- prisma_counts.csv            Machine-readable flow counts
|   |-- prisma_flow_notes.md         Human-readable flow notes
|   |-- prisma_flow_diagram.html     Interactive flow diagram
|
|-- 08_reports_diagnostics/      Diagnostic & refinement reports
|   |-- regex_diagnostic_report.md   Regex coverage analysis
|
|-- 99_archive/                  Legacy / intermediate files (reference only)
|   |-- (ASReview batch files, early pilot outputs, etc.)
|
|-- 00_organize_project_files.R  THIS script (stays in root)
```

---

## Source of Truth (per phase)

| Phase | Source of Truth | Location |
|-------|----------------|----------|
| Raw input | `basket_ASREVIEW_FINAL.csv` | `01_input_raw/` |
| Screening | `basket_screened_ALL.csv` | `02_screening_outputs/` |
| Audit QA | `audit_QA_merged.csv` | `04_audit_QA/` |
| MAYBE triage | `basket_MAYBE_triaged.csv` | `05_maybe_triage/` |
| Full-text | `fulltext_screening_template.csv` | `06_fulltext/` |
| PRISMA flow | `prisma_counts.csv` | `07_prisma/` |

---

## Script Execution Order

```
Step 0:  00_organize_project_files.R   (run once to set up folders)
Step 1:  screening_script.R            (main automated screening)
Step 2:  01_audit_samples.R            (generate audit samples)
Step 3:  02_regex_refinement_diagnostics.R (diagnose regex coverage)
Step 4:  03_maybe_second_layer_triage.R    (sub-classify MAYBE)
Step 5:  04_prisma_flow_generator.R    (PRISMA counts + diagram)
Step 6:  05_audit_QA_kappa_PRISMA.R    (QA metrics + full-text template)
         [HUMAN: review audit CSVs, fill human_decision columns]
Step 7:  05_audit_QA_kappa_PRISMA.R    (re-run after human review)
         [HUMAN: full-text screening using template in 06_fulltext/]
Step 8:  04_prisma_flow_generator.R    (re-run with final counts)
```

---

## Important Notes

1. **Scripts read from organised paths.** After running this organizer,
   update script `setwd()` or use relative paths from the project root.
   Scripts 01-05 expect input CSVs in the working directory. Either:
   - Set WD to `02_screening_outputs/` when running screening scripts, OR
   - Copy needed inputs to WD before running, OR
   - Modify scripts to use `file.path()` with subfolder paths.

2. **Never modify files in `01_input_raw/`.** This is the immutable source.

3. **`99_archive/` is reference only.** Do not depend on these files for
   any reproducible pipeline step.

4. **Audit files in `04_audit_QA/`** will be edited by human reviewers.
   After review, re-run `05_audit_QA_kappa_PRISMA.R` from `04_audit_QA/`
   (or copy the files back to WD).

---

*Generated by 00_organize_project_files.R*
