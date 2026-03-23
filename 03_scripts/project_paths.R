###############################################################################
# project_paths.R — Central Path Configuration
# ---------------------------------------------
# Defines all I/O paths for the Basketball S&C Scoping Review.
# Every script sources this file first. Run from project root.
###############################################################################

# ===========================================================================
# PATH REGISTRY
# ===========================================================================
PATH <- list(
  root               = getwd(),
  admin              = file.path(getwd(), "00_admin"),
  input_raw          = file.path(getwd(), "01_input_raw"),
  screening_outputs  = file.path(getwd(), "02_screening_outputs"),
  scripts            = file.path(getwd(), "03_scripts"),
  audit              = file.path(getwd(), "04_audit_QA"),
  triage             = file.path(getwd(), "05_maybe_triage"),
  fulltext           = file.path(getwd(), "06_fulltext"),
  prisma             = file.path(getwd(), "07_prisma"),
  diagnostics        = file.path(getwd(), "08_reports_diagnostics"),
  archive            = file.path(getwd(), "99_archive")
)

# ===========================================================================
# HELPER: assert we are in the project root
# ===========================================================================
assert_project_root <- function() {
  marker <- file.path(PATH$input_raw, "basket_ASREVIEW_FINAL.csv")
  if (!dir.exists(PATH$input_raw)) {
    stop(
      "\n",
      "  ERROR: Directory '01_input_raw/' not found.\n",
      "  You must run this script from the project root:\n",
      "    setwd('/path/to/Basketball_Scoping_Review')\n",
      "  Current WD: ", getwd(), "\n",
      call. = FALSE
    )
  }
  if (!file.exists(marker)) {
    stop(
      "\n",
      "  ERROR: basket_ASREVIEW_FINAL.csv not found in 01_input_raw/.\n",
      "  Ensure the project has been organised (00_organize_project_files.R).\n",
      "  Current WD: ", getwd(), "\n",
      call. = FALSE
    )
  }
  cat("  Project root verified:", PATH$root, "\n")
  invisible(TRUE)
}

# ===========================================================================
# HELPER: create all directories if missing (idempotent)
# ===========================================================================
ensure_dirs <- function(path_list) {
  for (nm in names(path_list)) {
    d <- path_list[[nm]]
    if (!dir.exists(d)) {
      dir.create(d, recursive = TRUE, showWarnings = FALSE)
      cat("  Created directory:", d, "\n")
    }
  }
  invisible(TRUE)
}

# ===========================================================================
# OPTIONAL: Quick sanity test (uncomment to run)
# ===========================================================================
# cat("\n--- project_paths.R sanity test ---\n")
# assert_project_root()
# ensure_dirs(PATH)
# cat("PATH entries:\n")
# for (nm in names(PATH)) {
#   exists_flag <- ifelse(dir.exists(PATH[[nm]]), "OK", "MISSING")
#   cat(sprintf("  %-20s: %s [%s]\n", nm, PATH[[nm]], exists_flag))
# }
# cat("--- end sanity test ---\n")
