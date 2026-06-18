# =============================================================================
# 00_run_all.R — Orchestrator for the full Chapter 5 chart + table pipeline
# =============================================================================
# Sources every script in the correct order to regenerate all eight charts
# (5.1, 5.2, 5.3, 5.3ბ, 5.4, 5.5, 5.6, 5.7, 5.8) and three regression tables
# (5.1, 5.2, 5.3) from the Excel files Stata exported.
#
# Run order:
#   01_setup_and_data.R       — load packages + read all Excel data
#   02_chart_helpers.R         — palette, theme, save_pp(), helper functions
#   03_chart_5_1_cohort.R      — Chart 5.1
#   03_chart_5_2_identity.R    — Chart 5.2
#   03_chart_5_3_h1_cohort.R   — Chart 5.3 (predicted probability)
#   03_chart_5_3b_within_party_cohort.R  — Chart 5.3ბ (descriptive)
#   03_chart_5_4_h2_system_eval.R        — Chart 5.4
#   03_chart_5_5_h3a_issue.R             — Chart 5.5
#   03_chart_5_6_h3b_edu.R               — Chart 5.6
#   03_chart_5_7_h3c_identity.R          — Chart 5.7
#   03_chart_5_8_h3c_tondu.R             — Chart 5.8
#   04_regression_tables.R    — Tables 5.1, 5.2, 5.3
#
# Each script's errors are caught individually so one failure does not stop
# the rest. A summary of successes and failures prints at the end.
#
# Usage in RStudio:
#   1. Open this file (Session > Set Working Directory > To Source File Location)
#   2. Click "Source" (or Ctrl+Shift+S)
# =============================================================================

# ---------------------------------------------------------------------------
# Configuration
# ---------------------------------------------------------------------------

scripts <- c(
  "01_setup_and_data.R",
  "02_chart_helpers.R",
  "03_chart_5_1_cohort.R",
  "03_chart_5_2_identity.R",
  "03_chart_5_3_h1_cohort.R",
  "03_chart_5_3b_within_party_cohort.R",
  "03_chart_5_4_h2_system_eval.R",
  "03_chart_5_5_h3a_issue.R",
  "03_chart_5_6_h3b_edu.R",
  "03_chart_5_7_h3c_identity.R",
  "03_chart_5_8_h3c_tondu.R",
  "04_regression_tables.R"
)


# ---------------------------------------------------------------------------
# Source each script with error handling
# ---------------------------------------------------------------------------

results <- data.frame(
  script  = character(0),
  status  = character(0),
  message = character(0),
  stringsAsFactors = FALSE
)

for (s in scripts) {
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("Running: ", s, "\n", sep = "")
  cat(strrep("=", 70), "\n", sep = "")

  if (!file.exists(s)) {
    results <- rbind(results, data.frame(
      script = s, status = "MISSING",
      message = "File not found in working directory.",
      stringsAsFactors = FALSE))
    cat("  [MISSING] ", s, "\n", sep = "")
    next
  }

  # Collect warnings non-destructively (do NOT abort on warning — many
  # warnings, e.g. "font family not found in Windows font database", are
  # benign because the chart is rendered via the Cairo/svglite backends).
  warnings_collected <- character(0)

  outcome <- tryCatch({
    withCallingHandlers(
      source(s, encoding = "UTF-8", local = FALSE),
      warning = function(w) {
        warnings_collected <<- c(warnings_collected, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (length(warnings_collected) > 0) {
      paste0("OK (warnings: ",
             paste(unique(warnings_collected), collapse = "; "), ")")
    } else {
      "OK"
    }
  }, error = function(e) {
    paste0("ERROR: ", conditionMessage(e))
  })

  status <- if (startsWith(outcome, "ERROR")) "FAILED" else "OK"
  results <- rbind(results, data.frame(
    script = s, status = status, message = outcome,
    stringsAsFactors = FALSE))
}


# ---------------------------------------------------------------------------
# Summary
# ---------------------------------------------------------------------------

cat("\n\n", strrep("=", 70), "\n", sep = "")
cat("PIPELINE SUMMARY\n")
cat(strrep("=", 70), "\n", sep = "")

ok_count   <- sum(results$status == "OK")
fail_count <- sum(results$status %in% c("FAILED", "MISSING"))

for (i in seq_len(nrow(results))) {
  marker <- switch(results$status[i],
                   "OK"      = "[ OK     ]",
                   "FAILED"  = "[ FAILED ]",
                   "MISSING" = "[ MISSING]")
  has_warnings <- results$status[i] == "OK" &&
                  startsWith(results$message[i], "OK (warnings")
  suffix <- if (has_warnings) "  (warnings — chart still rendered)" else ""
  cat(marker, " ", results$script[i], suffix, "\n", sep = "")
  if (results$status[i] == "FAILED" || results$status[i] == "MISSING") {
    cat("           ", results$message[i], "\n", sep = "")
  }
}

cat("\n", ok_count, " succeeded, ", fail_count, " failed/missing.\n", sep = "")

if (fail_count == 0) {
  cat("\nAll charts and tables generated. Outputs are in ../Charts/.\n")
} else {
  cat("\nSome steps did not complete. See messages above.\n")
}
