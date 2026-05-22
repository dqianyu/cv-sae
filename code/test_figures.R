# =============================================================================
# test_figures.R — sanity-check every plotting script.
#
# Run from the repo root:
#   Rscript code/test_figures.R
#
# For each script in code/figures/, source it inside tryCatch() and record
# pass / fail. plot_path.R is sourced first because it sets CONFIG.
# After running, inspect $plot_dir (set in plot_path.R) for the rendered PDFs.
# =============================================================================

options(warn = 1)
library(here)

setup_script   <- here("code", "figures", "plot_path.R")
figure_scripts <- setdiff(
  list.files(here("code", "figures"), pattern = "\\.R$", full.names = TRUE),
  setup_script
)

# --- 1. setup ----------------------------------------------------------------
cat(">>> sourcing setup:", basename(setup_script), "\n")
setup_status <- tryCatch({
  source(setup_script)
  "OK"
}, error = function(e) paste("FAIL:", conditionMessage(e)))
cat("    ", setup_status, "\n\n")

# --- 2. figure scripts -------------------------------------------------------
results <- data.frame(
  script = basename(figure_scripts),
  status = NA_character_,
  error  = NA_character_,
  stringsAsFactors = FALSE
)

for (i in seq_along(figure_scripts)) {
  s <- figure_scripts[i]
  cat(sprintf(">>> [%d/%d] %s\n", i, length(figure_scripts), basename(s)))
  out <- tryCatch({
    source(s, local = new.env())
    list(status = "OK", error = "")
  }, error = function(e) {
    list(status = "FAIL", error = conditionMessage(e))
  })
  results$status[i] <- out$status
  results$error[i]  <- out$error
  cat("    ", out$status,
      if (out$status == "FAIL") paste0(" — ", out$error) else "",
      "\n")
}

# --- 3. summary --------------------------------------------------------------
cat("\n========== SUMMARY ==========\n")
cat("setup:", setup_status, "\n")
print(results, row.names = FALSE)
cat("\nPDF files produced in plot_dir (",
    tryCatch(CONFIG$plot_dir, error = function(e) "<unset>"), "):\n", sep = "")
tryCatch(
  print(list.files(CONFIG$plot_dir, pattern = "\\.(pdf|png)$", recursive = TRUE)),
  error = function(e) cat("  <plot_dir not set>\n")
)
