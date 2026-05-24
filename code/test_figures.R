# =============================================================================
# test_figures.R — sanity-check every plotting script.
#
# Run from the repo root:
#   Rscript code/test_figures.R
#
# Sources code/figures/_setup.R first (libraries, CONFIG, helpers), then for
# each script in code/figures/{reusable,one_off,real_data}/, sources it inside
# tryCatch() and records pass / fail. PDFs / PNGs land in CONFIG$plot_dir.
# =============================================================================

options(warn = 1)
library(here)

setup_script   <- here("code", "figures", "_setup.R")
figure_scripts <- list.files(
  c(here("code", "figures", "reusable"),
    here("code", "figures", "one_off"),
    here("code", "figures", "real_data")),
  pattern = "\\.R$",
  full.names = TRUE,
  recursive = FALSE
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
  script = file.path(basename(dirname(figure_scripts)), basename(figure_scripts)),
  status = NA_character_,
  error  = NA_character_,
  stringsAsFactors = FALSE
)

for (i in seq_along(figure_scripts)) {
  s <- figure_scripts[i]
  cat(sprintf(">>> [%d/%d] %s\n", i, length(figure_scripts), results$script[i]))
  out <- tryCatch({
    # Source into the global environment so helper functions sourced earlier
    # can see the variables each script defines (lexical scoping).
    source(s)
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
cat("\nPDF / PNG files produced in plot_dir (",
    tryCatch(CONFIG$plot_dir, error = function(e) "<unset>"), "):\n", sep = "")
tryCatch(
  print(list.files(CONFIG$plot_dir, pattern = "\\.(pdf|png)$", recursive = TRUE)),
  error = function(e) cat("  <plot_dir not set>\n")
)
