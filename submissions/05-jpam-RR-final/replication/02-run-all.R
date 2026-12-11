#!/usr/bin/env Rscript
# Run from any directory: Rscript /path/to/replication/02-run-all.R
file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(file_arg) != 1L) stop("Run this file with Rscript.", call. = FALSE)
replication_root <- dirname(normalizePath(sub("^--file=", "", file_arg[[1]]),
                                         mustWork = TRUE))
Sys.setenv(ASIAN_IDENTITY_ROOT = replication_root)
args <- commandArgs(trailingOnly = TRUE)
unknown <- setdiff(args, c("--bootstrap", "--figures-only", "--cps-only"))
if (length(unknown)) stop("Unknown option: ", paste(unknown, collapse = ", "))
Sys.setenv(ASIAN_FIGURES_ONLY = if ("--figures-only" %in% args) "1" else "0",
           ASIAN_CPS_ONLY = if ("--cps-only" %in% args) "1" else "0",
           ASIAN_PREPARATION = "0")
source(file.path(replication_root, "programs", "00-setup.R"))
set.seed(2024)
run_script <- function(name) {
  message("Running ", name)
  source(file.path(programs, name), local = .GlobalEnv, echo = FALSE)
  invisible(gc())
}

if (!"--figures-only" %in% args) {
  analysis_scripts <- c("01-rebuild-child-bias-index.R", "09-rebuild-adult-bias-index.R",
    "02-table-children-summary-stats.R", "10-table-adults-summary-stats.R",
    "22-table-descriptive-combined.R", "07-table-bias-proxy-main-effects.R",
    "20-table-identity-distributions.R",
    "08-acs-migration-regressions.R", "05-regressions-cps-asian-iat.R",
    "06-interethnic-marriage-regressions.R", "17-table-heterogeneity-interactions.R",
    "18-pooled-mnl-bias-by-parentage.R", "19-bias-index-variance-decomposition.R")
  if ("--cps-only" %in% args) {
    analysis_scripts <- setdiff(analysis_scripts, "08-acs-migration-regressions.R")
    message("CPS-only run: ACS migration analysis is skipped.")
  }
  for (name in analysis_scripts) {
    run_script(name)
  }
}
if ("--bootstrap" %in% args) {
  dir.create(bootstrap_results_path, recursive = TRUE, showWarnings = FALSE)
  run_script("12-bootstrap-children-run.R")
  run_script("13-bootstrap-children-plot.R")
  if (!"--figures-only" %in% args) {
    run_script("14-bootstrap-adults-run.R")
    run_script("15-bootstrap-adults-plot.R")
  }
  run_script("21-table-bootstrap-comparisons.R")
  run_script("16-between-model-coefplot.R")
} else {
  message("Bootstrap figures and comparison tables are skipped. ",
          "Add --bootstrap to recompute them; no bootstrap data are supplied.")
}
for (name in c("03-figure-bias-trends.R", "04-figure-bias-maps.R",
  "25-figure-bias-scatterplots.R", "11-figure-identity-distributions.R")) {
  run_script(name)
}
file.copy(list.files(file.path(replication_root, "assets"), pattern = "[.]png$",
                     full.names = TRUE), figures_wd, overwrite = TRUE)
writeLines(capture.output(sessionInfo()), file.path(replication_root, "sessionInfo.txt"))
message("Finished. Results are in ", file.path(replication_root, "output"))
