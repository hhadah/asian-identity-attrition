#!/usr/bin/env Rscript
#
# Descriptive dispersion of the state-year anti-Asian bias index.
# Reports state-year dispersion and selected states in 2020.
# Inputs: data/datasets/CPS_IAT_asian.csv
# Outputs: output/tables/bias-index-variance-decomposition.csv,
#          output/tables/bias-index-selected-states-2020.csv

suppressPackageStartupMessages({
  library(data.table)
})

resolve_root <- function() {
  env_root <- Sys.getenv("ASIAN_IDENTITY_ROOT")
  if (nzchar(env_root)) return(normalizePath(env_root, mustWork = TRUE))
  if (exists("git_mdir", inherits = TRUE)) {
    return(normalizePath(get("git_mdir", inherits = TRUE), mustWork = TRUE))
  }
  args <- commandArgs(trailingOnly = TRUE)
  normalizePath(if (length(args) >= 1) args[[1]] else getwd(),
                mustWork = TRUE)
}
root <- resolve_root()
input_path <- file.path(root, "data", "datasets", "CPS_IAT_asian.csv")
tables_dir <- file.path(root, "output", "tables")
if (!file.exists(input_path)) {
  stop(sprintf("Missing input: %s", input_path), call. = FALSE)
}
if (!dir.exists(tables_dir)) dir.create(tables_dir, recursive = TRUE)
run_id <- format(Sys.time(), "%Y%m%d-%H%M%S")

dat <- fread(input_path, showProgress = FALSE,
             select = c("statefip", "year", "region", "lw_index"))
dat <- dat[!is.na(lw_index)]

# The index is a state-year quantity; make sure it does not vary within cell.
cells <- unique(dat[, .(statefip, year, region, lw_index)])
if (nrow(cells) != nrow(unique(cells[, .(statefip, year)]))) {
  stop("lw_index varies within state-year cells.", call. = FALSE)
}

# Dispersion across state-year cells and across states within each year.
year_sd <- cells[, .(sd_across_states = sd(lw_index), n_states = .N), by = year]
results <- data.table(
  run_id = run_id,
  statistic = c("n_state_year_cells", "n_states", "n_years",
                "sd_state_year_cells", "mean_within_year_sd_across_states"),
  value = c(nrow(cells), uniqueN(cells$statefip), uniqueN(cells$year),
            sd(cells$lw_index), mean(year_sd$sd_across_states))
)
write.csv(results, file.path(tables_dir, "bias-index-variance-decomposition.csv"), row.names = FALSE)
# Supporting source cells for the 2020 gap described in Section 3.2.
write.csv(cells[year == 2020 & statefip %in% c(11L, 38L, 50L)],
          file.path(tables_dir, "bias-index-selected-states-2020.csv"), row.names = FALSE)
print(results[, .(statistic, value = signif(value, 4))])
