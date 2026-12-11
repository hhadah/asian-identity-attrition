#!/usr/bin/env Rscript
# Preparation from the external downloads described in README.md and DATA_SOURCES.md.
file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(file_arg) != 1L) stop("Run this file with Rscript.", call. = FALSE)
replication_root <- dirname(normalizePath(sub("^--file=", "", file_arg[[1]]),
                                         mustWork = TRUE))
Sys.setenv(ASIAN_IDENTITY_ROOT = replication_root, ASIAN_PREPARATION = "1")
source(file.path(replication_root, "programs", "00-setup.R"))

# Required download filenames (see README.md).
CPS_raw_path <- file.path(raw, "cps_00062.csv")
ACS_raw_path <- file.path(raw, "usa_00046.csv")
ucr_raw <- file.path(raw, "ucr")
ucr_population_path <- file.path(raw, "usa_population.csv")
Implicit_asian_Harvard <- file.path(raw, "Asian_IAT.public.2004-2021.csv")
ANES_dir <- file.path(raw, "anes_timeseries_cdf_csv_20220916.csv")
hate_crime <- file.path(datasets, "hate_crime_data_per_thousands.csv")
CPS_asian <- file.path(datasets, "CPS_DataTable_Asians.csv")
CPS_asian_mean <- file.path(datasets, "CPS_Objective_Asian_Percentage_bystate_DataTable.csv")
ACS_path <- file.path(datasets, "ACS_DataTable_asians.csv")

needed <- c(CPS_raw_path, ACS_raw_path, ucr_population_path,
            Implicit_asian_Harvard, ANES_dir)
missing_inputs <- needed[!file.exists(needed)]
if (!dir.exists(ucr_raw) || !length(list.files(ucr_raw, recursive = TRUE))) {
  missing_inputs <- c(missing_inputs, paste0(ucr_raw, " (extracted UCR files)"))
}
if (length(missing_inputs)) {
  stop("Download and place the external inputs described in README.md first:\n",
       paste(missing_inputs, collapse = "\n"), call. = FALSE)
}
for (name in c("00-clean-ipums-cps.R", "01-clean-ipums-acs.R",
  "02-clean-ucr-hate-crimes.R", "03-build-hate-crime-rates.R",
  "04-clean-implicit-project-asian.R", "05-merge-asian-iat-cps.R",
  "06-merge-asian-iat-cps-adults.R", "07-prepare-acs-migration.R")) {
  supplied_file <- switch(name,
    "05-merge-asian-iat-cps.R" = "CPS_IAT_asian.csv",
    "06-merge-asian-iat-cps-adults.R" = "CPS_IAT_asian_adults.csv",
    NULL)
  if (!is.null(supplied_file) && file.exists(file.path(datasets, supplied_file))) {
    message("Retaining the supplied analysis dataset: ", supplied_file)
    next
  }
  message("Preparing ", name)
  source(file.path(programs, "preparation", name), local = .GlobalEnv)
  invisible(gc())
}
adult_n <- nrow(data.table::fread(file.path(datasets, "CPS_IAT_asian_adults.csv"),
                                 select = "race", showProgress = FALSE))
if (adult_n != 388925L) {
  stop("Adult preparation produced ", adult_n,
       " records; the manuscript uses 388925. See DATA_SOURCES.md, Reproduction limits.",
       call. = FALSE)
}
message("Prepared analysis files are in ", datasets)
