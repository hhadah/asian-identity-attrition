# Package paths, dependencies, and plotting helpers.
git_mdir <- normalizePath(Sys.getenv("ASIAN_IDENTITY_ROOT"), mustWork = TRUE)
datasets <- file.path(git_mdir, "data", "datasets")
raw <- file.path(git_mdir, "data", "raw")
tables_wd <- file.path(git_mdir, "output", "tables")
figures_wd <- file.path(git_mdir, "output", "figures")
programs <- file.path(git_mdir, "programs")
thesis_tabs <- tables_wd
thesis_plots <- figures_wd
bootstrap_results_path <- file.path(git_mdir, "output", "bootstrap")
Sys.setenv(ASIAN_BOOTSTRAP_RESULTS_DIR = bootstrap_results_path)

required_packages <- c("readr", "dplyr", "tidyr", "ggplot2", "data.table",
  "fixest", "car", "tibble", "modelsummary", "kableExtra", "knitr",
  "nnet", "boot", "sandwich", "marginaleffects", "stringr", "sf", "maps",
  "cdlTools", "Polychrome", "ggrepel", "digest", "jsonlite", "tidyselect",
  "fs", "purrr")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                            quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing_packages)) {
  stop("Install the missing R packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
suppressPackageStartupMessages({
  library(readr)
  library(tidyr)
  library(ggplot2)
  library(stringr)
  library(tibble)
  library(kableExtra)
  library(cdlTools)
  library(Polychrome)
  library(ggrepel)
  library(sf)
  library(dplyr)
})
options(readr.show_col_types = FALSE,
        modelsummary_factory_latex = "kableExtra",
        modelsummary_format_numeric_latex = "mathmode")
fixest::setFixest_nthreads(1)

# Shared figure theme.
theme_customs <- function() {
  theme_minimal(base_family = "serif") +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_blank(),
          plot.background = element_rect(fill = "white", color = NA),
          axis.title = element_text(face = "bold"),
          strip.text = element_text(face = "bold"),
          strip.background = element_rect(color = "black", fill = "white", linewidth = 1.5),
          legend.title = element_text(face = "bold", size = rel(1)),
          axis.text.y = element_text(size = 18),
          axis.text.x = element_text(size = 24),
          axis.title.x = element_text(size = 28),
          axis.title.y = element_text(size = 28),
          panel.grid.major.x = element_blank(),
          panel.grid.minor.x = element_blank(),
          axis.line = element_line(colour = "black"),
          legend.text = element_text(size = rel(1)))
}

# Map theme using a locally available font.
theme_customs_map <- function() {
  theme_minimal(base_family = "serif") +
    theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          panel.background = element_blank(), axis.line = element_blank(),
          plot.background = element_rect(fill = "white", color = NA),
          plot.title = element_text(face = "bold"), axis.title = element_blank(),
          axis.text = element_blank(), strip.text = element_blank(),
          strip.background = element_blank(),
          legend.title = element_text(face = "bold", size = rel(1.5)),
          legend.text = element_text(size = rel(1.2)))
}
cbbPalette <- c("#000000", "#E69F00", "#56B4E9", "#009E73", "#F0E442",
                "#0072B2", "#D55E00", "#CC79A7")
wrapper <- function(x, ...) paste(strwrap(x, ...), collapse = "\n")

for (path in c(datasets, tables_wd, figures_wd, file.path(tables_wd, "fragments"))) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}
for (filename in c("CPS_IAT_asian.csv", "CPS_IAT_asian_adults.csv")) {
  analysis_file <- file.path(datasets, filename)
  archive <- paste0(analysis_file, ".zip")
  if (!file.exists(analysis_file) && file.exists(archive)) {
    utils::unzip(archive, files = filename, exdir = datasets)
  }
}
if (Sys.getenv("ASIAN_PREPARATION") != "1") {
  needed <- "CPS_IAT_asian.csv"
  if (Sys.getenv("ASIAN_FIGURES_ONLY") != "1") {
    needed <- c(needed, "CPS_IAT_asian_adults.csv")
    if (Sys.getenv("ASIAN_CPS_ONLY") != "1") needed <- c(needed, "ACS_IAT.csv")
  }
  missing_inputs <- needed[!file.exists(file.path(datasets, needed))]
  if (length(missing_inputs)) {
    stop("Missing analysis files in data/datasets/: ",
         paste(missing_inputs, collapse = ", "),
         ". Use --cps-only for the supplied CPS datasets, or follow the README data instructions.",
         call. = FALSE)
  }
}
