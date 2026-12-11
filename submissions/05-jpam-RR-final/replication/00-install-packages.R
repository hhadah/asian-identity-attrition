# Run once if the required packages are not installed.
packages <- c("readr", "dplyr", "tidyr", "ggplot2", "data.table", "fixest", "car",
  "tibble", "modelsummary", "kableExtra", "knitr", "nnet", "boot", "sandwich",
  "marginaleffects", "stringr", "sf", "maps", "cdlTools", "Polychrome", "ggrepel",
  "digest", "jsonlite", "tidyselect", "fs", "purrr")
missing <- packages[!vapply(packages, requireNamespace, quietly = TRUE,
                           FUN.VALUE = logical(1))]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
