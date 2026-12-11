# Main Table 1, Panel B (adults): unweighted descriptive statistics.
# The combined-table script assembles both panels.

source(file.path(programs, '23-descriptive-summary-helpers.R'))
CPS_index <- data.table::fread(file.path(datasets, 'CPS_IAT_asian_adults.csv'),
  select = c('Female', 'Asian', 'age', 'EducYears', 'ftotval', 'cpi99',
             'FirstGen_Asian', 'SecondGen_Asian'), showProgress = FALSE)
CPS_index[, ftotval_def := cpi99 * ftotval]
summary_adults <- descriptive_summary(CPS_index,
  c('Female', 'Asian', 'age', 'EducYears', 'ftotval_def'), 'adults')
data.table::fwrite(summary_adults, file.path(tables_wd, 'summary-adults.csv'))
