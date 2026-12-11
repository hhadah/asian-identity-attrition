# Main Table 1, Panel A (children): unweighted descriptive statistics.
# The combined-table script assembles both panels.

source(file.path(programs, '23-descriptive-summary-helpers.R'))
CPS_index <- data.table::fread(file.path(datasets, 'CPS_IAT_asian.csv'),
  select = c('Female', 'Asian', 'age', 'DadGradCollege', 'MomGradCollege',
             'ftotval_mom', 'cpi99', 'FirstGen_Asian', 'SecondGen_Asian',
             'ThirdGen_Asian'), showProgress = FALSE)
CPS_index[, ftotval_def := cpi99 * ftotval_mom]
summary_children <- descriptive_summary(CPS_index,
  c('Female', 'Asian', 'age', 'DadGradCollege', 'MomGradCollege', 'ftotval_def'),
  'children')
data.table::fwrite(summary_children, file.path(tables_wd, 'summary-children.csv'))
