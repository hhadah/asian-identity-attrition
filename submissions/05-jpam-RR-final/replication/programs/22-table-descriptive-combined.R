# Assemble Table 1 from the child and adult descriptive-statistics CSVs.
local({
  kids <- data.table::fread(file.path(tables_wd, 'summary-children.csv'))
  adults <- data.table::fread(file.path(tables_wd, 'summary-adults.csv'))
  fmt <- function(x, digits = 2L) formatC(x, format = 'f', digits = digits,
                                       big.mark = ',')
  cell <- function(dat, group_name, v, digits = 2L, with_sd = FALSE) {
    r <- dat[group == group_name & variable == v]
    stopifnot(nrow(r) == 1L)
    if (with_sd) paste0(fmt(r$mean, digits), ' (', fmt(r$sd, digits), ')') else
      fmt(r$mean, digits)
  }
  groups <- c('Overall', 'First generation', 'Second generation', 'Third generation')
  row <- function(label, dat, v, digits = 2L, with_sd = FALSE, adult = FALSE) {
    vals <- vapply(groups[if (adult) 1:3 else 1:4], function(g)
      cell(dat, g, v, digits, with_sd), character(1))
    if (adult) vals <- c(vals, '---')
    paste0(paste(c(label, vals), collapse = ' & '), '\\\\')
  }
  nrow_tex <- function(dat, adult = FALSE) {
    vals <- vapply(groups[if (adult) 1:3 else 1:4], function(g)
      fmt(unique(dat[group == g, n_obs]), 0), character(1))
    if (adult) vals <- c(vals, '---')
    paste0(paste(c('Observations', vals), collapse = ' & '), '\\\\')
  }
  tex <- c(
    '\\begin{table}[H]', '\\centering',
    '\\caption{CPS Summary Statistics by Age Group and Generation \\label{tab:sumstat1}}',
    '\\small', '\\singlespacing', '\\begin{threeparttable}',
    '\\begin{tabular}[t]{lcccc}', '\\toprule',
    '\\textbf{Characteristic} & \\textbf{Overall} & \\textbf{First generation} & \\textbf{Second generation} & \\textbf{Third generation}\\\\',
    '\\midrule',
    '\\multicolumn{5}{l}{\\textbf{Panel A: Children ages 17 and younger}}\\\\',
    '\\addlinespace', nrow_tex(kids),
    row('Female', kids, 'Female'), row('Self-reported Asian', kids, 'Asian'),
    row('Age', kids, 'age', 1, TRUE),
    row('Father college graduate', kids, 'DadGradCollege'),
    row('Mother college graduate', kids, 'MomGradCollege'),
    row('Total family income, 1999 dollars', kids, 'ftotval_def', 0, TRUE),
    '\\midrule',
    '\\multicolumn{5}{l}{\\textbf{Panel B: Adults ages 19 and older}}\\\\',
    '\\addlinespace', nrow_tex(adults, TRUE),
    row('Female', adults, 'Female', adult = TRUE),
    row('Self-reported Asian', adults, 'Asian', adult = TRUE),
    row('Age', adults, 'age', 0, TRUE, TRUE),
    row('Years of education', adults, 'EducYears', 1, TRUE, TRUE),
    row('Total family income, 1999 dollars', adults, 'ftotval_def', 0, TRUE, TRUE),
    '\\bottomrule', '\\end{tabular}', '\\begin{tablenotes}',
    '\\small',
    '\\item[1] \\footnotesize{Entries are means or shares, with standard deviations in parentheses. Panel A includes children of Asian ancestry ages 17 and younger living in intact families. Panel B includes adults of Asian ancestry ages 19 and older. First-generation respondents were born in an Asian country; second-generation respondents are native-born with at least one Asian-born parent; third-generation children are native-born with native-born parents and at least one Asian-born grandparent. Dashes indicate that third-generation ancestry is not identified in the adult sample.}',
    '\\item[2] \\footnotesize{Source: 2004--2021 Current Population Survey.}',
    '\\end{tablenotes}', '\\end{threeparttable}', '\\end{table}')
  writeLines(tex, file.path(tables_wd, 'tab01-SumStat.tex'))
})
