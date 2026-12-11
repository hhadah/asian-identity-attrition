# Unweighted means, shares, sample standard deviations, and nonmissing counts.
descriptive_summary <- function(dat, variables, sample_label) {
  groups <- c('Overall', 'First generation', 'Second generation')
  masks <- list(rep(TRUE, nrow(dat)), dat$FirstGen_Asian == 1,
                dat$SecondGen_Asian == 1)
  if (sample_label == 'children') {
    groups <- c(groups, 'Third generation')
    masks <- c(masks, list(dat$ThirdGen_Asian == 1))
  }
  data.table::rbindlist(lapply(seq_along(groups), function(j) {
    d <- dat[which(masks[[j]])]
    data.table::rbindlist(lapply(variables, function(v) {
      x <- d[[v]]
      data.table::data.table(sample = sample_label, group = groups[j],
                            variable = v, n_obs = nrow(d),
                            n_nonmissing = sum(!is.na(x)),
                            mean = mean(x, na.rm = TRUE),
                            sd = stats::sd(x, na.rm = TRUE))
    }))
  }))
}
