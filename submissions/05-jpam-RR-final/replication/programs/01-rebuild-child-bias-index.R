# Reconstruct and verify the child bias index using the analysis records.
# Calibration uses complete cases; both calibration and full-file values are checked.

local({
  suppressPackageStartupMessages({
    library(fixest)
    library(car)
  })
  input_path <- file.path(datasets, "CPS_IAT_asian.csv")
  if (!file.exists(input_path)) input_path <- paste0(input_path, ".zip")
  needed <- c("Asian", "mean_skin", "Mean_Index", "hate_crimes_per_100000", "Female", "frac_asian", "Age", "Age_sq", "Age_cube", "Age_quad", "AA_0bj", "Type_Asian", "region", "year", "statefip", "weight", "lw_index", "MomGradCollege", "DadGradCollege")
  CPS_IAT <- readr::read_csv(input_path,
                            col_select = tidyselect::all_of(needed),
                            show_col_types = FALSE, progress = FALSE)
  CPS_IAT$.provided_lw_index <- CPS_IAT$lw_index
  provided_records <- CPS_IAT

  relevant_columns <- c("Asian", "mean_skin", "Mean_Index", "hate_crimes_per_100000","Female",
                        "MomGradCollege", "DadGradCollege", "frac_asian",
                        "Age", "Age_sq", "Age_cube", "Age_quad", "AA_0bj",
                        "Type_Asian")

  # Remove rows with any missing values
  CPS_IAT <- CPS_IAT[complete.cases(CPS_IAT[, relevant_columns]), ]
  # Weighted outcome model with region-by-year fixed effects.
  lw_model <- feols(Asian ~ mean_skin + Mean_Index + hate_crimes_per_100000 + Female
                    + MomGradCollege + DadGradCollege + frac_asian
                    + Age + Age_sq + Age_cube + Age_quad + AA_0bj
                    + Type_Asian | region:year,
                    data = CPS_IAT, weights = ~weight, vcov = ~statefip)

  # Residualize Proxies and Dependent Variable
  control_vars <- c("Female", "MomGradCollege", "DadGradCollege", "frac_asian", "Age", "Age_sq", "Age_cube", "Age_quad", "AA_0bj", "Type_Asian")

  # Include `hate_crimes_per_100000` in the residuals calculation
  residuals <- list()
  for (var in c("Asian", "mean_skin", "Mean_Index", "hate_crimes_per_100000")) {
    residuals[[var]] <- resid(lm(as.formula(paste(var, "~", paste(control_vars, collapse = "+"))), data = CPS_IAT))
  }

  # Assign names to the residuals
  names(residuals) <- c("r_Asian", "r_mean_skin", "r_Mean_Index", "r_hate_crimes_per_100000")

  # Calculate Covariances
  covs <- sapply(c("r_mean_skin", "r_Mean_Index", "r_hate_crimes_per_100000"), function(var) {
    cov(residuals$r_Asian, residuals[[var]])
  })

  # Assign correct names to the covariance vector
  names(covs) <- c("rho_mean_skin", "rho_Mean_Index", "rho_hate_crimes_per_100000")

  # Construct LW Equations
  lw_part <- function(index, proxy, var) {
    paste0(proxy, "*rho_", proxy, "/rho_", index)
  }

  lw_string <- function(index, proxies, var) {
    paste(lapply(proxies, function(proxy) lw_part(index, proxy, var)), collapse = " + ")
  }

  # Add `hate_crimes_per_100000` to the list of proxies
  lw_strings <- lapply(c("mean_skin", "Mean_Index", "hate_crimes_per_100000"), function(var) {
    lw_string("mean_skin", c("mean_skin", "Mean_Index", "hate_crimes_per_100000"), var)
  })

  # Calculate LW Coefficients Using Delta Method
  lw_results <- lapply(lw_strings, function(eq) {
    deltaMethod(lw_model, eq, vcov. = vcov(lw_model), constants = covs)
  })

  # Extract the estimates and standard errors
  coef_estimates <- sapply(lw_results, function(res) res[["Estimate"]])

  # Construct the bias index from the estimated proxy coefficients.
  lw_coef_mean_skin <- coef_estimates[1]
  lw_coef_Mean_Index <- coef_estimates[2]
  lw_coef_hate_crimes <- coef_estimates[3]

  # Now calculate the LW index using all three proxies
  CPS_IAT$lw_index <- with(CPS_IAT, (mean_skin * lw_coef_mean_skin + Mean_Index * lw_coef_Mean_Index + hate_crimes_per_100000 * lw_coef_hate_crimes) / lw_coef_mean_skin)

  difference <- max(abs(CPS_IAT$lw_index - CPS_IAT$.provided_lw_index), na.rm = TRUE)
  if (!is.finite(difference) || difference > 1e-8) {
    stop(sprintf("The reconstructed child index differs from the provided index (maximum difference %.12g).", difference))
  }
  # Check the index on every record, including observations outside calibration.
  rebuilt_all <- with(provided_records,
                      (mean_skin * lw_coef_mean_skin + Mean_Index * lw_coef_Mean_Index +
                       hate_crimes_per_100000 * lw_coef_hate_crimes) / lw_coef_mean_skin)
  full_difference <- max(abs(rebuilt_all - provided_records$.provided_lw_index), na.rm = TRUE)
  if (!is.finite(full_difference) || full_difference > 1e-8) {
    stop(sprintf("The reconstructed child index differs outside the calibration sample (maximum difference %.12g).", full_difference))
  }
  message(sprintf("Child bias index: verified %s provided records (%s calibration records); maximum absolute difference %.3g.",
                  format(nrow(provided_records), big.mark = ","),
                  format(nrow(CPS_IAT), big.mark = ","), full_difference))
})
