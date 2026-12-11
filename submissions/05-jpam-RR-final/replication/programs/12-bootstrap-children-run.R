# Child multinomial marginal-effect bootstrap
# Summaries and metadata are generated in output/bootstrap; no bootstrap data are supplied.
# Checkpoints contain median AMEs and percentile intervals, not individual draws.

suppressPackageStartupMessages({
  library(readr)
  library(nnet)
  library(dplyr)
  library(parallel)
  library(boot)
})

# Configuration
N_BOOTSTRAP <- getOption("bootstrap_n", 1000)
detected_cores <- suppressWarnings(as.integer(detectCores()))
if (is.na(detected_cores) || detected_cores < 1) {
  detected_cores <- 1
}
N_CORES     <- getOption("bootstrap_cores", max(1, detected_cores - 1))
if (length(N_BOOTSTRAP) != 1L || !is.finite(N_BOOTSTRAP) ||
    N_BOOTSTRAP < 1 || N_BOOTSTRAP != as.integer(N_BOOTSTRAP)) {
  stop("bootstrap_n must be a positive integer.", call. = FALSE)
}
if (length(N_CORES) != 1L || !is.finite(N_CORES) ||
    N_CORES < 1 || N_CORES != as.integer(N_CORES)) {
  stop("bootstrap_cores must be a positive integer.", call. = FALSE)
}
ME_VARS     <- c("value","Female","MomGradCollege","DadGradCollege")

# Safeguard for collapsed marginal-effect percentile intervals
EPS_ME <- getOption("bootstrap_eps_me", 1e-4)    # enlarge collapsed ME CI by ±epsilon

VERBOSE <- isTRUE(getOption("bootstrap_verbose", FALSE))
SHOW_PROGRESS <- isTRUE(getOption("bootstrap_show_progress", TRUE))
PROGRESS_EVERY <- max(1L, as.integer(getOption("bootstrap_progress_every", 1L)))
# Per-iteration progress requires sequential execution (multicore forks
# don't share the counter env). Default keeps parallelism and emits
# per-block timing logs instead. Set TRUE to opt back into per-iter progress.
FORCE_SEQUENTIAL <- isTRUE(getOption("bootstrap_force_sequential", FALSE))

`%||%` <- function(x, y) if (!is.null(x)) x else y

.log_info <- function(...) {
  if (VERBOSE) message(...)
}

stopifnot(exists("datasets"), exists("bootstrap_results_path"))
if (!dir.exists(bootstrap_results_path)) dir.create(bootstrap_results_path, recursive = TRUE)

.safe_save_rds <- function(object, path) {
  tryCatch({
    saveRDS(object, path)
    TRUE
  }, error = function(e) {
    warning("Failed to save checkpoint: ", path, " — ", conditionMessage(e))
    FALSE
  })
}

.checkpoint_paths <- function(label_slug, output_dir = bootstrap_results_path) {
  list(
    rds = file.path(output_dir, sprintf("boot_results_%s.rds", label_slug)),
    metadata = file.path(output_dir, sprintf("boot_results_%s.txt", label_slug))
  )
}

.write_metadata <- function(path, info) {
  lines <- sprintf("%s: %s", names(info), unlist(info))
  tryCatch(writeLines(lines, con = path), error = function(e) {
    warning("Failed to write metadata: ", path, " — ", conditionMessage(e))
  })
}

# Progress helpers
create_boot_progress_tracker <- function(total, model_label, var_label, stage){
  if (!SHOW_PROGRESS) return(NULL)
  env <- new.env(parent = emptyenv())
  env$count <- 0L
  env$total <- total
  env$model_label <- model_label
  env$var_label <- var_label
  env$stage <- stage
  env$every <- PROGRESS_EVERY
  env$skip_first <- TRUE
  env
}

boot_progress_tick <- function(env){
  if (!is.environment(env)) return(invisible(NULL))
  if (isTRUE(env$skip_first)) {
    env$skip_first <- FALSE
    return(invisible(NULL))
  }
  env$count <- env$count + 1L
  if (env$count %% env$every == 0L || env$count == env$total) {
    remaining <- max(env$total - env$count, 0L)
    message(sprintf(
      "[progress][%s] model=%s | variable=%s | completed=%d/%d | remaining=%d",
      env$stage, env$model_label, env$var_label, env$count, env$total, remaining
    ))
  }
  invisible(NULL)
}

# Load & prepare data
CPS_IAT <- readr::read_csv(file.path(datasets, "CPS_IAT_asian.csv")) |>
  rename(value = lw_index) |>
  mutate(
    OneAsian   = case_when(Grandparent_Type %in% c("AWWW","WAWW","WWAW","WWWA") ~ 1, TRUE ~ 0),
    TwoAsian   = case_when(Grandparent_Type %in% c("AAWW","AWAW","AWWA","WAAW","WWAA","WAWA") ~ 1, TRUE ~ 0),
    ThreeAsian = case_when(Grandparent_Type %in% c("AAAW","AAWA","AWAA","WAAA") ~ 1, TRUE ~ 0)
  )

categorize_race_multinomial <- function(race_code){
  case_when(
    race_code %in% c(651) ~ "Asian_only",
    race_code %in% c(100) ~ "White_only",
    race_code %in% c(803,804,809,813) ~ "Asian_and_White",
    TRUE ~ "Other"
  )
}

CPS_IAT_multinomial <- CPS_IAT |>
  mutate(identity_choice = factor(categorize_race_multinomial(race),
                                  levels=c("Asian_only","White_only","Asian_and_White"))) |>
  filter(identity_choice %in% levels(identity_choice),
         !is.na(value), !is.na(identity_choice))

if (!"weight" %in% names(CPS_IAT_multinomial)) CPS_IAT_multinomial$weight <- 1

if ("Age" %in% names(CPS_IAT_multinomial)) {
  CPS_IAT_multinomial <- CPS_IAT_multinomial |>
    mutate(Age_sq = Age^2, Age_cube = Age^3, Age_quad = Age^4)
}

CPS_IAT_multinomial <- CPS_IAT_multinomial |>
  mutate(region_year = interaction(region, year, drop = TRUE),
         identity_choice = relevel(identity_choice, ref = "Asian_only"))

if (VERBOSE) {
  message("Distribution of identity choices:")
  print(table(CPS_IAT_multinomial$identity_choice))
  print(prop.table(table(CPS_IAT_multinomial$identity_choice)))
}

# Model
fit_multinomial_model <- function(data_subset, generation="second", ancestry_filter=NULL){
  if (generation == "second") {
    if (ancestry_filter %in% c("AW_0bj", "WA_0bj")) {
      fml <- identity_choice ~ value + Female + MomGradCollege + DadGradCollege +
        frac_asian + Age + Age_sq + Age_cube + Age_quad + region_year
    } else if (ancestry_filter == "AW_WA_pool") {
      fml <- identity_choice ~ value + Female + MomGradCollege + DadGradCollege +
        frac_asian + Age + Age_sq + Age_cube + Age_quad + WA_0bj + region_year
    } else stop("Only published second-generation models are included.")
  } else if (generation == "third") {
    if (ancestry_filter %in% c("OneAsian", "TwoAsian", "ThreeAsian")) {
      fml <- identity_choice ~ value + Female + MomGradCollege + DadGradCollege +
        frac_asian + Age + Age_sq + Age_cube + Age_quad + region_year
    } else if (ancestry_filter == "OneTwoThree_pool") {
      fml <- identity_choice ~ value + Female + MomGradCollege + DadGradCollege +
        frac_asian + Age + Age_sq + Age_cube + Age_quad + OneAsian + TwoAsian + region_year
    } else stop("Only published third-generation models are included.")
  } else stop("Only second- and third-generation child models are included.")
  .log_info(sprintf("[multinom] gen=%s | anc=%s", generation, if (is.null(ancestry_filter)) "none" else ancestry_filter))
  nnet::multinom(fml, data=data_subset, weights=data_subset$weight, trace=FALSE, na.action=na.exclude)
}

# Bootstrap helpers
compute_AME <- function(model, data_subset, var_name, h_frac=0.1){
  d <- data_subset
  if (var_name %in% c("Female","MomGradCollege","DadGradCollege")) {
    d0 <- d; d1 <- d
    if (is.factor(d[[var_name]])) {
      lv <- levels(d[[var_name]])
      d0[[var_name]] <- factor(lv[1], levels=lv); d1[[var_name]] <- factor(lv[2], levels=lv)
    } else if (is.logical(d[[var_name]])) { d0[[var_name]] <- FALSE; d1[[var_name]] <- TRUE
    } else { d0[[var_name]] <- 0; d1[[var_name]] <- 1 }
    p0 <- predict(model, newdata=d0, type="probs")
    p1 <- predict(model, newdata=d1, type="probs")
    if (is.vector(p0)) { outcome_names <- model$lev; p0 <- matrix(p0, nrow=1); p1 <- matrix(p1, nrow=1); colnames(p0) <- colnames(p1) <- outcome_names }
    ame <- colMeans(p1 - p0, na.rm=TRUE)
  } else {
    h <- h_frac * sd(d[[var_name]], na.rm=TRUE)
    vmin <- min(d[[var_name]], na.rm=TRUE); vmax <- max(d[[var_name]], na.rm=TRUE)
    d_minus <- d; d_plus <- d
    d_minus[[var_name]] <- pmax(pmin(d[[var_name]] - h, vmax), vmin)
    d_plus [[var_name]] <- pmax(pmin(d[[var_name]] + h, vmax), vmin)
    p_minus <- predict(model, newdata=d_minus, type="probs")
    p_plus  <- predict(model, newdata=d_plus,  type="probs")
    if (is.vector(p_minus)) { outcome_names <- model$lev; p_minus <- matrix(p_minus, nrow=1); p_plus <- matrix(p_plus, nrow=1); colnames(p_minus) <- colnames(p_plus) <- outcome_names }
    ame <- colMeans((p_plus - p_minus)/(2*h), na.rm=TRUE)
  }
  data.frame(variable=var_name, outcome=names(ame), ame=ame, row.names=NULL, stringsAsFactors=FALSE)
}

# --- BOOT: AME
boot_me_stat <- function(data, indices, var_name, generation, ancestry_filter=NULL, progress_env=NULL){
  boot_progress_tick(progress_env)
  d <- data[indices, ]
  model <- tryCatch(fit_multinomial_model(d, generation, ancestry_filter), error=function(e) NULL)
  if (is.null(model)) { n_outcomes <- length(levels(d$identity_choice)); return(rep(NA_real_, n_outcomes)) }
  compute_AME(model, d, var_name)$ame
}

# Non-centered marginal-effect percentile intervals
bootstrap_multinom_boot <- function(data_subset, generation="all", ancestry_filter=NULL,
                                   me_vars=c("value"), B=500, n_cores=1,
                                   stratify_by=NULL, seed=2024,
                                   progress_label=NULL){

  set.seed(seed); .log_info("Starting bootstrap with boot package (percentile CIs; NOT centered)...")

  me_results <- list()
  me_valid_draws <- list()
  strata <- if (!is.null(stratify_by)) data_subset[[stratify_by]] else NULL
  boot_parallel <- if (.Platform$OS.type == "windows") "no" else "multicore"
  n_cpus <- if (boot_parallel=="no") 1 else n_cores
  if (FORCE_SEQUENTIAL && boot_parallel != "no") {
    .log_info("FORCE_SEQUENTIAL=TRUE; running bootstrap sequentially.")
    boot_parallel <- "no"
    n_cpus <- 1
  }
  # Per-iter progress is only meaningful when sequential — multicore forks
  # mutate the counter env in workers and the changes don't reach the parent.
  in_loop_progress <- SHOW_PROGRESS && boot_parallel == "no"
  outcome_levels <- levels(data_subset$identity_choice)
  main_model <- tryCatch(
    fit_multinomial_model(data_subset, generation, ancestry_filter),
    error = function(e) {
      warning("Failed to fit main model for fallback predictions: ", conditionMessage(e))
      NULL
    }
  )
  model_label <- progress_label %||% sprintf("gen=%s|anc=%s", generation, if (is.null(ancestry_filter)) "none" else ancestry_filter)

  # ==========
  # Marginal Effects (percentile CI, no centering)
  # ==========
  for (var_name in me_vars){
    .log_info(sprintf("[BOOT][ME] var=%s | gen=%s | anc=%s | R=%d", var_name, generation,
                if (is.null(ancestry_filter)) "none" else ancestry_filter, B))

    progress_env <- if (in_loop_progress) create_boot_progress_tracker(B, model_label, var_name, "ME") else NULL
    .t0 <- proc.time()[["elapsed"]]
    message(sprintf("[BOOT][ME][start] model=%s | var=%s | R=%d | parallel=%s | ncpus=%d",
                    model_label, var_name, B, boot_parallel, n_cpus))
    boot_results <- boot(data=data_subset, statistic=boot_me_stat, R=B, sim="ordinary", stype="i",
                         parallel=boot_parallel, ncpus=n_cpus, strata=strata,
                         var_name=var_name, generation=generation,
                         ancestry_filter=ancestry_filter, progress_env=progress_env)
    message(sprintf("[BOOT][ME][done]  model=%s | var=%s | elapsed=%.1fs",
                    model_label, var_name, proc.time()[["elapsed"]] - .t0))

    main_ame <- if (!is.null(main_model)) {
      tryCatch(
        compute_AME(main_model, data_subset, var_name),
        error = function(e) {
          warning("Failed to compute fallback AME for ", var_name, ": ", conditionMessage(e))
          tibble::tibble(variable = var_name, outcome = outcome_levels, ame = NA_real_)
        }
      )
    } else {
      tibble::tibble(variable = var_name, outcome = outcome_levels, ame = NA_real_)
    }

    if (NROW(boot_results$t) > 0){
      valid_rows <- !apply(is.na(boot_results$t), 1, all)
      me_valid_draws[[var_name]] <- sum(valid_rows)

      if (sum(valid_rows) > 0){
        bm <- boot_results$t[valid_rows,, drop=FALSE]
        me_df <- tibble::tibble(
          outcome = main_ame$outcome,
          ame_point = apply(bm, 2, stats::median, na.rm=TRUE),
          ame_lo    = apply(bm, 2, stats::quantile, probs=0.025, na.rm=TRUE),
          ame_hi    = apply(bm, 2, stats::quantile, probs=0.975, na.rm=TRUE)
        ) |>
        dplyr::mutate(
          ame_lo_plot = ifelse(abs(ame_hi - ame_lo) < 1e-12, ame_point - EPS_ME, ame_lo),
          ame_hi_plot = ifelse(abs(ame_hi - ame_lo) < 1e-12, ame_point + EPS_ME, ame_hi)
        )

        me_results[[var_name]] <- main_ame |>
          dplyr::select(variable, outcome) |>
          dplyr::left_join(me_df, by="outcome") |>
          dplyr::select(variable, outcome, ame_point, ame_lo_plot, ame_hi_plot)
      } else {
        me_results[[var_name]] <- main_ame |>
          dplyr::transmute(variable, outcome,
                           ame_point = ame,
                           ame_lo_plot = ame - EPS_ME,
                           ame_hi_plot = ame + EPS_ME)
      }
    } else {
      me_results[[var_name]] <- main_ame |>
        dplyr::transmute(variable, outcome,
                         ame_point = ame,
                         ame_lo_plot = ame - EPS_ME,
                         ame_hi_plot = ame + EPS_ME)
    }
  }

  list(
    me = if (length(me_results)) dplyr::bind_rows(me_results) else tibble::tibble(),
    B_eff = list(
      me = if (length(me_valid_draws)) min(unlist(me_valid_draws)) else 0L
    )
  )
}

# Run + save results (no plotting)
run_boot_and_save <- function(data_subset, generation, ancestry_filter, label_slug, label_pretty,
                              me_vars=NULL,
                              B=N_BOOTSTRAP, n_cores=N_CORES, seed=2024,
                              save_checkpoint=TRUE, resume=FALSE, overwrite=FALSE){
  if (is.null(me_vars)) me_vars <- ME_VARS

  paths <- .checkpoint_paths(label_slug)
  ancestry_lbl <- if (is.null(ancestry_filter)) "none" else ancestry_filter

  if (resume && file.exists(paths$rds) && !overwrite) {
    .log_info(sprintf("Checkpoint found for %s; loading cached results.", label_pretty))
    boot_res <- readRDS(paths$rds)
  } else {
    .log_info(sprintf("=== Bootstrapping block: %s (gen=%s | anc=%s) ===",
                label_pretty, generation, ancestry_lbl))
    .log_info(sprintf("ME variables: %s", paste(me_vars, collapse=", ")))

    boot_res <- bootstrap_multinom_boot(
      data_subset=data_subset, generation=generation, ancestry_filter=ancestry_filter,
      me_vars=me_vars,
      B=B, n_cores=n_cores, stratify_by="region_year", seed=seed,
      progress_label=label_pretty
    )
    .log_info(sprintf("Effective marginal-effect draws: %s", as.integer(boot_res$B_eff$me)))

    if (save_checkpoint) {
      saved <- .safe_save_rds(boot_res, paths$rds)
      if (saved) {
        metadata <- list(
          label = label_pretty,
          label_slug = label_slug,
          generation = generation,
          ancestry_filter = ancestry_lbl,
          seed = seed,
          B_requested = B,
          B_eff_me = boot_res$B_eff$me,
          n_cores = n_cores,
          me_vars = paste(me_vars, collapse = ", "),
          timestamp_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)
        )
        .write_metadata(paths$metadata, metadata)
      }
    }
  }

  invisible(boot_res)
}

# ---------- Published child models ----------
boot_second_aw <- run_boot_and_save(
  data_subset = CPS_IAT_multinomial |> filter(SecondGen_Asian==1, AW_0bj==1),
  generation  = "second", ancestry_filter = "AW_0bj",
  label_slug  = "second_AW", label_pretty = "Second gen: AW parents",
  seed = 2029
)
boot_second_wa <- run_boot_and_save(
  data_subset = CPS_IAT_multinomial |> filter(SecondGen_Asian==1, WA_0bj==1),
  generation  = "second", ancestry_filter = "WA_0bj",
  label_slug  = "second_WA", label_pretty = "Second gen: WA parents",
  seed = 2030
)

# ---------- Second generation: AW + WA pooled ----------
boot_second_aw_wa <- run_boot_and_save(
  data_subset = CPS_IAT_multinomial |> filter(SecondGen_Asian==1, AW_0bj==1 | WA_0bj==1),
  generation  = "second", ancestry_filter = "AW_WA_pool",
  label_slug  = "second_AW_WA", label_pretty = "Second gen: AW + WA parents (pooled)",
  seed = 2035
)

# ---------- Third generation subgroups ----------
boot_third_one <- run_boot_and_save(
  data_subset = CPS_IAT_multinomial |> filter(ThirdGen_Asian==1, OneAsian==1),
  generation  = "third", ancestry_filter = "OneAsian",
  label_slug  = "third_oneAsian", label_pretty = "Third gen: One Asian grandparent",
  seed = 2031
  )
boot_third_two <- run_boot_and_save(
  data_subset = CPS_IAT_multinomial |> filter(ThirdGen_Asian==1, TwoAsian==1),
  generation  = "third", ancestry_filter = "TwoAsian",
  label_slug  = "third_twoAsian", label_pretty = "Third gen: Two Asian grandparents",
  seed = 2032
  )

boot_third_three <- run_boot_and_save(
  data_subset = CPS_IAT_multinomial |> filter(ThirdGen_Asian==1, ThreeAsian==1),
  generation  = "third", ancestry_filter = "ThreeAsian",
  label_slug  = "third_threeAsian", label_pretty = "Third gen: Three Asian grandparents",
  seed = 2033
  )
# ---------- Third generation: 1 + 2 + 3 Asian grandparents pooled ----------
boot_third_one_two_three <- run_boot_and_save(
  data_subset = CPS_IAT_multinomial |> filter(ThirdGen_Asian==1, OneAsian==1 | TwoAsian==1 | ThreeAsian==1),
  generation  = "third", ancestry_filter = "OneTwoThree_pool",
  label_slug  = "third_oneTwoThreeAsian", label_pretty = "Third gen: 1+2+3 Asian grandparents (pooled)",
  seed = 2036
)

.log_info(sprintf("All bootstrap results saved in: %s", bootstrap_results_path))
.log_info("Set options bootstrap_show_progress = FALSE to silence iteration updates.")
