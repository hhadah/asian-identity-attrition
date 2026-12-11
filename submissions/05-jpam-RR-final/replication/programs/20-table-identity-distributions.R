#!/usr/bin/env Rscript
# Main Table 3: unweighted racial-identity distributions by generation and ancestry.
# Rows distinguish parental configuration and number of Asian-born grandparents.
# CPS race 651 is Asian only, 100 is White only, and 803/804/809/813 pool
# White-Asian, White-Hawaiian/Pacific Islander, Asian-Hawaiian/Pacific Islander,
# and all three components. Remaining codes are Other.

suppressPackageStartupMessages({
  library(data.table)
})

# ---- Paths ----------------------------------------------------------------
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
datasets_dir <- file.path(root, "data", "datasets")
tables_dir <- file.path(root, "output", "tables")
if (!dir.exists(tables_dir)) dir.create(tables_dir, recursive = TRUE)

run_id <- format(Sys.time(), "%Y%m%d-%H%M%S")
script_name <- "20-table-identity-distributions.R"
assert_true <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

categories <- c("Asian_only", "White_only", "Asian_and_White", "Other")
category_labels <- c(Asian_only = "Asian only", White_only = "White only",
                     Asian_and_White = "Asian and White", Other = "Other")

read_panel <- function(file) {
  path <- file.path(datasets_dir, file)
  assert_true(file.exists(path), sprintf("Missing input: %s", path))
  dat <- fread(path, showProgress = FALSE)
  dat[, category := fifelse(race == 651L, "Asian_only",
                      fifelse(race == 100L, "White_only",
                        fifelse(race %in% c(803L, 804L, 809L, 813L),
                                "Asian_and_White", "Other")))]
  dat
}

# ---- Row definitions ------------------------------------------------------
# Each row: label, indent level, and a logical mask over the panel.
kids <- read_panel("CPS_IAT_asian.csv")
kids[, n_asian_gp := nchar(gsub("[^A]", "", Grandparent_Type))]
kid_rows <- list(
  list(label = "First generation", indent = 0L,
       mask = kids$FirstGen_Asian == 1),
  list(label = "Second generation", indent = 0L,
       mask = kids$SecondGen_Asian == 1),
  list(label = "Both parents Asian-born", indent = 1L,
       mask = kids$SecondGen_Asian == 1 & kids$AA_0bj == 1),
  list(label = "One Asian-born parent", indent = 1L,
       mask = kids$SecondGen_Asian == 1 & (kids$AW_0bj == 1 | kids$WA_0bj == 1)),
  list(label = "Asian father--White mother", indent = 2L,
       mask = kids$SecondGen_Asian == 1 & kids$AW_0bj == 1),
  list(label = "White father--Asian mother", indent = 2L,
       mask = kids$SecondGen_Asian == 1 & kids$WA_0bj == 1),
  list(label = "Third generation", indent = 0L,
       mask = kids$ThirdGen_Asian == 1),
  list(label = "Four Asian grandparents", indent = 1L,
       mask = kids$ThirdGen_Asian == 1 & kids$n_asian_gp == 4L),
  list(label = "Three Asian grandparents", indent = 1L,
       mask = kids$ThirdGen_Asian == 1 & kids$n_asian_gp == 3L),
  list(label = "Two Asian grandparents", indent = 1L,
       mask = kids$ThirdGen_Asian == 1 & kids$n_asian_gp == 2L),
  list(label = "One Asian grandparent", indent = 1L,
       mask = kids$ThirdGen_Asian == 1 & kids$n_asian_gp == 1L)
)

adults <- read_panel("CPS_IAT_asian_adults.csv")
adult_rows <- list(
  list(label = "First generation", indent = 0L,
       mask = adults$FirstGen_Asian == 1),
  list(label = "Second generation", indent = 0L,
       mask = adults$SecondGen_Asian == 1),
  list(label = "Both parents Asian-born", indent = 1L,
       mask = adults$SecondGen_Asian == 1 & adults$AA_0bj == 1),
  list(label = "One Asian-born parent", indent = 1L,
       mask = adults$SecondGen_Asian == 1 &
         (adults$AW_0bj == 1 | adults$WA_0bj == 1)),
  list(label = "Asian father--White mother", indent = 2L,
       mask = adults$SecondGen_Asian == 1 & adults$AW_0bj == 1),
  list(label = "White father--Asian mother", indent = 2L,
       mask = adults$SecondGen_Asian == 1 & adults$WA_0bj == 1)
)

tabulate_rows <- function(dat, rows, sample_label) {
  out <- rbindlist(lapply(rows, function(r) {
    sub <- dat[r$mask]
    n <- nrow(sub)
    assert_true(n > 0, sprintf("Empty row: %s (%s)", r$label, sample_label))
    shares <- vapply(categories, function(ct) mean(sub$category == ct),
                     numeric(1))
    data.table(run_id = run_id, script = script_name, sample = sample_label,
               row_label = r$label, indent = r$indent, n_obs = n,
               share_asian_only = shares[["Asian_only"]],
               share_white_only = shares[["White_only"]],
               share_asian_and_white = shares[["Asian_and_White"]],
               share_other = shares[["Other"]])
  }))
  out
}
kid_tab <- tabulate_rows(kids, kid_rows, "children ages 17 and younger")
adult_tab <- tabulate_rows(adults, adult_rows, "adults ages 19 and older")

# Subgroup rows must partition their generation.
check_partition <- function(tab, parent, children) {
  total <- tab[row_label == parent, n_obs]
  parts <- sum(tab[row_label %in% children, n_obs])
  assert_true(total == parts,
              sprintf("%s rows (%s) do not sum to the generation total (%s)",
                      parent, format(parts, big.mark = ","),
                      format(total, big.mark = ",")))
}
check_partition(kid_tab, "Second generation",
                c("Both parents Asian-born", "One Asian-born parent"))
check_partition(kid_tab, "One Asian-born parent",
                c("Asian father--White mother", "White father--Asian mother"))
check_partition(kid_tab, "Third generation",
                c("Four Asian grandparents", "Three Asian grandparents",
                  "Two Asian grandparents", "One Asian grandparent"))
check_partition(adult_tab, "Second generation",
                c("Both parents Asian-born", "One Asian-born parent"))
check_partition(adult_tab, "One Asian-born parent",
                c("Asian father--White mother", "White father--Asian mother"))

# The text describes the non-Asian-born parent in mixed families as mostly
# US-born; record the share so the number has provenance (CPS BPL 9900 is
# "United States").
mixed_kids <- kids[SecondGen_Asian == 1 & (AW_0bj == 1 | WA_0bj == 1)]
us_born_parent <- fifelse(mixed_kids$AW_0bj == 1, mixed_kids$mbpl == 9900L,
                          mixed_kids$fbpl == 9900L)
us_born_share <- data.table(
  run_id = run_id, script = script_name,
  group = c("AW mothers", "WA fathers", "pooled"),
  share_us_born = c(mean(us_born_parent[mixed_kids$AW_0bj == 1]),
                    mean(us_born_parent[mixed_kids$WA_0bj == 1]),
                    mean(us_born_parent)),
  n_obs = c(sum(mixed_kids$AW_0bj == 1), sum(mixed_kids$WA_0bj == 1),
            nrow(mixed_kids))
)
write.csv(us_born_share,
          file.path(tables_dir, "tab02-mixed-parent-us-born-share.csv"),
          row.names = FALSE)
cat(sprintf("Non-Asian-born parent US-born: AW %.3f, WA %.3f, pooled %.3f\n",
            us_born_share$share_us_born[1], us_born_share$share_us_born[2],
            us_born_share$share_us_born[3]))

write.csv(kid_tab, file.path(tables_dir, "tab02-observations-by-gen.csv"),
          row.names = FALSE)
write.csv(adult_tab,
          file.path(tables_dir, "tab54-observations-by-gen-adults.csv"),
          row.names = FALSE)

# Export the whole-percent value used in the manuscript text.
fragment_dir <- file.path(tables_dir, "fragments")
if (!dir.exists(fragment_dir)) dir.create(fragment_dir, recursive = TRUE)
one_gp_share <- kid_tab[
  row_label == "One Asian grandparent", share_asian_only]
assert_true(length(one_gp_share) == 1L && is.finite(one_gp_share),
            "Expected one finite Asian-only share for one Asian grandparent.")
writeLines(paste0(formatC(100 * one_gp_share, format = "f", digits = 0), "%"),
           file.path(fragment_dir, "one-grandparent-asian-only-percent.tex"))

# ---- LaTeX ----------------------------------------------------------------
fmt_share <- function(x) formatC(x, format = "f", digits = 2)
fmt_n <- function(n) formatC(n, format = "d", big.mark = ",")
row_tex <- function(tab) {
  vapply(seq_len(nrow(tab)), function(i) {
    r <- tab[i]
    label <- if (r$indent == 0L) sprintf("\\textbf{%s}", r$row_label) else
      paste0(strrep("\\hspace{1em}", r$indent), r$row_label)
    sprintf("%s & %s & %s & %s & %s & %s\\\\", label, fmt_n(r$n_obs),
            fmt_share(r$share_asian_only), fmt_share(r$share_white_only),
            fmt_share(r$share_asian_and_white), fmt_share(r$share_other))
  }, character(1))
}
header <- c(
  "\\toprule",
  " & & \\multicolumn{4}{c}{Share self-reporting each identity} \\\\",
  "\\cmidrule(l{3pt}r{3pt}){3-6}",
  " & Observations & Asian only & White only & \\specialcell{Asian and \\\\ White} & Other\\\\",
  "\\midrule"
)
# Combine the child and adult panels.
tex <- c(
  "\\begin{table}[H]", "\\centering", "\\small\\setstretch{1.0}",
  "\\caption{Self-Reported Racial Identity of People of Asian Ancestry by Age Group and Generation \\label{tab:asianbygen}}",
  "\\begin{threeparttable}", "\\begin{tabular}{lccccc}", header,
  "\\multicolumn{6}{l}{\\textbf{Panel A: Children ages 17 and younger}}\\\\",
  "\\addlinespace", row_tex(kid_tab), "\\midrule",
  "\\multicolumn{6}{l}{\\textbf{Panel B: Adults ages 19 and older}}\\\\",
  "\\addlinespace", row_tex(adult_tab), "\\bottomrule", "\\end{tabular}",
  "\\begin{tablenotes}", "\\footnotesize",
  "\\item[1] Panel A includes children of Asian ancestry ages 17 and younger living in intact families; Panel B includes adults of Asian ancestry ages 19 and older. First-generation respondents were born in an Asian country. Second-generation respondents are native-born with at least one Asian-born parent. ``One Asian-born parent'' rows require the other parent to be born outside Asia; AW and WA follow the paper's convention. Third-generation children are native-born with native-born parents and at least one Asian-born grandparent. Grandparents' birthplaces are not observed for adults, so their third generation cannot be identified.",
  "\\item[2] Columns report racial identity shares. ``Asian and White'' pools White--Asian, White--Hawaiian/Pacific Islander, Asian--Hawaiian/Pacific Islander, and White--Asian--Hawaiian/Pacific Islander responses (CPS codes 803, 804, 809, and 813). ``Other'' contains the remaining responses and is excluded from the multinomial logit. Shares may not sum to one because of rounding.",
  "\\item[3] Source: 2004--2021 Current Population Survey.",
  "\\end{tablenotes}", "\\end{threeparttable}", "\\end{table}"
)
writeLines(tex, file.path(tables_dir, "tab02-observations-by-gen.tex"))
cat(sprintf("Wrote combined identity table: %d children rows and %d adult rows\n", nrow(kid_tab), nrow(adult_tab)))
