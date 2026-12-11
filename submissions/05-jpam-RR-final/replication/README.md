# Replication package

**The Effect of Racial and Ethnic Attitudes on Asian Identity in the U.S.**  
Hussain Hadah — November 2026.

## Included data

Two CPS datasets are included as ZIP archives in `data/datasets/`. The setup
script extracts them automatically. The analysis scripts read the CSV filenames
shown below; keep those names when extracting the files yourself.

| Archive | Required CSV filename | Observations and coverage |
|---|---|---|
| `CPS_IAT_asian.csv.zip` | `CPS_IAT_asian.csv` | 129,078 children ages 17 and younger, 2004–2021 |
| `CPS_IAT_asian_adults.csv.zip` | `CPS_IAT_asian_adults.csv` | 388,925 adults ages 19–85, 2004–2021 |

No saved bootstrap checkpoints, draws, metadata, or comparison CSV files are
included.

The files contain records of people of Asian ancestry, including racial
identification, demographic and family characteristics, education, CPS weights,
state–year bias proxies, and the composite bias index (`lw_index`). The ACS
analysis file and raw source data must be obtained separately. The package also
contains static illustrations and map boundaries in `assets/`, and reference
tables and figures in `output/`.

## External data: required filenames

Save downloads at the paths below, relative to the package root. Rename new
IPUMS extracts to match these filenames; the numbers in the filenames identify
the author's extracts. Retain the numeric IPUMS codes and attached parent
characteristics listed in `programs/preparation/ipums-extract-variables.csv`.

| Data to obtain | Source and coverage | Required saved path |
|---|---|---|
| CPS person records, all racial groups, with parent attachments | [IPUMS CPS](https://cps.ipums.org/cps/), study years 2004–2021 | `data/raw/cps_00062.csv` |
| ACS person records with parent attachments | [IPUMS USA](https://usa.ipums.org/usa/), 2005–2020 | `data/raw/usa_00046.csv` |
| All-person Census population extract | [IPUMS USA](https://usa.ipums.org/usa/), 1990, 2000, 2010; variables `YEAR`, `SAMPLE`, `STATEFIP`, `PERWT` | `data/raw/usa_population.csv` |
| Asian American IAT public data | [Project Implicit](https://implicit.harvard.edu/implicit/faqs.html), public data archive, 2004–2021 | `data/raw/Asian_IAT.public.2004-2021.csv` |
| Full ANES cumulative CSV | [ANES Time Series Cumulative Data File](https://electionstudies.org/data-center/anes-time-series-cumulative-data-file/), September 16, 2022 release | `data/raw/anes_timeseries_cdf_csv_20220916.csv` |
| Annual UCR Hate Crime incident files | [UCR data series](https://catalog.data.gov/dataset/uniform-crime-reporting-program-data-series-16edb), 1992–2019; ICPSR study IDs in `programs/preparation/ucr-studies.csv` | Extract into `data/raw/ucr/`, retaining each annual DS0002 TSV filename ending in `0002-Data.tsv` and its study subfolder |

`01-prepare-data.R` writes `ACS_IAT.csv` to `data/datasets/` and retains the two
supplied CPS files. If you already have the prepared ACS file, save it as
`data/datasets/ACS_IAT.csv`.

[DATA_SOURCES.md](DATA_SOURCES.md) lists the intermediate files, preparation
steps, and limits of the adult-sample reconstruction.

## Run

Run these commands from the package root:

```sh
Rscript 00-install-packages.R  # if required packages are missing
Rscript 02-run-all.R --cps-only
```

The CPS-only command runs the child and adult analyses using the supplied
datasets. It skips ACS migration estimates, bootstrap figures, and bootstrap
comparison tables. The pooled multinomial model can still take substantial
time. Use the smoke test below for a quick execution check.

To generate only the bias trends, maps, scatterplots, and child racial-identity
distributions, run `Rscript 02-run-all.R --figures-only`.

For ACS migration estimates as well, obtain the external inputs and run:

```sh
Rscript 01-prepare-data.R
Rscript 02-run-all.R
```

Preparation retains the supplied CPS files. Rebuilding the adult sample from
raw data has not been verified; the available preparation code produces a
smaller sample. See `DATA_SOURCES.md` for this limitation. Preparation stops if
the adult file does not contain the manuscript's 388,925 observations.

Add `--bootstrap` to recompute the bootstrap estimates. The default is 1,000
individual resamples within region–year strata. These runs can take days or
weeks. Summaries are written to `output/bootstrap/`, figures to
`output/figures/`, and tables to `output/tables/`.

```sh
# Child bootstrap, child comparisons, and figures
Rscript 02-run-all.R --figures-only --bootstrap

# Child and adult CPS analyses, including both bootstraps: supplied data only
Rscript 02-run-all.R --cps-only --bootstrap

# All analyses, including ACS migration: external ACS data required
Rscript 02-run-all.R --bootstrap
```

## Quick execution test

```sh
Rscript 03-smoke-test.R
```

This test selects small subsamples from the supplied CPS files and runs the
child and adult analyses with three bootstrap repetitions. It writes test data
and results to a separate temporary directory, leaving the package's reference
outputs unchanged. The console reports the result and the test directory.

The smoke test also requires the `zip` command. The recorded run completed in
33.4 seconds; see [SMOKE_TEST_REPORT.md](SMOKE_TEST_REPORT.md) for coverage,
results, and warnings.

The test checks execution and output creation. It does not reproduce the
paper's estimates or confidence intervals. It skips raw-data preparation, ACS
analyses, and the full-sample bias-index checks: recalibrating an index on a
subsample would not reproduce the index fitted to the original sample.

## Outputs and script order

Without `--bootstrap`, the reference bootstrap figures and tables in `output/`
are left in place and are not regenerated. `EXHIBITS.csv` lists the scripts and
output files for each exhibit. Use the runners to handle script dependencies;
files are numbered consecutively within `programs/` and `programs/preparation/`.
The four root scripts install packages, prepare data, run the analyses, and run
the smoke test.

`sessionInfo.txt` records R 4.5.2 and the package versions. Fonts and map
rendering may differ from the paper.
