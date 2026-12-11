# Data files and preparation

The package supplies two CPS datasets. The setup script extracts each archive
to `data/datasets/` under the exact CSV filename shown below.

| Supplied archive | CSV filename read by the code | Sample |
|---|---|---|
| `data/datasets/CPS_IAT_asian.csv.zip` | `CPS_IAT_asian.csv` | 129,078 children ages 17 and younger, 2004–2021 |
| `data/datasets/CPS_IAT_asian_adults.csv.zip` | `CPS_IAT_asian_adults.csv` | 388,925 adults ages 19–85, 2004–2021 |

Raw source files and the ACS analysis dataset must be obtained separately. No
bootstrap checkpoints, draws, metadata, or comparison CSV files are supplied.
See [README.md](README.md) for download sources and required filenames.

## Raw inputs

Save the following files under `data/raw/`. These names match
`01-prepare-data.R`.

| Input | Required file or directory |
|---|---|
| IPUMS CPS CSV with attached parent characteristics | `cps_00062.csv` |
| IPUMS USA ACS CSV with attached parent characteristics | `usa_00046.csv` |
| IPUMS USA all-person Census population CSV | `usa_population.csv`, with `YEAR`, `SAMPLE`, `STATEFIP`, `PERWT`; sample codes 199001, 200001, 201001 |
| Project Implicit Asian American IAT public CSV | `Asian_IAT.public.2004-2021.csv` |
| Full ANES cumulative CSV, September 16, 2022 release | `anes_timeseries_cdf_csv_20220916.csv` |
| Extracted annual UCR hate-crime files | `ucr/`, containing DS0002 TSV files with names ending in `0002-Data.tsv` |

Download the annual UCR Hate Crime studies for 1992–2019 and extract their
DS0002 incident files into `data/raw/ucr/`. Keep the study-number subfolders.
The code searches these folders recursively, reads the year from `MASTERYR`,
and selects anti-Asian incidents using `BIASMO1 == 14`.
`programs/preparation/ucr-studies.csv` lists the annual ICPSR study IDs.

The IPUMS extract numbers 62 and 46 are local filenames. Rename new downloads
to match them. Select the variables in
`programs/preparation/ipums-extract-variables.csv`, keep their numeric codes,
and include the attached parent columns. Download all racial groups for CPS;
the code needs them to calculate state population shares. Extract specifications
and their limits are in `programs/preparation/IPUMS-extraction-notes.md`.

## Preparation order and generated filenames

`01-prepare-data.R` runs these scripts in `programs/preparation/`:

1. `00-clean-ipums-cps.R`: selects CPS Asian ancestry records and calculates state–year Asian population shares.
2. `01-clean-ipums-acs.R`: selects ACS Asian ancestry records.
3. `02-clean-ucr-hate-crimes.R`: counts annual anti-Asian incidents.
4. `03-build-hate-crime-rates.R`: calculates rates using 1990 population before 2000, 2000 population for 2000–2009, and 2010 population thereafter.
5. `04-clean-implicit-project-asian.R`: prepares state–year IAT, ANES, and hate-crime proxies in `state_year_bias_proxies.csv`.
6. `05-merge-asian-iat-cps.R`: builds the child CPS analysis file and bias index. This step is skipped when the supplied child file is present.
7. `06-merge-asian-iat-cps-adults.R`: builds the adult CPS analysis file and bias index. This step is skipped when the supplied adult file is present.
8. `07-prepare-acs-migration.R`: builds the ACS migration analysis file.

The scripts write these files to `data/datasets/`. Keep the filenames as shown;
the later scripts read them by name.

| File | Role |
|---|---|
| `CPS_DataTable_Asians.csv` | Intermediate CPS Asian ancestry records |
| `CPS_Objective_Asian_Percentage_bystate_DataTable.csv` | Intermediate CPS state–year Asian population shares |
| `ACS_DataTable_asians.csv` | Intermediate ACS Asian ancestry records |
| `hate_crime_data.csv` | Intermediate anti-Asian incident counts |
| `hate_crime_data_per_thousands.csv` | Intermediate hate-crime rates per 100,000 residents, despite the filename |
| `state_year_bias_proxies.csv` | Intermediate state–year bias proxies |
| `CPS_IAT_asian.csv` | Child analysis dataset; supplied |
| `CPS_IAT_asian_adults.csv` | Adult analysis dataset; supplied |
| `ACS_IAT.csv` | ACS migration analysis dataset; not supplied |

The UCR source ends in 2019. The code keeps its existing rules for merging
proxies in later years. Bootstrap estimation writes new results to
`output/bootstrap/`; data preparation does not require those results.

## Reproduction limits

The original IPUMS DDI files and complete portal sample selections were
unavailable. The variable list identifies what the code needs, but cannot
recover those extract settings.

The supplied adult file contains the manuscript's 388,925 observations, and its
bias index matches the historical index. Rebuilding this sample from new raw
downloads has not been verified. The available preparation code selects adults
older than 18 and requires complete data for the bias-index calibration,
including family income. Its recorded calibration sample contains 48,115
observations. `01-prepare-data.R` retains the supplied adult file and stops if
the adult analysis file does not contain 388,925 records. The sample filters
have not been changed to force a match.

Checks using the author's existing child, adult, and ACS files reproduced the
manuscript's descriptive, marriage, migration, heterogeneity, fixed-effects,
and between-model comparison tables. The pooled multinomial coefficients and
model tests were also reproduced. The pooled model's marginal-effect CSV and
table remain reference outputs from that run. A complete rebuild from newly
downloaded raw data and a full bootstrap rerun have not been verified.

`03-smoke-test.R` runs the analyses on small subsets with three bootstrap
replications and writes test outputs separately. It checks that the code runs;
the estimates are not manuscript results. It skips raw-data preparation, ACS
analyses, and the full-sample bias-index matching checks.

## Plotting assets and reference outputs

`assets/diag.png` and `iatexample1.png` through `iatexample5.png` are static
illustrations. `assets/census_divisions_contiguous.rds` contains nine division
outlines dissolved from the Census Bureau's 2019 county cartographic boundaries
at 1:500,000 scale. These boundaries let the maps run without a live download;
they contain no respondent records.

`output/` contains reference figures and tables, including the bootstrap PNG
figures, LaTeX tables, and prose fragments. The bootstrap summaries and
comparison datasets used to make those exhibits are excluded. Runs without
`--bootstrap` leave the reference bootstrap exhibits unchanged.
