# Construct state-level bias proxies in two-year blocks.
# Inputs: Project Implicit Asian American IAT, full ANES cumulative CSV,
# and prepared state-year hate-crime rates; paths are set by 01-prepare-data.R.
# ANES recodes are standardized across the full cumulative file.
suppressPackageStartupMessages({
  library(data.table)
  library(readr)
  library(dplyr)
  library(cdlTools)
})

Asia_IAT <- fread(Implicit_asian_Harvard)
Asia_IAT <- Asia_IAT[session_status == "C"]
Asia_IAT <- as.data.frame(Asia_IAT)
# Retain the IAT outcomes, quality controls, state, and year used below.
Asia_IAT <- Asia_IAT %>%
  select(D_biep.White_American_all, att_7, pct_300, PCT_error_3467, STATE, year) %>%
  mutate(Implicit = D_biep.White_American_all,
         Explicit = att_7,
         Error = case_when(pct_300 <= 10 & PCT_error_3467 <= 30 ~ "No",
                           pct_300 > 10 | PCT_error_3467 > 30 ~ "Yes")) %>%
  filter(Error == "No") %>%
  rename(state = STATE)


state_abbreviations <- c(state.abb, "DC")
state_info <- data.frame(
  state = state_abbreviations,
  state.no = as.numeric(cdlTools::fips(state_abbreviations, to = "FIPS")),
  state.name = tolower(cdlTools::fips(state_abbreviations, to = "Name")),
  stringsAsFactors = FALSE
)
state_info <- state_info[order(state_info$state.no), ]
rownames(state_info) <- NULL

Asia_IAT <- Asia_IAT[Asia_IAT$state != "",]

Asia_IAT <- left_join(Asia_IAT,
                      state_info,
                      na_matches = "never",
                      by = c("state")) |>
  rename(state_abr = state)

Asia_IAT <- Asia_IAT |>
  rename(state = state.name)

skin_grouped_bystate <- Asia_IAT |>
  group_by(state.no, year) |>
  summarise(value = mean(Implicit, na.rm = TRUE),
            Explicit_value = mean(Explicit, na.rm = TRUE)) |>
  select(state.no,
         year,
         Explicit_value,
         value) |>
  rename("statefip" = "state.no")

ANES <- read_csv(ANES_dir) |>
    rename(year             = VCF0004,
           statefip         = VCF0901a,
           state_ab         = VCF0901b,
           gender           = VCF0104,
           age              = VCF0103,
           race_det         = VCF0105a,
           race             = VCF0105b,
           race_sum         = VCF0106,
           educ             = VCF0110,
           party_identity   = VCF0303,
           race_res_1       = VCF9040,
           race_res_2       = VCF9039,
           race_res_3       = VCF9042,
           race_res_4       = VCF9041,
           feelings_hisp    = VCF0217,
           feelings_blk     = VCF0206,
           feelings_wmn     = VCF0225,
           feelings_asn     = VCF0227,
           hardworking_blk  = VCF9271,
           hardworking_hisp = VCF9272,
           hardworking_asn  = VCF9273
           ) |>
    select(
        year, statefip, state_ab,
        gender, age, race_det, race_det, race_sum, educ, party_identity,
        race_res_1, race_res_2, race_res_3, race_res_4,
        feelings_hisp, feelings_blk, feelings_wmn, feelings_asn,
       hardworking_blk, hardworking_hisp, hardworking_asn
    )

ANES <- ANES |>
  mutate(race_res_1_rec = case_when(race_res_1 == 1   ~ 4/4,
                                    race_res_1 == 2   ~ 3/4,
                                    race_res_1 == 3   ~ 2/4,
                                    race_res_1 == 4   ~ 1/4,
                                    race_res_1 == 5   ~ 0,
                                    TRUE ~ NA_real_),
         race_res_2_rec = case_when(race_res_2 == 1   ~ 0,
                                    race_res_2 == 2   ~ 1/4,
                                    race_res_2 == 3   ~ 2/4,
                                    race_res_2 == 4   ~ 3/4,
                                    race_res_2 == 5   ~ 4/4,
                                    TRUE ~ NA_real_),
         race_res_3_rec = case_when(race_res_3 == 1   ~ 0,
                                    race_res_3 == 2   ~ 1/4,
                                    race_res_3 == 3   ~ 2/4,
                                    race_res_3 == 4   ~ 3/4,
                                    race_res_3 == 5   ~ 4/4,
                                    TRUE ~ NA_real_),
         race_res_4_rec = case_when(race_res_4 == 1   ~ 4/4,
                                    race_res_4 == 2   ~ 3/4,
                                    race_res_4 == 3   ~ 2/4,
                                    race_res_4 == 4   ~ 1/4,
                                    race_res_4 == 5   ~ 0,
                                    TRUE ~ NA_real_),
         feelings_hisp = case_when(feelings_hisp <= 97 ~ feelings_hisp/100,
                                  feelings_hisp == 98 ~ 0,
                                  feelings_hisp == 99 ~ 0,
                                  TRUE ~ NA_real_),
         feelings_blk = case_when(feelings_blk <= 97 ~ feelings_blk/100,
                                       feelings_blk == 98 ~ 0,
                                       feelings_blk == 99 ~ 0,
                                       TRUE ~ NA_real_),
         feelings_wmn = case_when(feelings_wmn <= 97 ~ feelings_wmn/100,
                                 feelings_wmn == 98 ~ 0,
                                 feelings_wmn == 99 ~ 0,
                                 TRUE ~ NA_real_),
         feelings_asn = case_when(feelings_asn <= 97 ~ feelings_asn/100,
                                       feelings_asn == 98 ~ 0,
                                       feelings_asn == 99 ~ 0,
                                       TRUE ~ NA_real_),
         hardworking_blk = case_when(hardworking_blk <= 7 ~ hardworking_blk/7,
                                 hardworking_blk == -8 ~ 0,
                                 hardworking_blk == -9 ~ 0,
                                 TRUE ~ NA_real_),
         hardworking_hisp = case_when(hardworking_hisp <= 7 ~ hardworking_hisp/7,
                             hardworking_hisp == -8 ~ 0,
                             hardworking_hisp == -9 ~ 0,
                             TRUE ~ NA_real_),
         hardworking_asn = case_when(hardworking_asn <= 7 ~ hardworking_asn/7,
                             hardworking_asn == -8 ~ 0,
                             hardworking_asn == -9 ~ 0,
                             TRUE ~ NA_real_)

        )
ANES <- ANES |>
  mutate(race_anim = rowMeans(ANES[c("race_res_1_rec", "race_res_2_rec", "race_res_3_rec", "race_res_4_rec",
                                     "feelings_asn")], na.rm = T))
ANES <- ANES |>
       mutate(scaled_index = scale(race_anim, center = T, scale = T))
ANES_grouped_bystate_year <- ANES |>
  group_by(statefip, year) |>
  summarise(Mean_Index = mean(scaled_index, na.rm = TRUE)) |>
  select(statefip,
         Mean_Index,
         year) |>
  mutate(state = fips(statefip, to = "Name"))

ANES_grouped_bystate_year <- ANES_grouped_bystate_year |>
  mutate(state = tolower(state),
         Join_year = year) |>
  filter(!is.na(Mean_Index))

ANES_grouped_bystate_year  <- ANES_grouped_bystate_year |>
  mutate(Trump_2015 = case_when(year <= 2015 ~ 0,
                                year >  2015 ~ 1,
                                ))
Asian_hatecrime <- read_csv(hate_crime) |>
    rename(statefip = fstate)

Asian_hatecrime <- Asian_hatecrime |>
  filter(biasmo1 == 14) |>
  group_by(year, statefip) |>
  summarize(hate_crimes_per_100000 = sum(hate_crimes_per_100000),
            hate_crimes = sum(hate_crimes))
ANES_grouped_bystate_year <- ANES_grouped_bystate_year |>
  mutate(Join_year = case_when(year == 1994 ~ 1994,
                               year == 1996 ~ 1996,
                               year == 1998 ~ 1998,
                               year == 2000 ~ 2000,
                               year == 2002 ~ 2002,
                               year == 2004 ~ 2004,
                               year == 2008 ~ 2008,
                               year == 2012 ~ 2012,
                               year == 2016 ~ 2016,
                               year == 2020 ~ 2020,
                               TRUE ~ NA_real_))

skin_grouped_bystate <- skin_grouped_bystate |>
  mutate(Join_year = case_when(year == 2004 | year == 2005 ~ 2004,
                               year == 2006 | year == 2007 ~ 2006,
                               year == 2008 | year == 2009 ~ 2008,
                               year == 2010 | year == 2011 ~ 2010,
                               year == 2012 | year == 2013 ~ 2012,
                               year == 2014 | year == 2015 ~ 2014,
                               year == 2016 | year == 2017 ~ 2016,
                               year == 2018 | year == 2019 ~ 2018,
                               year == 2020 | year == 2021 ~ 2020,
                               TRUE ~ NA_real_))
Asian_hatecrime <- Asian_hatecrime |>
  mutate(Join_year = case_when(
                               year == 1994 | year == 1995 ~ 1994,
                               year == 1996 | year == 1997 ~ 1996,
                               year == 1998 | year == 1999 ~ 1998,
                               year == 2000 | year == 2001 ~ 2000,
                               year == 2002 | year == 2003 ~ 2002,
                               year == 2004 | year == 2005 ~ 2004,
                               year == 2006 | year == 2007 ~ 2006,
                               year == 2008 | year == 2009 ~ 2008,
                               year == 2010 | year == 2011 ~ 2010,
                               year == 2012 | year == 2013 ~ 2012,
                               year == 2014 | year == 2015 ~ 2014,
                               year == 2016 | year == 2017 ~ 2016,
                               year == 2018 | year == 2019 ~ 2018,
                               year == 2020 | year == 2021 ~ 2020,
                               TRUE ~ NA_real_))

skin_grouped_bystate <- skin_grouped_bystate |>
  group_by(statefip, Join_year) |>
  summarise(value = mean(value, na.rm = TRUE),
            Explicit_value = mean(Explicit_value, na.rm = TRUE))
Asian_hatecrime <- Asian_hatecrime |>
  group_by(statefip, Join_year) |>
  summarise(hate_crimes_per_100000 = sum(hate_crimes_per_100000, na.rm = TRUE))

ANES_grouped_bystate_year <- ANES_grouped_bystate_year |>
  filter(!is.na(Join_year)) |>
  rename("state_anes" = "state",
         "year_anes" = "year"
  )

state_year_bias_proxies <- full_join(ANES_grouped_bystate_year,
                           skin_grouped_bystate,
                           by = c("statefip", "Join_year"),
                           na_matches = "never")
state_year_bias_proxies <- full_join(state_year_bias_proxies,
                           Asian_hatecrime,
                           by = c("statefip", "Join_year"),
                           na_matches = "never")

state_year_bias_proxies <- state_year_bias_proxies |>
  mutate(
    Mean_Index = as.numeric(Mean_Index),
    hate_crimes_per_100000 = ifelse(is.na(hate_crimes_per_100000), 0, hate_crimes_per_100000),
    value = as.numeric(value)
  ) |>
  rowwise() |>
  mutate(Value = sum(c(Mean_Index,
                       hate_crimes_per_100000,
                       value), na.rm = T)) |>
  ungroup()

state_year_bias_proxies <- state_year_bias_proxies |>
  mutate(state = fips(statefip, to = "Name"))
write_csv(state_year_bias_proxies, file.path(datasets,"state_year_bias_proxies.csv"))

