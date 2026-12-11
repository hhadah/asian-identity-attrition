# Prepare the ACS migration analysis panel for Main Table 6.
# Match bias at survey location/year, birth location/year, and lagged survey year.
suppressPackageStartupMessages({
  library(readr)
  library(data.table)
  library(dplyr)
})
if (!exists("ACS_path", inherits = TRUE))
  ACS_path <- file.path(datasets, "ACS_DataTable_asians.csv")
if (!exists("CPS_asian_mean", inherits = TRUE))
  CPS_asian_mean <- file.path(datasets, "CPS_Objective_Asian_Percentage_bystate_DataTable.csv")

# Select children younger than 18.
Skin_Iat <- read_csv(file.path(datasets,"state_year_bias_proxies.csv"))

ACS <- fread(ACS_path)
ACS <- as.data.frame(ACS)
ACS <- ACS |>
  filter(age<18) |>
  mutate(birthyr_join =  case_when(birthyr == 2005 ~ 2004,
                                birthyr == 2006 ~ 2006,
                                birthyr == 2007 | birthyr == 2008 ~ 2008,
                                birthyr == 2009 | birthyr == 2010 ~ 2010,
                                birthyr == 2011 | birthyr == 2012 ~ 2012,
                                birthyr == 2013 | birthyr == 2014 ~ 2014,
                                birthyr == 2015 | birthyr == 2016 ~ 2016,
                                birthyr == 2017 | birthyr == 2018 ~ 2018,
                                birthyr == 2019 | birthyr == 2020 ~ 2020
                                ),
        Join_year = case_when(year == 2005 ~ 2004,
                                year == 2006 ~ 2006,
                                year == 2007 | year == 2008 ~ 2008,
                                year == 2009 | year == 2010 ~ 2010,
                                year == 2011 | year == 2012 ~ 2012,
                                year == 2013 | year == 2014 ~ 2014,
                                year == 2015 | year == 2016 ~ 2016,
                                year == 2017 | year == 2018 ~ 2018,
                                year == 2019 | year == 2020 ~ 2020
                                ))

Skin_Iat <- Skin_Iat %>%
  group_by(statefip, Join_year
  ) %>%
  summarise(mean_skin = mean(value, na.rm = TRUE),
            Mean_Index = mean(Mean_Index, na.rm = TRUE),
            hate_crimes_per_100000 = mean(hate_crimes_per_100000, na.rm = TRUE))

# Match current-state bias at the survey year.
ACS_IAT <- left_join(ACS,
                     Skin_Iat,
                     na_matches = "never",
                     by = c("statefip", "Join_year")) |>
  mutate(Female = case_when(sex == 2 ~ 1,
                            sex == 1 ~ 0))

# Match birth-state bias at the birth year.
Skin_Iat <- Skin_Iat |>
  rename(birthyr_join = Join_year,
         bpl=statefip,
         bplMean_Index = Mean_Index,
         bplmean_skin = mean_skin,
         bplhate_crimes_per_100000 = hate_crimes_per_100000)

ACS_IAT <- left_join(ACS_IAT,
                     Skin_Iat,
                     na_matches = "never",
                     by = c("bpl", "birthyr_join")) |>
  mutate(Female = case_when(sex == 2 ~ 1,
                            sex == 1 ~ 0))

# Match current-state bias at the lagged survey year block.
Skin_Iat <- Skin_Iat |>
  select(birthyr_join, bpl, bplMean_Index, bplmean_skin, bplhate_crimes_per_100000) |>
  rename(migyr = birthyr_join,
         statefip=bpl,
         migMean_Index = bplMean_Index,
         migmean_skin = bplmean_skin,
         mighate_crimes_per_100000 = bplhate_crimes_per_100000)

ACS_IAT <- ACS_IAT |>
  mutate(migyr =
                      case_when(year == 2005 ~ 2004,
                                year == 2006 ~ 2005,
                                year == 2007 | year == 2008 ~ 2006,
                                year == 2009 | year == 2010 ~ 2008,
                                year == 2011 | year == 2012 ~ 2010,
                                year == 2013 | year == 2014 ~ 2012,
                                year == 2015 | year == 2016 ~ 2014,
                                year == 2017 | year == 2018 ~ 2016,
                                year == 2019 | year == 2020 ~ 2018
                                )
  )

ACS_IAT <- left_join(ACS_IAT,
                     Skin_Iat,
                     na_matches = "never",
                     by = c("statefip", "migyr")) |>
  mutate(Female = case_when(sex == 2 ~ 1,
                            sex == 1 ~ 0))

# data cleaning
ACS_IAT <- ACS_IAT |>
  filter(Type_Asian != "") |>
  mutate(
         Age = age,
         Age_sq = age^2,
         Age_cube = age^3,
         Age_quad = age^4,
         AA = ifelse(Asian_Dad == 1 & Asian_Mom == 1, 1, 0),
         AW = ifelse(Asian_Dad == 1 & Asian_Mom == 0, 1, 0),
         WA = ifelse(Asian_Dad == 0 & Asian_Mom == 1, 1, 0),
         WW = ifelse(Asian_Dad == 0 & Asian_Mom == 0, 1, 0),
         AA_0bj = ifelse((AsianPOB_Father == 1 & AsianPOB_Mother == 1), 1, 0),
         AW_0bj = ifelse((AsianPOB_Father == 1 & AsianPOB_Mother == 0), 1, 0),
         WA_0bj = ifelse((AsianPOB_Father == 0 & AsianPOB_Mother == 1), 1, 0),
         WW_0bj = ifelse((AsianPOB_Father == 0 & AsianPOB_Mother == 0), 1, 0),
         ParentType = case_when(AA == 1 ~ "Asian-Asian",
                                AW == 1 ~ "Asian-White",
                                WA == 1 ~ "White-Asian",
                                WW == 1 ~ "White-White"),
         ParentType = as.factor(ParentType),
         ParentType2 = case_when(AA_0bj == 1 ~ "Asian-Asian",
                                 AW_0bj == 1 ~ "Asian-White",
                                 WA_0bj == 1 ~ "White-Asian",
                                 WW_0bj == 1 ~ "White-White"),
         ParentType2 = as.factor(ParentType2),
         weight = case_when(!is.na(hhwt) ~ hhwt))

# Open fraction Asian data

CPS_frac <- fread(CPS_asian_mean)
CPS_frac <- as.data.frame(CPS_frac)

ACS_IAT <- left_join(ACS_IAT,
                     CPS_frac,
                     na_matches = "never",
                     by = c("statefip", "year")) |>
  rename(frac_asian = MeanAsian)

# save
write_csv(ACS_IAT, file.path(datasets,"ACS_IAT.csv"))
