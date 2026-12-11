# Prepare CPS Asian ancestry records and state-year Asian population shares.
# Input: IPUMS CPS CSV with attached parent characteristics (see README).
suppressPackageStartupMessages({library(data.table); library(dplyr)})
if (!exists("datasets")) datasets <- file.path(Sys.getenv("ASIAN_IDENTITY_ROOT", getwd()), "data", "datasets")
dir.create(datasets, recursive = TRUE, showWarnings = FALSE)
if (!exists("CPS_raw_path")) CPS_raw_path <- file.path(Sys.getenv("ASIAN_IDENTITY_ROOT", getwd()), "data", "raw", "cps_00062.csv")
if (!file.exists(CPS_raw_path)) stop("Missing IPUMS CPS CSV: ", CPS_raw_path)
CPS <- fread(CPS_raw_path)
names(CPS) <- tolower(names(CPS))

CPS[, `:=`(Hispanic = ifelse(hispan >= 100 & hispan < 901 & (race == 100), 1, 0))]

CPS[, `:=`(Hispanic_Dad = ifelse(hispan_pop >= 100 & hispan_pop < 901 & (race_pop == 100), 1, 0), Hispanic_Mom = ifelse(hispan_mom >=
    100 & hispan_mom < 901 & (race_mom == 100), 1, 0))]

CPS[, `:=`(White_Dad = ifelse(Hispanic_Dad != 1 & race_pop == 100, 1, 0), White_Mom = ifelse(Hispanic_Mom != 1 &
    race_mom == 100, 1, 0))]

CPS[, `:=`(Asian = ifelse((race >= 650 & race <= 652) & Hispanic == 0, 1, 0))]

CPS[, `:=`(NativeBorn = ifelse((bpl <= 12090 & bpl >= 9900 & bpl != 11000), 1, 0))]

CPS[, `:=`(NativeBorn_Dad = ifelse((fbpl <= 12090 & fbpl >= 9900 & fbpl != 11000), 1, 0))]

CPS[, `:=`(NativeBorn_Mom = ifelse((mbpl <= 12090 & mbpl >= 9900 & mbpl != 11000), 1, 0))]

CPS[, `:=`(NativeBorn_MatGrandMother = ifelse((mbpl_mom <= 12090 & mbpl_mom >= 9900 & mbpl_mom != 11000), 1, 0))]

CPS[, `:=`(NativeBorn_PatGrandMother = ifelse((mbpl_pop <= 12090 & mbpl_pop >= 9900 & mbpl_pop != 11000), 1, 0))]

CPS[, `:=`(NativeBorn_MatGrandFather = ifelse((fbpl_mom <= 12090 & fbpl_mom >= 9900 & fbpl_mom != 11000), 1, 0))]

CPS[, `:=`(NativeBorn_PatGrandFather = ifelse((fbpl_pop <= 12090 & fbpl_pop >= 9900 & fbpl_pop != 11000), 1, 0))]

CPS[, `:=`(AsianPOB = ifelse((bpl <= 51800 & bpl >= 50000), 1, 0), AsianPOB_Father = ifelse((fbpl <= 51800 & fbpl >=
    50000), 1, 0), AsianPOB_Mother = ifelse((mbpl <= 51800 & mbpl >= 50000), 1, 0), AsianPOB_MatGrandMother = ifelse((mbpl_mom <=
    51800 & mbpl_mom >= 50000), 1, 0), AsianPOB_PatGrandMother = ifelse((mbpl_pop <= 51800 & mbpl_pop >= 50000),
    1, 0), AsianPOB_MatGrandFather = ifelse((fbpl_mom <= 51800 & fbpl_mom >= 50000), 1, 0), AsianPOB_PatGrandFather = ifelse((fbpl_pop <=
    51800 & fbpl_pop >= 50000), 1, 0), AsianChild = ifelse((race >= 650 & race <= 652) & Hispanic == 0, 1, 0),
    Asian_Dad = ifelse((race_pop >= 650 & race_pop <= 652) & Hispanic_Dad == 0, 1, 0), Asian_Mom = ifelse((race_mom >=
        650 & race_mom <= 652) & Hispanic_Mom == 0, 1, 0))]

CPS[, `:=`(FourthGen_White = ifelse((NativeBorn == 1 & NativeBorn_Dad == 1 & NativeBorn_Mom == 1) & (NativeBorn_MatGrandMother ==
    1 & NativeBorn_PatGrandMother == 1 & NativeBorn_MatGrandFather == 1 & NativeBorn_PatGrandFather == 1) & (Hispanic_Dad ==
    0 & Hispanic_Mom == 0 & White_Dad == 1 & White_Mom == 1), 1, 0), FirstGen_Asian = ifelse(AsianPOB == 1 & (AsianPOB_Father ==
    1 & AsianPOB_Mother == 1) & (citizen != 3), 1, 0), SecondGen_Asian = ifelse(NativeBorn == 1 & (AsianPOB_Father ==
    1 | AsianPOB_Mother == 1) & (citizen != 3 | citizen != 2 | citizen != 1), 1, 0), ThirdGen_Asian = ifelse((NativeBorn ==
    1 & NativeBorn_Dad == 1 & NativeBorn_Mom == 1) & (AsianPOB_MatGrandMother == 1 | AsianPOB_PatGrandMother ==
    1 | AsianPOB_MatGrandFather == 1 | AsianPOB_PatGrandFather == 1), 1, 0), FourthGen_Asian = ifelse((NativeBorn ==
    1 & NativeBorn_Dad == 1 & NativeBorn_Mom == 1) & (NativeBorn_MatGrandMother == 1 & NativeBorn_PatGrandMother ==
    1 & NativeBorn_MatGrandFather == 1 & NativeBorn_PatGrandFather == 1) & (Asian_Dad == 1 | Asian_Mom == 1), 1,
    0))]

CPS[, `:=`(Type_Asian, case_when(FirstGen_Asian == 1 ~ "First Generation Asian", SecondGen_Asian == 1 ~ "Second Generation Asian",
    ThirdGen_Asian == 1 ~ "Third Generation Asian", FourthGen_Asian == 1 ~ "Fourth Generation+ Asian", FourthGen_White ==
        1 ~ "Fourth Generation+ White"))]

CPS[, `:=`(Asian_Obj, ifelse(FirstGen_Asian == 1 | SecondGen_Asian == 1 | ThirdGen_Asian == 1 | FourthGen_Asian ==
    1, 1, 0))]

CPS_mean_reg_merge_asian <- CPS[!is.na(hwtfinl), .(MeanAsian = weighted.mean(Asian, w = hwtfinl, na.rm = TRUE)),
    by = .(year, statefip)]

fwrite(CPS_mean_reg_merge_asian, file.path(datasets, "CPS_Objective_Asian_Percentage_bystate_DataTable.csv"))

CPS <- CPS[!is.na(bpl) | !is.na(fbpl) | !is.na(mbpl) | !is.na(fbpl_pop) | !is.na(fbpl_mom) | !is.na(mbpl_pop) |
    !is.na(mbpl_mom) | !is.na(mbpl) | !is.na(mbpl)]

CPS <- CPS[!is.na(bpl) | !is.na(fbpl) | !is.na(mbpl)]

CPS <- CPS[!is.na(hispan)]

CPS <- CPS[citizen < 9]

CPS[, `:=`(DadGradCollege = ifelse(educ99_pop >= 15, 1, 0), MomGradCollege = ifelse(educ99_mom >= 15, 1, 0))]

CPS_Asian <- CPS[FirstGen_Asian == 1 | SecondGen_Asian == 1 | ThirdGen_Asian == 1 | FourthGen_Asian == 1]

fwrite(CPS_Asian, file.path(datasets, "CPS_DataTable_Asians.csv"))

rm(CPS, CPS_Asian, CPS_mean_reg_merge_asian)
invisible(gc())
