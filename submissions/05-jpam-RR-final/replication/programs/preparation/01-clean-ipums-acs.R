# Prepare Asian ancestry records for the ACS migration analysis.
# Input: IPUMS USA ACS CSV with attached parent characteristics (see README).
suppressPackageStartupMessages({library(data.table); library(dplyr)})
if (!exists("datasets")) datasets <- file.path(Sys.getenv("ASIAN_IDENTITY_ROOT", getwd()), "data", "datasets")
dir.create(datasets, recursive = TRUE, showWarnings = FALSE)
if (!exists("ACS_raw_path")) ACS_raw_path <- file.path(Sys.getenv("ASIAN_IDENTITY_ROOT", getwd()), "data", "raw", "usa_00046.csv")
if (!file.exists(ACS_raw_path)) stop("Missing IPUMS USA ACS CSV: ", ACS_raw_path)
ACS <- fread(ACS_raw_path)
names(ACS) <- tolower(names(ACS))

ACS[, `:=`(Hispanic = ifelse(hispan >= 1 & hispan < 9 & race == 1, 1, 0))]

ACS[, `:=`(Asian = ifelse(Hispanic != 1 & (race == 4 | race == 5 | race == 6), 1, 0))]

ACS[, `:=`(Hispanic_Dad = ifelse(hispan_pop >= 1 & hispan_pop < 9 & race_pop == 1, 1, 0), Hispanic_Mom = ifelse(hispan_mom >=
    1 & hispan_mom < 9 & race_mom == 1, 1, 0))]

ACS[, `:=`(NativeBorn = ifelse((bpld <= 9900 & bpld != 11000), 1, 0))]

ACS[, `:=`(NativeBorn_Dad = ifelse((bpld_pop <= 9900 & bpld_pop != 11000), 1, 0))]

ACS[, `:=`(NativeBorn_Mom = ifelse((bpld_mom <= 9900 & bpld_mom != 11000), 1, 0))]

ACS[, `:=`(AsianPOB = ifelse((bpld <= 51910 & bpld >= 50000), 1, 0), AsianPOB_Father = ifelse((bpld_pop <= 51910 &
    bpld_pop >= 50000), 1, 0), AsianPOB_Mother = ifelse((bpld_mom <= 51910 & bpld_mom >= 50000), 1, 0), AsianChild = ifelse((race >=
    4 & race <= 6) & Hispanic == 0, 1, 0), Asian_Dad = ifelse((race_pop >= 4 & race_pop <= 6) & Hispanic_Dad ==
    0, 1, 0), Asian_Mom = ifelse((race_mom >= 4 & race_mom <= 6) & Hispanic_Mom == 0, 1, 0))]

ACS[, `:=`(FirstGen_Asian = ifelse(AsianPOB == 1 & (AsianPOB_Father == 1 & AsianPOB_Mother == 1) & (citizen !=
    1), 1, 0), SecondGen_Asian = ifelse(NativeBorn == 1 & (AsianPOB_Father == 1 | AsianPOB_Mother == 1) & (citizen !=
    1), 1, 0))]

ACS[, `:=`(Type_Asian, case_when(FirstGen_Asian == 1 ~ "First Generation Asian", SecondGen_Asian == 1 ~ "Second Generation Asian"))]

ACS[, `:=`(Asian_Obj, ifelse(FirstGen_Asian == 1 | SecondGen_Asian == 1, 1, 0))]

ACS[, `:=`(bpl_mover, ifelse(NativeBorn == 1 & statefip != bpl, 1, 0))]

ACS[, `:=`(to_state_mover, ifelse(migrate1d >= 30 & migrate1d <= 40, 1, 0))]

ACS <- ACS[!is.na(bpld) | !is.na(bpld_pop) | !is.na(bpld_mom)]

ACS <- ACS[!is.na(hispan)]

ACS[, `:=`(DadGradCollege = ifelse(educd_pop >= 100 & educd_pop <= 113, 1, 0), MomGradCollege = ifelse(educd_mom >=
    100 & educd_mom <= 113, 1, 0))]

ACS_asians <- ACS[(FirstGen_Asian == 1 | SecondGen_Asian == 1) & Hispanic == 0 & age < 18]

ACS_asians <- filter(ACS_asians, Type_Asian != "")

fwrite(ACS_asians, file.path(datasets, "ACS_DataTable_asians.csv"))

rm(ACS, ACS_asians)
invisible(gc())
