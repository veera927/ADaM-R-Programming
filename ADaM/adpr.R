################################################################################
# Program Name : adpr.R
# Study        : <Neurology Brain Study>
# Protocol     : <044-5468>
# Sponsor      : <GVR Bioscience Private Limited>
#
# Purpose      : Create the ADaM Procedures Dataset (ADPR)
#
# Input        : SDTM PR and ADSL
# Output       : adpr.sas7bdat
#
# Programmer   : <Veerababu>
# Date Created : <26-Jul-2026>
#
# Description  : Derives procedure analysis variables in accordance
#                with the Statistical Analysis Plan (SAP), ADaM specifications,
#                and CDISC ADaM standards.
#
# R Packages   : admiral, dplyr, tidyr, lubridate, haven
################################################################################

library(haven)
library(admiral)
library(dplyr)
library(tidyr)
library(lubridate)
library(readxl)

# Load source datasets
pr   <- SDTM$pr
adsl <- read_sas("D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat")

# Clean PRSTDTC locally for ADPR
pr <- pr %>%
  mutate(PRSTDTC = ifelse(trimws(PRSTDTC) %in% c("", "."), NA, PRSTDTC))

# Build ADPR
adpr <- pr %>%
  mutate(PRSTDTC = ifelse(trimws(PRSTDTC) %in% c("", "."), NA, PRSTDTC)) %>%
  derive_vars_dt(new_vars_prefix = "ADT", dtc = PRSTDTC) %>%
  left_join(adsl, by = c("STUDYID","USUBJID")) %>%
  derive_vars_dy(reference_date = TR01SDT, source_vars = exprs(ADTDT)) %>%
  mutate(
    AVAL  = PRDOSE,
    AVALC = as.character(PRDOSE)
  ) %>% rename(ADT = ADTDT,
               ADY = ADTDY)

# Select and order variables per specification
adpr <- adpr %>%
  select(
    STUDYID, USUBJID, SUBJID, SITEID,
    TRT01A, TRT01AN, TRT01P, TRT01PN,
    AGE, AGEU, SEX, SEXN, RACE, RACEN, ETHNIC, ETHNICN,
    SAFFL, SAFFN,
    TR01SDT, TR01STM, TR01SDTM, TR01EDT, TR01ETM, TR01EDTM,
    PRSEQ, PRTRT, PRCAT, PRPRESP, PROCCUR,
    PRDOSE, PRDOSU,
    VISITNUM, VISIT,
    PRSTDTC, PRSTDY,
    ADT, ADY,
    AVAL, AVALC
  )

########## Apply Variable Labels ##########
# Apply ADaM specification variable labels to ADSL dataset

spec <- read_excel(
  "D:\\Tables in R\\N-project\\ADaM\\DNS-3379-103_ADAM_Mapping_Specs.xls",
  sheet = "ADPR"
)

names(spec)

for(i in seq_len(nrow(spec))) {
  
  var <- spec$VariableName[i]
  lbl <- spec$`VariableLabel`[i]
  
  if(var %in% names(adpr)) {
    var_label(adpr[[var]]) <- lbl
  }
}


# Save ADPR dataset
write_sas(adpr, "D:\\Tables in R\\N-project\\ADaM\\outptut\\adpr.sas7bdat")

write_sas(adpr,"D:\\Tables in R\\N-project\\ADaM\\outptut\\adpr.xpt")

colnames(adsl)
colnames(adpr)
unique(pr$PRSTDTC)