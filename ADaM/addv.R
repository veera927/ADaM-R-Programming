################################################################################
# Program Name : addv.R
# Study        : <Neurology Brain Study>
# Protocol     : <044-5469>
# Sponsor      : <GVR Bioscience Private Limited>
#
# Purpose      : Create the ADaM Protocol Deviations Dataset (ADDV)
#
# Input        : SDTM DV, SUPPDV, and ADSL
# Output       : addv.sas7bdat
#
# Programmer   : <Veerababu>
# Date Created : <26-Jul-2026>
#
# Description  : Derives protocol deviation analysis variables in accordance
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

dv     <- SDTM$dv
suppdv <- SDTM$suppdv
adsl   <- read_sas("D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat")

addv_supp <- suppdv %>%
  mutate(DVSEQ = as.numeric(IDVARVAL)) %>%
  pivot_wider(
    id_cols = c(STUDYID, USUBJID, DVSEQ),
    names_from = QNAM,
    values_from = QVAL
  )

addv <- dv %>%
  derive_vars_dt(new_vars_prefix = "DVST", dtc = DVSTDTC) %>%
  left_join(adsl, by = c("STUDYID","USUBJID")) %>%
  left_join(addv_supp, by = c("STUDYID","USUBJID","DVSEQ")) %>%
  mutate(
    ADVSTDY = DVSTDY,
    DVDEREPT = ymd(DVDEREPT)
      )
colnames(addv)
colnames(addv_supp)

addv <- addv %>%
  select(
    STUDYID, USUBJID, SUBJID, SITEID, DVSEQ,
    TRT01P, TRT01PN, TRT01A, TRT01AN,
    AGE, AGEU, SEX, SEXN, RACE, RACEN, ETHNIC, ETHNICN,
    SAFFL, SAFFN,
    TR01SDT, TR01STM, TR01SDTM, TR01EDT, TR01ETM, TR01EDTM,
    DVTERM, DVCAT, DVSCAT,
    DVSTDT, ADVSTDY, DVDEREPT
    )

########## Apply Variable Labels ##########
# Apply ADaM specification variable labels to ADSL dataset

spec <- read_excel(
  "D:\\Tables in R\\N-project\\ADaM\\DNS-3379-103_ADAM_Mapping_Specs.xls",
  sheet = "ADDV"
)

names(spec)

for(i in seq_len(nrow(spec))) {
  
  var <- spec$VariableName[i]
  lbl <- spec$`VariableLabel`[i]
  
  if(var %in% names(addv)) {
    var_label(addv[[var]]) <- lbl
  }
  

write_sas(addv, "D:\\Tables in R\\N-project\\ADaM\\outptut\\addv.sas7bdat")
write_xpt(addv, "D:\\Tables in R\\N-project\\ADaM\\outptut\\addv.xpt)
