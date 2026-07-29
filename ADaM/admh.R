################################################################################
# Program Name : admh.R
# Study        : <Neurology Brain Study>
# Protocol     : <044-5468>
# Sponsor      : <GVR Bioscience Private Limited>
#
# Purpose      : Create the ADaM Medical History Dataset (ADMH)
#
# Input        : SDTM MH and ADSL
# Output       : admh.sas7bdat
#
# Programmer   : <Veerababu>
# Date Created : <26-Jul-2026>
#
# Description  : Derives medical history analysis variables in accordance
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

# Load source datasets
mh   <- SDTM$mh
adsl <- read_sas("D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat")

# Build ADMH dataset
admh <- mh %>%
  derive_vars_dt(new_vars_prefix = "AST", dtc = MHSTDTC) %>%
  derive_vars_dt(new_vars_prefix = "AEN", dtc = MHENDTC) %>%
  left_join(adsl, by = c("STUDYID","USUBJID")) %>%
  derive_vars_dy(reference_date = TR01SDT, source_vars = exprs(ASTDT, AENDT))

# Select and order variables per specification
admh <- admh %>%
  select(
    STUDYID, USUBJID, SUBJID, SITEID,
    TRT01A, TRT01AN, TRT01P, TRT01PN,
    AGE, AGEU, SEX, SEXN, RACE, RACEN, ETHNIC, ETHNICN,
    SAFFL, SAFFN,
    TR01SDT, TR01STM, TR01SDTM, TR01EDT, TR01ETM, TR01EDTM,
    ARFSTDT, ARFSTTM, ARFSTDTM, ARFENDT, ARFENTM, ARFENDTM,
    MHSEQ, MHSPID, MHTERM, MHMODIFY,
    MHLLT, MHLLTCD, MHDECOD, MHPTCD,
    MHHLT, MHHLTCD, MHHLGT, MHHLGTCD,
    MHBODSYS, MHBDSYCD, MHSOC, MHSOCCD,
    MHDTC, MHSTDTC, MHENDTC,
    MHDY, MHSTDY, MHENDY, MHENRF,
    ASTDT, AENDT, ASTDY, AENDY
  )

########## Apply Variable Labels ##########
# Apply ADaM specification variable labels to ADSL dataset

spec <- read_excel(
  "D:\\Tables in R\\N-project\\ADaM\\DNS-3379-103_ADAM_Mapping_Specs.xls",
  sheet = "ADMH"
)

names(spec)

for(i in seq_len(nrow(spec))) {
  
  var <- spec$VariableName[i]
  lbl <- spec$`VariableLabel`[i]
  
  if(var %in% names(admh)) {
    var_label(admh[[var]]) <- lbl
  }
}

# Save ADMH dataset
write_sas(admh, "D:\\Tables in R\\N-project\\ADaM\\outptut\\admh.sas7bdat")

write_xpt(admh, "D:\\Tables in R\\N-project\\ADaM\admh.Xpt")
