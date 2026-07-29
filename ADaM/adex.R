################################################################################
# Program Name : adex.R
# Study        : <Neurology Brain Study>
# Protocol     : <044-5468>
# Sponsor      : <GVR Bioscience Private Limited>
#
# Purpose      : Create the ADaM Exposure Dataset (ADEX)
#
# Input        : SDTM EX and ADSL
# Output       : adex.sas7bdat
#
# Programmer   : <Veerababu>
# Date Created : <26-Jul-2026>
#
# Description  : Derives exposure analysis variables in accordance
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
ex   <- SDTM$ex
adsl <- read_sas("D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat")

# Build ADEX dataset
adex <- ex %>%
  derive_vars_dt(new_vars_prefix = "AST", dtc = EXSTDTC) %>%
  derive_vars_dt(new_vars_prefix = "AEN", dtc = EXENDTC) %>%
  left_join(adsl, by = c("STUDYID","USUBJID")) %>%
  derive_vars_dy(reference_date = TR01SDT, source_vars = exprs(ASTDT, AENDT)) %>%
  mutate(
    AVAL  = EXDOSE,
    AVALC = as.character(EXDOSE)
  )

# Select and order variables per specification
adex <- adex %>%
  select(
    STUDYID, USUBJID, SUBJID, SITEID,
    TRT01A, TRT01AN, TRT01P, TRT01PN,
    AGE, AGEU, SEX, SEXN, RACE, RACEN, ETHNIC, ETHNICN,
    SAFFL, SAFFN,
    TR01SDT, TR01STM, TR01SDTM, TR01EDT, TR01ETM, TR01EDTM,
    EXDOSE, EXDOSU, EXDOSFRM, EXDOSFRQ, EXROUTE,
    AVAL, AVALC, EXTRT, EXSEQ,
    EXSTDTC, EXENDTC,
    ASTDT, AENDT, ASTDY, AENDY
  )

########## Apply Variable Labels ##########
# Apply ADaM specification variable labels to ADSL dataset

spec <- read_excel(
  "D:\\Tables in R\\N-project\\ADaM\\DNS-3379-103_ADAM_Mapping_Specs.xls",
  sheet = "ADEX"
)

names(spec)

for(i in seq_len(nrow(spec))) {
  
  var <- spec$VariableName[i]
  lbl <- spec$`VariableLabel`[i]
  
  if(var %in% names(adex)) {
    var_label(adex[[var]]) <- lbl
  }
}


# Save ADEX dataset
write_sas(adex, "D:\\Tables in R\\N-project\\ADaM\\outptut\\adex.sas7bdat")

write_sas(adex, "D:\\Tables in R\\N-project\\ADaM\\outptut\\adex.xpt")

colnames(adex)
