################################################################################
# Program Name : adcm.R
# Study        : <Neurology Brain Study>
# Protocol     : <044-5468>
# Sponsor      : <GVR Bioscience Private Limited>
#
# Purpose      : Create the ADaM Concomitant Medications Dataset (ADCM)
#
# Input        : SDTM CM, SUPPCM, and ADSL
# Output       : adcm.sas7bdat
#
# Programmer   : <Veerababu>
# Date Created : <25\07\26>
#
# Description  : Derives concomitant medication analysis variables in accordance
#                with the Statistical Analysis Plan (SAP), ADaM specifications,
#                and CDISC ADaM standards.
#
# R Packages   : admiral, dplyr, tidyr, stringr, lubridate, haven
################################################################################
library(haven)
library(admiral)
library(dplyr)
library(tidyr)
library(lubridate)

# Load SDTM domains and ADSL
cm     <- SDTM$cm
suppcm <- SDTM$suppcm
adsl   <- read_sas("D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat")

# Prepare SUPPCM: convert IDVARVAL to numeric CMSEQ and pivot ATC qualifiers
adcm_supp <- suppcm %>%
  filter(QNAM %in% c("ATCTEXT1","ATCTEXT2","ATCTEXT3","ATCTEXT4"),
         IDVAR == "CMSEQ") %>%
  mutate(CMSEQ = as.numeric(IDVARVAL)) %>%
  pivot_wider(
    id_cols = c(STUDYID, USUBJID, CMSEQ),
    names_from = QNAM,
    values_from = QVAL
  )

# Build ADCM: CM + ADSL + SUPPCM
adcm <- cm %>%
  derive_vars_dt(new_vars_prefix = "AST", dtc = CMSTDTC) %>%   # ASTDT
  derive_vars_dt(new_vars_prefix = "AEN", dtc = CMENDTC) %>%   # AENDT
  left_join(adsl, by = c("STUDYID","USUBJID")) %>%
  left_join(adcm_supp, by = c("STUDYID","USUBJID","CMSEQ")) %>%
  derive_vars_dy(
    reference_date = TR01SDT,
    source_vars = exprs(ASTDT, AENDT)
  )
# ASTDY, AENDY

# Select and order variables per ADaM specification
adcm <- adcm %>%
  select(
    STUDYID, USUBJID, CMSEQ,
    TRT01P, TRT01PN, TRT01A, TRT01AN,
    AGE, AGEU, SEX, SEXN, RACE, RACEN, ETHNIC, ETHNICN,
    SAFFL, SAFFN,
    TR01SDT, TR01STM, TR01SDTM, TR01EDT, TR01ETM, TR01EDTM,
    ARFSTDT, ARFSTTM, ARFSTDTM, ARFENDT, ARFENTM, ARFENDTM,
    ASTDT, ASTDY, AENDT, AENDY,
    CMTRT, CMDECOD, CMROUTE, CMINDC,
    CMDOSE,  CMDOSU, CMDOSFRQ,
    ATCTEXT1, ATCTEXT2, ATCTEXT3, ATCTEXT4
  )

########## Apply Variable Labels ##########
# Apply ADaM specification variable labels to ADSL dataset

spec <- read_excel(
  "D:\\Tables in R\\N-project\\ADaM\\DNS-3379-103_ADAM_Mapping_Specs.xls",
  sheet = "ADCM"
)

names(spec)

for(i in seq_len(nrow(spec))) {
  
  var <- spec$VariableName[i]
  lbl <- spec$`VariableLabel`[i]
  
  if(var %in% names(adcm)) {
    var_label(adcm[[var]]) <- lbl
  }
}

# Save ADCM as permanent SAS dataset
write_sas(adcm, "D:\\Tables in R\\N-project\\ADaM\\outptut\\adcm.sas7bdat")

write_xpt(adcm,"D:\\Tables in R\\N-project\\ADaM\\Xpt\\adcm.xpt")

colnames(cm)
colnames(adsl)
