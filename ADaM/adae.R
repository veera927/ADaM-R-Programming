################################################################################
# Program Name : adae.R
# Study        : <Neurology Brain Study>
# Protocol     : <044-5468>
# Sponsor      : <GVR Bioscience Private Limited>
#
# Purpose      : Create the ADaM Adverse Events Dataset (ADAE)
#
# Input        : SDTM AE and ADSL
# Output       : adae.sas7bdat
#
# Programmer   : <Veerababu>
# Date Created : <26-Jul-2026>
#
# Description  : Derives adverse event analysis variables in accordance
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
ae   <- SDTM$ae
adsl <- read_sas("D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat")

# Build ADAE dataset
adae <- ae %>%
  derive_vars_dt(new_vars_prefix = "AST", dtc = AESTDTC) %>%
  derive_vars_dtm(new_vars_prefix = "AST", dtc = AESTDTC) %>%
  derive_vars_dt(new_vars_prefix = "AEN", dtc = AEENDTC) %>%
  derive_vars_dtm(new_vars_prefix = "AEN", dtc = AEENDTC) %>%
  left_join(adsl, by = c("STUDYID","USUBJID")) %>%
  derive_vars_dy(reference_date = TR01SDT, source_vars = exprs(ASTDT, AENDT)) %>%
  derive_vars_duration(
    new_var    = ADURN,
    start_date = ASTDT,
    end_date   = AENDT,
    add_one    = TRUE,
    out_unit   = "DAYS"
  ) %>%
  mutate(
    ASEV = case_when(
      AESEV == "MILD" ~ "Mild",
      AESEV == "MODERATE" ~ "Moderate",
      AESEV == "SEVERE" ~ "Severe",
      TRUE ~ NA_character_
    ),
    AREL = case_when(
      AEREL == "NOT RELATED" ~ "Unrelated",
      !is.na(AEREL) ~ "Related",
      TRUE ~ NA_character_
    )
  ) %>%
  derive_var_trtemfl(start_date = ASTDT, trt_start_date = TR01SDT)

# Select and order variables per specification
adae <- adae %>%
  select(
    STUDYID, USUBJID, SUBJID, SITEID, AESEQ,
    TRT01P, TRT01PN, TRT01A, TRT01AN,
    AGE, AGEU, SEX, SEXN, RACE, RACEN, ETHNIC, ETHNICN,
    SAFFL, SAFFN,
    TR01SDT, TR01STM, TR01SDTM, TR01EDT, TR01ETM, TR01EDTM,
    ARFSTDT, ARFSTTM, ARFSTDTM, ARFENDT, ARFENTM, ARFENDTM,
    AESTDTC, ASTDT, ASTTM, ASTDTM, ASTDY, AESTDY, ASTTMF,
    AEENDTC, AENDT, AENTM, AENDTM, AENDY, AEENDY, AENTMF,
    ADURN,
    AETERM, AEDECOD, AEBODSYS, AELLT, AELLTCD, AEPTCD,
    AEHLT, AEHLTCD, AEHLGT, AEHLGTCD, AESOC,
    AESER, AESEV, ASEV, AEREL, AREL,
    AEACN, AEACNOTH, AEOUT,
    TRTEMFL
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

# Save ADAE dataset
write_sas(adae,"D:\\Tables in R\\N-project\\ADaM\\outptut\\adae.sas7bdat")
write_xpt(admh, "D:\\Tables in R\\N-project\\ADaM\adae.Xpt")
