################################################################################
# Program Name : advs.R
# Study        : <Study Name>
# Protocol     : <Protocol ID>
# Sponsor      : <Sponsor Name>
#
# Purpose      : Create ADaM Vital Signs Dataset (ADVS)
#
# Input        : SDTM VS, ADSL
# Output       : advs.sas7bdat
#
# Programmer   : <Your Name>
# Date Created : <DD-MMM-YYYY>
#
# Description  : Derives ADVS variables in accordance with SAP, ADaM spec,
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
library(labelled)

# ---  Load source datasets ---
vs   <- SDTM$vs
adsl <- read_sas("D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat")

#  Merge subject-level data
advs <- left_join(vs, adsl, by = c("STUDYID","USUBJID"))

# ---------- Derive ADT ----------------
advs <- advs %>%
  mutate(VSDTC = ifelse(trimws(VSDTC) %in% c("", "."), NA, VSDTC)) %>%
  derive_vars_dt(new_vars_prefix = "ADT", dtc = VSDTC) %>%
  rename(ADT = ADTDT)

# Step 3: Derive ADY using TR01SDT column
advs <- advs %>%
  derive_vars_dy(reference_date = TR01SDT, source_vars = exprs(ADT))


# --- Step 5: Derive analysis values ---
advs <- advs %>%
  mutate(
    AVAL    = VSSTRESN,
    AVALC   = VSORRES,
    AVISIT  = VISIT,
    AVISITN = VISITNUM
  )
# Step: Derive PARAM and PARAMCD
# Step: Derive PARAM and PARAMCD
advs <- advs %>%
  mutate(
    PARAM   = ifelse(VSTESTCD %in% c("SYSBP","TEMP","DIABP","RESP","PULSE"),
                     paste(VSPOS, VSTEST, "(", VSORRESU, ")"),
                     paste(VSTEST, "(", VSORRESU, ")")),
    PARAMCD = VSTESTCD ,
    AVIST = VISIT)
    
    # Derive AVISIT from VISIT or VISITNUM
advs <- advs %>%
  mutate(
    AVISIT = case_when(
      VISITNUM == 1 ~ "Day 1",
      VISITNUM == 2 ~ "Day 2",
      VISITNUM == 3 ~ "Day 3",
      TRUE ~ VISIT   
    )
  )

   colnames(advs)
# -------------- Flag baseline records ---------------
advs <- advs %>%
  group_by(USUBJID, PARAMCD) %>%
  arrange(AVISITN, VSTPTNUM) %>%
  mutate(ABLFL = ifelse(row_number() == 1 & AVISIT == "Day 1" & VSTPT == "PREDOSE", "Y", "")) %>%
  ungroup()

# ---------------Derive baseline value using your function ------------------
advs <- derive_var_base(
  dataset    = advs,
  by_vars    = exprs(USUBJID, PARAMCD),
  source_var = AVAL,
  new_var    = BASE,
  filter     = ABLFL == "Y"
)

# Step 3: Derive change and percent change
advs <- derive_var_chg(advs)
  
advs <- derive_var_pchg(advs)
  
# ---  Derivation type and analysis flag ---
advs <- advs %>%
  mutate(
    DTYPE   = case_when(
      duplicated(USUBJID, PARAMCD, AVISITN) ~ "Average",
      VSPOS %in% c("SUPINE","STANDING") & VSTESTCD %in% c("DIABP","SYSBP","PULSE") ~ "SUPINE - STANDING",
      TRUE ~ ""
    ),
    ANL01FL = ifelse(DTYPE != "" | duplicated(USUBJID, PARAMCD, AVISITN), "Y", ""),
    ANL01FN = ifelse(ANL01FL == "Y", 1, 0)
  ) %>%
  arrange(USUBJID, PARAMCD, AVISITN, VSTPTNUM) %>%
  mutate(ASEQ = row_number())
  
  colnames(adsl)
  
  # Select the variables
  
  advs <- advs %>%
  select(
    STUDYID, USUBJID, SUBJID, SITEID,
    TRT01A, TRT01AN, TRT01P, TRT01PN,
    TR01SDT, TR01STM, TR01SDTM,
    TR01EDT, TR01ETM, TR01EDTM,
    AGE, AGEU, SEX, SEXN, RACE, RACEN, ETHNIC, ETHNICN,
    SAFFL, SAFFN,
    PARAMCD, PARAM,
    VISITNUM, VISIT, AVISITN, AVISIT,
    AVAL, AVALC,
    ABLFL,  BASE, CHG, PCHG,
    ADT, ADY,
    VSTPT, VSTPTNUM, VSPOS,
    VSTESTCD, VSTEST, VSORRES, VSORRESU, VSSTRESU, VSSEQ,
    ANL01FL, ANL01FN, DTYPE, ASEQ
  )

  ########## Apply Variable Labels ##########
  # Apply ADaM specification variable labels to ADSL dataset
  
  spec <- read_excel(
    "D:\\Tables in R\\N-project\\ADaM\\DNS-3379-103_ADAM_Mapping_Specs.xls",
    sheet = "ADVS"
  )
  
  names(spec)
  
  for(i in seq_len(nrow(spec))) {
    
    var <- spec$VariableName[i]
    lbl <- spec$`VariableLabel`[i]
    
    if(var %in% names(advs)) {
      var_label(advs[[var]]) <- lbl
    }
  }
  # --- Step 8: Save output ---
  
write_sas(advs,"D:\\Tables in R\\N-project\\ADaM\\outptut\\advs.sas7bdat")

colnames(advs)
unique(advs$ABLFL)
unique(advs$CHG)
