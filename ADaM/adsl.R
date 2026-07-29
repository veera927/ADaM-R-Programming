
################################################################################
# Program Name : adsl.R
# Study        : <Nurology Brain Study>
# Protocol     : <044-5467>
# Sponsor      : <GVR Bioscience private Limited>
#
# Purpose      : Create the ADaM Subject-Level Analysis Dataset (ADSL)
#
# Input        : SDTM DM and supporting SDTM domains
# Output       : adsl.xpt
#
# Programmer   : <Veerababu>
# Date Created : <13\07\26>
#
# Description  : Derives subject-level analysis variables in accordance with
#                the Statistical Analysis Plan (SAP), ADaM specifications,
#                and CDISC ADaM standards.
#
# R Packages   : admiral, dplyr, tidyr, stringr, lubridate, haven
#
# Modification History:
# ------------------------------------------------------------------------------
# Date         Programmer          Description
# ------------------------------------------------------------------------------
# <DD-MMM-YYYY> <NAME>             Initial version
################################################################################
library(haven)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)
library(admiral)
library(readxl)
library(labelled)
library(arsenal)

# Import SAS ADSL dataset for comparison

sas_adsl<-ADaM$adsl

# Retrieve the DM domain from the source data object 
dm <- SDTM$dm
SUPPDM <- SDTM$suppdm

## Convert SUPPDM supplemental qualifiers into horizontal variables
# Merge SUPPDM-derived variables with DM using USUBJID

supp_dm <- SUPPDM %>% select(USUBJID,QNAM,QVAL) %>%
                  pivot_wider(
                  names_from  = QNAM,
                  values_from = QVAL
                  ) 
                  
mrg <- dm %>% left_join(
               supp_dm, by="USUBJID"
)

unique(dm$ARM)


## Derive numeric treatment arm based on the planned treatment assignment
dm1 <- mrg %>% mutate(ARMN = case_when(
                              ARM == "Not Assigned"                 ~ 0,
                              ARM == "3 mg Cohort 1 Single Dose"    ~ 1,
                              ARM ==  "7.5 mg Cohort 2 Single Dose" ~ 2,
                              ARM ==  "Screen Failure"              ~ 3,
                              ARM ==  "15 mg Cohort 3 Single Dose"  ~ 4,
                              ARM ==   "5 mg Cohort 4 Single Dose"  ~ 5,
                              ARM ==   "Not Treated"                ~ 6,
                              TRUE                                  ~NA_real_),
                              TRT01P  = ARM,
                              TRT01PN = ARMN,
                              TRT01A  = ACTARM,
                              TRT01AN = ARMN ) 
##===============================================================================
# Timing Variables
#===============================================================================
#------------------------------------------------------------------------------
# Derive Treatment Period 01 Start Date, Time and Datetime Variables
#------------------------------------------------------------------------------                              

dm2 <- dm1 %>% mutate(
              TR01SDT = convert_dtc_to_dt(RFXSTDTC),
              TR01STM = as.integer(
                        as.difftime(
                        substr(RFXSTDTC, 12,19),
                        format = "%H:%M:%S",
                        units  = "secs")),
              TR01SDTM =  convert_dtc_to_dtm(RFXSTDTC),
              TR01SDTM =  format(TR01SDTM,"%Y:%m:%dT%H:%M:%S"),
              
              TR01EDT  =  convert_dtc_to_dt(RFXENDTC),
              TR01ETM  =  as.integer(
                          as.difftime(
                          substr(RFXENDTC, 12,19),  
                          format = "%H:%M:%S",
                          units  = "secs")),
              TR01EDTM =  convert_dtc_to_dt(RFXENDTC),
              TR01EDTM =  format(TR01EDTM,"%Y:%m:%dT%H:%M:%S"),
              
              ARFSTDT =   convert_dtc_to_dt(RFSTDTC),
              ARFSTTM =   as.integer(
                          as.difftime(
                          substr(RFSTDTC,12,19),
                          format = "%H:%M:%S",
                          units  = "secs")),
              ARFSTDTM = convert_dtc_to_dtm(RFSTDTC),
              ARFSTDTM = format(ARFSTDTM, "%Y-%m-%dT%H:%M:%S"),
              
              ARFENDT  = convert_dtc_to_dt(RFENDTC),
              ARFENTM  =  as.integer(
                as.difftime(
                  substr(RFENDTC,12,19),
                  format = "%H:%M:%S",
                  units  = "secs")),
              ARFENDTM = convert_dtc_to_dtm(RFENDTC),
              ARFENDTM = format(ARFENDTM, "%Y-%m-%dT%H:%M:%S"),
              BRTHDT   = convert_dtc_to_dt(BRTHDTC),
              CONSDT   = convert_dtc_to_dt(RFICDTC)
              )
              
 # AGEGR1 is derived from AGE using predefined age categories
 # Subjects with AGE between 25 and 59 are assigned to "25-59"
 # Subjects with AGE between 60 and 80 are assigned to "60-80"
              
dm3 <- dm2 %>% mutate(AGEGR1 = case_when(
                      AGE >=25 & AGE <=59 ~ "25-59",
                      AGE >=60 & AGE <=80 ~ "60-80" ,
                      TRUE              ~NA_character_),
                      AGEGR1N = if_else(AGEGR1 == "25-59", 1L,2L ))

# Derive RACEN numeric race code based on RACE categories

dm4 <- dm3 %>% mutate(RACE = case_when(
                      RACE == "MULTIPLE" ~"OTHER",
                      TRUE ~RACE),
                      RACEN = case_when(
                      RACE == "AMERICAN INDIAN OR ALASKA NATIVE"         ~1,
                      RACE =="ASIAN"                                     ~2,
                      RACE =="BLACK OR AFRICAN AMERICAN"                 ~3,
                      RACE =="NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER" ~4,
                      RACE =="White"                                      ~5,
                      RACE =="Black or African American"                                     ~6,
                      TRUE  ~NA_real_))

# Derive ETHNICN numeric ethnicity code based on ETHNIC category

dm5 <- dm4 %>% mutate(ETHNICN = case_when(
                     ETHNIC == "Hispanic or Latino"     ~ 1, 
                     ETHNIC ==  "Not Hispanic or Latino" ~2,
                     TRUE    ~NA_real_)    
)

unique(dm1$ETHNIC)
unique(dm1$RACE)

# Derive non-enrollment reason and other reason details

dm6 <- dm5 %>% mutate(
             REASNOT  = NOTENR,
             OTHREASN = OTHER ,
             
)

# Derive DOSEDFL and DOSEDFN based on dosing status

dm7 <- dm6 %>%
  mutate(
    DOSEDFL = if_else(
      !is.na(RFXSTDTC) & trimws(RFXSTDTC) != "",
      "Y",
      "N"),
    DOSEDFN = if_else(DOSEDFL=="Y", 1L,2L)
  )


# Derive population analysis flags

dm8 <- dm7 %>% mutate(SAFFL = if_else(!is.na(RFSTDTC) &trimws(RFSTDTC) != "",
                                      "Y","N"),
                      SAFFN = if_else(SAFFL == "Y", 1L,2L),
                      
                      SCRNFL = case_when(
                      ARM    == "Screen Failure"  ~ "Y" ,
                      TRUE      ~"N"),
                      SCRNFLN = if_else(SCRNFL == "Y", 1L,2L) ,
                      
                      SEXN  = if_else(SEX=="M" , 1L,2L),
                      ASEX = case_when(
                      SEX == "M"  ~ "Male",
                      SEX == "F"  ~ "Female",
                      TRUE    ~NA_character_
                      ),
                      DTHDT = convert_dtc_to_dt(DTHDTC)) 

# Keep required variables for subsequent derivations

dm_final <- dm8 %>% select(
STUDYID,USUBJID,SUBJID,SITEID,ARM,ARMN,TRT01P,TRT01PN,TRT01A,TRT01AN,TR01SDT,
TR01STM,TR01SDTM,TR01EDT,TR01ETM,TR01EDTM,ARFSTDT,ARFSTTM,ARFSTDTM,ARFENDT,ARFENTM,
ARFENDTM,BRTHDT,CONSDT,AGE,AGEU,AGEGR1,AGEGR1N,SEX,SEXN,ASEX,RACE,RACEN,ETHNIC,
ETHNICN,REASNOT,OTHREASN,DOSEDFN,DOSEDFL,SAFFN,SAFFL,DTHDT,SCRNFL,SCRNFLN)

# Retrieve the DS domain from the source data object

ds1 <- SDTM$ds

## Derive disposition dates, status, and flags

ds2 <- ds1 %>%
  mutate(
    COMPDT = case_when(
      DSDECOD == "COMPLETED" ~ convert_dtc_to_dt(DSSTDTC),
      TRUE                   ~ as.Date(NA)
    ),
    
    DISCDT = case_when(
      !DSDECOD %in% c(
        "INFORMED CONSENT OBTAINED",
        "RANDOMIZED",
        "ENROLLED",
        "COMPLETED"
      ) ~ convert_dtc_to_dt(DSSTDTC),
      TRUE ~ as.Date(NA)
    ),
    COMPLFL = case_when(
             DSDECOD == "COMPLETED"  ~ "Y",
             TRUE      ~ "N"
    ),
    COMPLFN = case_when(DSDECOD == "COMPLETED" ~1,
                        TRUE    ~ 2
                        
     ),
    DTHFL = case_when(
            DSDECOD == "DEATH"  ~"Y",
            TRUE                ~"N"
    ),
    
    DTHFN = if_else(DTHFL == "Y", 1L,2L),
    SUBJSTAT = case_when(
      DSDECOD == "COMPLETED" & !is.na(DSSTDTC) & DSSTDTC != "" ~ "COMPLETED",
      TRUE ~ "DISCONTINUED"
    ),
    
    DCREASCD = case_when(
      !DSDECOD %in% c(
        "INFORMED CONSENT OBTAINED",
        "RANDOMIZED",
        "ENROLLED",
        "COMPLETED"
      ) & !is.na(DSSTDTC) & DSSTDTC != "" ~ DSTERM,
      TRUE ~ NA_character_
    ) ,
    
    WTHDFL = if_else(
      !is.na(DCREASCD) & DCREASCD != "",
      "Y",
      "N"
    ),
    
    WTHDFN = if_else(WTHDFL == "Y", 1L,2L),    
    
  ) %>% select(USUBJID,DSTERM,DSDECOD,COMPDT,DISCDT,COMPLFL,COMPLFN, 
               DTHFL,DTHFN,SUBJSTAT,DCREASCD,WTHDFL,WTHDFN 
)

ds2 <- ds2 %>%
  arrange(USUBJID) %>%
  distinct(USUBJID, .keep_all = TRUE)

## Merge DM subject-level information with DS disposition data

adsl_dm_ds <- dm_final %>% left_join(ds2, by="USUBJID")


vs <- SDTM$vs

vs_bl <- vs %>% filter(VSBLFL == "Y" , 
                       VSTESTCD %in% c("HEIGHT","WEIGHT","BMI")) %>%
                       select(USUBJID,VSTESTCD,VSSTRESN) %>%
                       pivot_wider(
                         names_from =  VSTESTCD,
                         values_from = VSSTRESN
                       ) %>%
                      rename(
                        WEIGHTBL = WEIGHT,
                        HEIGHTBL = HEIGHT,
                        BMIBL     = BMI)

#sort 
vs_bl <- vs_bl %>% 
  arrange(USUBJID) %>%
  distinct()


########## Merge Baseline VS Data ##########
# Merge baseline vital signs data with ADSL dataset by USUBJID

adsl_dm_ds_vs <- adsl_dm_ds %>%
  left_join(vs_bl, by = "USUBJID")

adsl_dm_ds_vs <-adsl_dm_ds  %>% left_join(vs_bl, by = "USUBJID")

######### Final ADSL Dataset ##########

adsl <- adsl_dm_ds_vs 

########## Apply Variable Labels ##########
# Apply ADaM specification variable labels to ADSL dataset

spec <- read_excel(
  "D:\\Tables in R\\N-project\\ADaM\\DNS-3379-103_ADAM_Mapping_Specs.xls",
  sheet = "ADSL"
)

names(spec)

for(i in seq_len(nrow(spec))) {
  
  var <- spec$VARIABLENAME[i]
  lbl <- spec$`VARIABLELABEL`[i]
  
  if(var %in% names(adsl)) {
    var_label(adsl[[var]]) <- lbl
  }
}

########## Export ADaM Dataset ##########
# Export ADSL dataset to SAS7BDAT format 

write_sas(
  adsl,
  "D:\\Tables in R\\N-project\\ADaM\\outptut\\adsl.sas7bdat"
)

########## Export ADSL Dataset ##########
# Export final ADSL dataset to SAS transport (XPT) format

write_xpt(
  adsl,
  "D:\\Tables in R\\N-project\\ADaM\\adsl.xpt"
)




########## SAS vs R ADSL Comparison ##########
# Compare SAS ADSL dataset with R-generated ADSL dataset

adsl_compare <- comparedf(sas_adsl, r_adsl)

capture.output(
  summary(adsl_compare),
  file = "D:\\Tables in R\\N-project\\ADaM\\Compare\\adsl.txt"
  
)
########## Self Check / QC Checks ##########
# Verify dataset structure, record counts, subject counts,
# variable labels, and derivation consistency

colnames(adsl)

var_label(adsl_dm_ds_vs)

nrow(adsl_dm_ds_vs)


nrow(adsl_dm_ds)

nrow(ds2)

n_distinct(ds2$USUBJID)


nrow(dm_final)

n_distinct(dm_final$USUBJID)

anti_join(ds2, dm_final, by = "USUBJID")

ds2 %>% summarise(count = n())

dm_final %>%  summarise(count = n())

adsl_dm_ds %>% summarise(count = n())

adsl_dm_ds %>%
  summarise(count = n())

adsl_dm_ds_vs %>%
  summarise(subjects = n())

adsl_dm_ds_vs %>% summarise(n_subjects = n_distinct(USUBJID))

colnames(vs)
unique(vs$VSTESTCD)
colnames(ds2)

typeof(ds2$COMPDT)

colnames(dm7)

unique(dm7$DOSEDFL)

colnames(supp_dm)

unique(dm6$REASNOT)

unique(dm7$ARM)
              
count(dm_final)

ds2 %>%
  count(USUBJID)
                              
mrg1 %>%
  summarise(n_subjects = n_distinct(USUBJID))
                              
                              
 dm_final %>% 
     summarise(n_subjects = n_distinct(USUBJID))


