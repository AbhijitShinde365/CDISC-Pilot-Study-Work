##########################################################################
# Program Name   : adsl.R
# Purpose        : Production of ADSL dataset
# Project        : CDISC Pilot Study
# Study Number   : CDISCPILOT01
# Protocol ID    : <Protocol Number>
# Output         : adsl.sas7bdat, adsl.xpt
# Input          : dm, ex and other necessary sdtm datasets
# Author         : Abhijit Shinde
# Date Created   : 14-JUN-2026
#
# Revision History:
# -------------------------------------------------------------------------
# Date        Author        Version     Description
# ----------  ------------  ---------   -------------------------------
# <DD-MMM-YYYY> <Name>      v1.0        Initial version
##########################################################################

# Clear the environment (removes all objects)
rm(list = ls())

# Clear the console screen
cat("\014")

#install.packages("admiral")
#install.packages("dplyr")

getwd()


# Load required libraries
library(haven)
library(dplyr)
library(stringr) 
library(lubridate) # Work around dates
library(xportr) # Exporting xpt
library(fmtr) #Format creation
QCDATA <- read_xpt("data/qc/adsl.xpt")
#Check for working directory
getwd()

#Set necessary path
sdtm_path <- "./sdtm/"

#Listing sas datasets from sdtm path
sas_files <- list.files(path = sdtm_path, 
                        pattern = "\\.sas7bdat$", 
                        full.names = TRUE, 
                        ignore.case = TRUE)

#Removing extension of sas dataset from list sas_files
dataset_names <- tools::file_path_sans_ext(basename(sas_files))

#Automizing read_sas
sdtm_data <- lapply(sas_files, function(file) {
  haven::read_sas(file) %>% 
   admiral::convert_blanks_to_na()
                                      }) %>% 
  setNames(dataset_names)

dm <- sdtm_data$dm
ex <- sdtm_data$ex
qs <- sdtm_data$qs
tv <- sdtm_data$tv
ds <- sdtm_data$ds

adsl <- dm %>%
  dplyr::select(-DOMAIN)

## Derivation for treatment variables

adsl <- dm %>% 
  dplyr::mutate(
    
    TRT01P = ARM, TRT01A = ACTARM)

adsl <- adsl %>%
  mutate(TRT01AN = case_when(
    TRT01A == "Placebo"     ~ 0,
    TRT01A == "Xanomeline Low Dose" ~ 54,
    TRT01A == "Xanomeline High Dose" ~ 81,
    TRUE                    ~ NA_real_ # Handles any unexpected values
  ),
  TRT01PN = case_when(
    TRT01P == "Placebo"     ~ 0,
    TRT01P == "Xanomeline Low Dose" ~ 54,
    TRT01P == "Xanomeline High Dose" ~ 81,
    TRUE                    ~ NA_real_ # Handles any unexpected values
  ))

#Derivation of treatment start/end date/time

sv <- sdtm_data$sv
SDTMSV <- sv %>% filter(VISITNUM==3) %>% mutate(TRTSDT = as.Date(SVSTDTC))

start_date <- sv %>%
  group_by(USUBJID) %>%
  mutate(TRTSDT = ymd(SVSTDTC)) %>% 
  filter(VISITNUM==3) %>%
  select(USUBJID,TRTSDT)

end_date1 <- ex %>%
  group_by(USUBJID) %>%
  slice_tail(n = 1) %>%
  ungroup()%>%
  select(USUBJID, EXENDTC)

end_date2 <- ds %>%
  filter(DSCAT=="DISPOSITION EVENT" & DSDECOD!="COMPLETED" & VISITNUM >=3 ) %>%
  group_by(USUBJID) %>%
  slice_tail(n=1)%>%
  ungroup() %>%
    mutate(DVISIT=VISIT, DVISITNUM=VISITNUM, DCREASCD=DSDECOD) %>%
  select(USUBJID, DSSTDTC, DVISIT, DVISITNUM, DCREASCD)

end_date <- full_join(end_date1, end_date2, by = "USUBJID")  %>%
  mutate(TRTEDT = if_else(is.na(EXENDTC), DSSTDTC, EXENDTC)) %>%
  select(USUBJID, TRTEDT)

adsl2 <- adsl %>%
  left_join(start_date, by="USUBJID") %>%
  left_join(end_date,by="USUBJID") %>%
  mutate(TRTDUR = (as.numeric(as.Date(TRTEDT))-as.numeric(as.Date(TRTSDT))+1))

exx <- ex %>%
  left_join(end_date2, by="USUBJID") %>%
  mutate( EXENDTC_ = if_else(is.na(EXENDTC),DSSTDTC,EXENDTC)) %>%
  mutate(DOSE = EXDOSE*(as.numeric(as.Date(EXENDTC_))-as.numeric(as.Date(EXSTDTC)) + 1)) %>%
  group_by(USUBJID) %>%
  mutate(TOTAL_DOSE = sum(DOSE, na.rm = TRUE)) %>%
  slice_tail(n=1) %>%
  select(USUBJID, DOSE)

adsl3 <- adsl2  %>%
  left_join(exx, by="USUBJID") %>%
  mutate(CUMDOSE = DOSE)

age_fmt <- value(
  condition(x == 1, "< 65 years"),
  condition(x == 2, "15-80 years"),
  condition(x == 3, "> 80 years"),
  condition(TRUE, "Missing/Unknown") # Equivalent to OTHER=
)

adsl3 <- adsl3 %>%
  dplyr::mutate(AGEGR1N = case_when(
    AGE < 65 ~ 1,
    AGE >=65 & AGE <=80 ~ 2,
    AGE >80 ~ 3,
    TRUE                    ~ NA_real_ # Handles any unexpected values
  )) %>%
  mutate(AGEGR1 = fapply(AGEGR1N, age_fmt))

# Derive Intent-to-Treat Flag (ITTFL) based on randomization/planned treatment allocation

adsl4 <- adsl3 %>%
  mutate(ITTFL = if_else(!is.na(TRT01PN),"Y","N"))

week8 <- sv %>%
  filter(VISITNUM == 8) %>%
  select(USUBJID)

week16 <- sv %>%
  filter(VISITNUM == 10) %>%
  select(USUBJID)

week24 <- sv %>%
  filter(VISITNUM == 12) %>%
  select(USUBJID)

# Merge milestones sequentially to set individual timepoint completion flags (Y/N)

compfl <- adsl4 %>%
  left_join(week8 %>% mutate(MATCH_FOUND = "Y"), by = "USUBJID") %>%
  mutate(COMP8FL = if_else(is.na(MATCH_FOUND), "N", "Y")) %>%
  select(-MATCH_FOUND)

compfl1 <- compfl %>%
  left_join(week16 %>% mutate(MATCH_FOUND = "Y"), by = "USUBJID") %>%
  mutate(COMP16FL = if_else(is.na(MATCH_FOUND), "N", "Y")) %>%
  select(-MATCH_FOUND)

DCREAS <- ds %>%
  filter(DSCAT=="DISPOSITION EVENT") %>%
  mutate(DCDECOD = DSDECOD) %>%
  select(USUBJID, DCDECOD, DSTERM) 

# Concat Week 24 endpoints and add indicators for Adverse Event discontinuation
compfl2 <- compfl1 %>%
  left_join(week24 %>% mutate(MATCH_FOUND = "Y"), by = "USUBJID") %>%
  mutate(COMP24FL = if_else(is.na(MATCH_FOUND), "N", "Y")) %>%
  select(-MATCH_FOUND) %>%
  left_join(DCREAS, by="USUBJID") %>%
  mutate(DSRAEFL = if_else(DCDECOD=='ADVERSE EVENT', "Y",NA))

# Derive standardized coded tracking for reasons of study discontinuation (DCREASCD)
# Note: Fixed case_when data-type mixup by changing default TRUE output to NA_character_
dcreasd <- compfl2 %>%
  mutate(DCREASCD = case_when(
    DCDECOD == "COMPLETED"     ~ "Completed",
    DCDECOD == "ADVERSE EVENT" ~ "Adverse Event",
    DCDECOD == "STUDY TERMINATED BY SPONSOR" ~ "Sponsor Decision",
    DCDECOD == "DEATH" ~ "Death",
    DCDECOD == "WITHDRAWAL BY SUBJECT" ~ "Withdrew Consent",
    DCDECOD == "PHYSICIAN DECISION"~ "Physician Decision",
    DCDECOD == "PROTOCOL VIOLATION" & DSTERM!="PROTOCOL ENTRY CRITERIA NOT MET" ~ "Protocol Violation",
    DCDECOD == "PROTOCOL VIOLATION" & DSTERM=="PROTOCOL ENTRY CRITERIA NOT MET" ~ "I/E Not Met",
    DCDECOD == "LOST TO FOLLOW-UP" ~ "Lost to Follow-up",
    DCDECOD == "LACK OF EFFICACY" ~ "Lack of Efficacy",
    TRUE ~ NA
  )) %>%
  mutate(DISCONFL = if_else(DCREASCD != "Completed","Y",NA))
    