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


# Load required libraries
library(haven)
library(dplyr)
library(lubridate)
library(stringr)

#Check for working directory
getwd()

#Set necessary path
sdtm_path <- "./SDTM/"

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

adsl <- dm %>%
  dplyr::select(-DOMAIN)

adsl <- dm %>%
  dplyr::mutate(TRT01P = ARM, TRT01A = ACTARM)
