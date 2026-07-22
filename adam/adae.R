##########################################################################
# Program Name   : <Program_Name>.R
# Purpose        : <Brief description – e.g., SDTM/ADaM/TFL dataset creation>
# Project        : <Study/Project Name>
# Study Number   : <Study ID>
# Protocol ID    : <Protocol Number>
# Output         : <List of outputs – e.g., datasets, tables, figures, listings>
# Input          : <List of input datasets or sources>
# Author         : <Your Name>
# Date Created   : <DD-MMM-YYYY>
#
# Revision History:
# -------------------------------------------------------------------------
# Date        Author        Version     Description
# ----------  ------------  ---------   -------------------------------
# <DD-MMM-YYYY> <Name>      v1.0        Initial version
# <DD-MMM-YYYY> <Name>      v1.1        Updated for XYZ
##########################################################################

# Load required libraries
library(dplyr)
library(haven)
library(stringr)
library(admiral)
library(pharmaversesdtm)

rm(list = ls())

#Set necessary path
sdtm_path <- "./sdtm/"
adam_path <- "./data/qc/"

adam_path
adsl <- convert_blanks_to_na(read_xpt(file.path(adam_path, "adsl.xpt")))

#Listing sas datasets from sdtm path
sdtm_files <- list.files(path = sdtm_path, 
                        pattern = "\\.sas7bdat$", 
                        full.names = TRUE, 
                        ignore.case = TRUE)

#Removing extension of sas dataset from list sas_files
sdtm_names <- tools::file_path_sans_ext(basename(sdtm_files))

#Automizing read_sas
sdtm_data <- lapply(sdtm_files, function(file) {
  haven::read_sas(file) %>% 
    admiral::convert_blanks_to_na()
}) %>% 
  setNames(sdtm_names)

### To know variable names common in ae and adsl
intersect(names(ae), names(adsl))

ae <- sdtm_data$ae %>%
  left_join(select(adsl,-"STUDYID"), by="USUBJID")


adae <- ae %>%
  derive_vars_dt(
    dtc = AESTDTC,
    new_vars_prefix = "AST",
    highest_imputation = "D",
    min_dates = exprs(TRTSDT)
  ) %>%
  derive_vars_dt(
    dtc = AEENDTC,              
    new_vars_prefix = "AEN", 
    highest_imputation = "n"
  ) %>%
  derive_vars_dy(
    reference_date = TRTSDT,
    source_vars = exprs(ASTDT, AENDT)
  )

data("ae")
