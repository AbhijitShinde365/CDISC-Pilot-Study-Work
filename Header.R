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

# Define study-specific paths
input_path  <- "path/to/input"
output_path <- "path/to/output"
