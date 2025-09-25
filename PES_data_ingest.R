# Working with data from Jamin's access database

library(tidyverse)
library(RODBC)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data")

# Read in data from access database
dta <- RODBC::odbcConnectAccess2007("PES Inventory Data.accdb")
# See data tables
RODBC::sqlTables(dta)

# Pull in data
horizon <- RODBC::sqlFetch(dta, "Horizon")
obs_sp <- RODBC::sqlFetch(dta, "Observed_spp")
overstory <- RODBC::sqlFetch(dta, "Overstory")
pedon <- RODBC::sqlFetch(dta, "Pedon")
