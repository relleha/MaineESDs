# Data exploration across forest inventory datasets

library(tidyverse)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\")

# Read in PES data
# Analysis table
pes_at <- read.csv("PES\\CSVs\\PES_analysistable_plotting.csv")
names(pes_at)
# Individual tables
horizon <- read.csv("PES\\CSVs\\horizon.csv")
obs_sp <- read.csv("PES\\CSVs\\obs_sp.csv")
overstory <- read.csv("PES\\CSVs\\overstory.csv")
pedon <- read.csv("PES\\CSVs\\pedon.csv")
site <- read.csv("PES\\CSVs\\site.csv")
site_obs <- read.csv("PES\\CSVs\\site_obs.csv")
transects <- read.csv("PES\\CSVs\\transects.csv")
understory <- read.csv("PES\\CSVs\\understory.csv")
vegplot <- read.csv("PES\\CSVs\\vegplot.csv")



# Read in Maine ESD keys
key143 <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\SiteKeyOutput_MLRA143X.csv")
key144 <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\SiteKeyOutput_MLRA144B.csv")
key146 <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\SiteKeyOutput_MLRA146X.csv")
sitenames <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\maineESDs.csv")

# Check soil vars present in keys
masterkey <- rbind(key143, key144)
masterkey <- rbind(masterkey, key144)
unique(masterkey$Property)
names(masterkey)
sitenames <- dplyr::select(sitenames, siteid = id, name)
masterkey <- dplyr::left_join(masterkey, sitenames)
names(masterkey)
masterkey <- dplyr::select(masterkey, siteid, name, Property, representativeLow, representativeHigh)

# Unique landforms
landforms <- masterkey %>%
  dplyr::filter(Property == "Landform" | Property == "DrainageClass" | Property == "FloodingFrequency" | Property == "PondingFrequency")







pscs <- dplyr::filter(masterkey, Property == "PSC")
textures <- dplyr::filter(masterkey, Property == "SurfaceTextures")
textures <- textures %>%
  dplyr::select(siteid, Property, representativeLow) %>%
  dplyr::left_join(pscs)
