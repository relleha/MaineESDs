# Ingesting FIA data

library(tidyverse)
library(rFIA)
library(data.table)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA")

# Read in soils table
soils_lab <- read.csv("CSVs\\ME_SOILS_LAB.csv")
names(soils_lab)
soils_lab_select <- dplyr::select(soils_lab, MEASYEAR, PLOT, LAYER_TYPE, COARSE_FRACTION_PCT)
# Subset to first layer (0-4 inches) only
soils_lab_select <- dplyr::filter(soils_lab_select, LAYER_TYPE == "MIN_1")
# Find average by plot and year
# First make a new column with year measured and plot
soils_lab_select <- tidyr::unite(soils_lab_select, col = "PlotYear", c("PLOT", "MEASYEAR"), sep = "_")
soils_lab_select$COARSE_FRACTION_PCT <- as.numeric(soils_lab_select$COARSE_FRACTION_PCT)
frags <- soils_lab_select %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::summarise(AvgFrags0_4 = mean(COARSE_FRACTION_PCT))

# Derive tree variables
trees <- read.csv("CSVs\\ME_TREE.csv")
