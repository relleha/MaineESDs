# Ingesting FIA data

library(tidyverse)
library(rFIA)
library(data.table)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA")

# Read in soils table
soils_lab <- read.csv("CSVs\\ME_SOILS_LAB.csv")
names(soils_lab)
unique(soils_lab$LAYER_TYPE)
soils_lab_select <- dplyr::select(soils_lab, INVYR, PLOT, LAYER_TYPE, COARSE_FRACTION_PCT, PH_H2O)
# Subset to first layer (0-4 inches) only
soils_lab_select <- dplyr::filter(soils_lab_select, LAYER_TYPE == "MIN_1") # Should this include ORG_1?
# Find average rock fragments by plot and year
# First make a new column with year measured and plot
soils_lab_select <- tidyr::unite(soils_lab_select, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = FALSE)
soils_lab_select$COARSE_FRACTION_PCT <- as.numeric(soils_lab_select$COARSE_FRACTION_PCT)
frags <- soils_lab_select %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(AvgFrags0_4 = mean(COARSE_FRACTION_PCT))
# Look at ranges in plots/years
frags_range <- soils_lab_select %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(FragsRange = max(COARSE_FRACTION_PCT, na.rm = TRUE) - min(COARSE_FRACTION_PCT, na.rm = TRUE))


# Read in soils location table
soils_loc <- read.csv("CSVs\\ME_SOILS_SAMPLE_LOC.csv")
names(soils_loc)
# Select vars to keep
soils_loc_select <- dplyr::select(soils_loc, PLOT, INVYR, FORFLTHK, LTRLRTHK, TXTRLYR1, TXTRLYR2, DPTHSBSL)
# Make a new column with year measured and plot
soils_loc_select <- tidyr::unite(soils_loc_select, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = FALSE)
# Many with NA for texture and depth to restrictive - eliminate these
soils_loc_select <- dplyr::filter(soils_loc_select, !(is.na(TXTRLYR1) & !(is.na(TXTRLYR2) & !(is.na(DPTHSBSL)))))
# Separate by variable 
depth <- soils_loc_select %>%
  dplyr::select(PlotYear, PLOT, INVYR, DPTHSBSL) %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(Depth_restrict = mean(DPTHSBSL))
# Look at ranges in plots/years
depth_range <- soils_loc_select %>%
  dplyr::select(PLOT, DPTHSBSL) %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(DepthRange = max(DPTHSBSL, na.rm = TRUE) - min(DPTHSBSL, na.rm = TRUE))
# Ranges in frags and depths are LARGE - might be worth looking at sample numbers individually if these correspond to vegetation subplots?

# Textures
txt1 <- soils_loc_select %>%
  dplyr::select(PlotYear, PLOT, INVYR, TXTRLYR1) %>%
  dplyr::filter(!is.na(TXTRLYR1)) 
  
txt2 <- soils_loc_select %>%
  dplyr::select(PlotYear, PLOT, INVYR, TXTRLYR2) %>%
  dplyr::filter(!is.na(TXTRLYR2)) 


# Derive tree variables
trees <- read.csv("CSVs\\ME_TREE.csv")
head(trees)

# Read in species list 
sp_ref <- read.csv("FIA_REF_SPECIES.csv")
sp_ref <- dplyr::select(sp_ref, SPCD, PlantName_overstory = SPECIES_ABBR)

# Separate into live trees
trees_live <- trees %>%
  dplyr::select(PLOT, INVYR, STATUSCD, SPCD, DIA) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  dplyr::filter(STATUSCD == 1 & DIA > 4.73) %>%
  dplyr::left_join(sp_ref) %>%
  dplyr::select(PlotYear, SPCD, PlantName_overstory) %>%
  dplyr::group_by(PlotYear, PlantName_overstory) %>%
  dplyr::summarise(Tree_count = n())
# Spread to wide table
live_trees_wide <- trees_live %>%
    tidyr::spread(key = PlantName_overstory, value = Tree_count) %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))
# Specify trees in column names
colnames(live_trees_wide)[2:71] <- paste0(colnames(live_trees_wide)[2:71], "_trees")

# Live saplings
saplings_live <- trees %>%
dplyr::select(PLOT, INVYR, STATUSCD, SPCD, DIA) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  dplyr::filter(STATUSCD == 1 & DIA <= 4.73) %>%
  dplyr::left_join(sp_ref) %>%
  dplyr::select(PlotYear, SPCD, PlantName_overstory) %>%
  dplyr::group_by(PlotYear, PlantName_overstory) %>%
  dplyr::summarise(Sapling_count = n())
# Spread to wide table
live_saplings_wide <- saplings_live %>%
  tidyr::spread(key = PlantName_overstory, value = Sapling_count) %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))
# Specify saplings in column names
colnames(live_saplings_wide)[2:71] <- paste0(colnames(live_saplings_wide)[2:71], "_saplings")





saplings <- overstory %>%
  dplyr::select(VegPlot_ID_PK, PlantName_overstory, Sapling_count) %>%
  tidyr::spread(key = PlantName_overstory, value = Sapling_count) %>%
  dplyr::select(-'<NA>') %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))

colnames(saplings)[2:28] <- paste0(colnames(saplings)[2:28], "_saplings")