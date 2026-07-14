# Ingesting FIA data

library(tidyverse)


# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA")

# Read in soils table
soils_lab <- read.csv("CSVs\\ME_SOILS_LAB.csv")
names(soils_lab)
unique(soils_lab$LAYER_TYPE)
soils_lab_select <- dplyr::select(soils_lab, INVYR, PLOT, LAYER_TYPE, COARSE_FRACTION_PCT, PH_H2O)
# Extract fragments from 0-4 inches
frags_upper <- dplyr::filter(soils_lab_select, LAYER_TYPE == "MIN_1") # Should this include ORG_1?
# Find average rock fragments by plot and year
# First make a new column with year measured and plot
frags_upper <- tidyr::unite(frags_upper, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = FALSE)
frags_upper$COARSE_FRACTION_PCT <- as.numeric(frags_upper$COARSE_FRACTION_PCT)
frags_upper<- frags_upper %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(AvgFrags0_4 = mean(COARSE_FRACTION_PCT))

# Extract fragments from 4-8inches
frags_lower <- dplyr::filter(soils_lab_select, LAYER_TYPE == "MIN_2") # Should this include ORG_1?
# Find average rock fragments by plot and year
# First make a new column with year measured and plot
frags_lower <- tidyr::unite(frags_lower, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = FALSE)
frags_lower $COARSE_FRACTION_PCT <- as.numeric(frags_lower$COARSE_FRACTION_PCT)
frags_lower <- frags_lower %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(AvgFrags4_8 = mean(COARSE_FRACTION_PCT))
# Look at ranges in plots/years
frags_range <- soils_lab_select %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(FragsRange = max(COARSE_FRACTION_PCT, na.rm = TRUE) - min(COARSE_FRACTION_PCT, na.rm = TRUE))

# Build PH table
ph <- dplyr::filter(soils_lab_select, LAYER_TYPE == "MIN_1" | LAYER_TYPE == "MIN_2")
ph$PH_H2O <- as.numeric(ph$PH_H2O)
ph <- ph %>%
  dplyr::group_by(PLOT, INVYR) %>%
  dplyr::summarize(AvgpH = mean(PH_H2O))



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
unique(txt1$TXTRLYR1)
  
txt2 <- soils_loc_select %>%
  dplyr::select(PlotYear, PLOT, INVYR, TXTRLYR2) %>%
  dplyr::filter(!is.na(TXTRLYR2)) 
# Read in lookup tables
txtref1 <- read.csv("Lookups\\txt1_ref.csv")
txtref2 <- read.csv("Lookups\\txt2_ref.csv")
# Calculate particle size class by combining textures with fragments
txt1$PLOT <- as.factor(txt1$PLOT)
txt2$PLOT <- as.factor(txt2$PLOT)
frags_upper$PLOT <- as.factor(frags_upper$PLOT)
frags_lower$PLOT <- as.factor(frags_lower$PLOT)

psc <- txt1 %>%
  dplyr::left_join(txt2) %>%
  dplyr::left_join(txtref1) %>%
  dplyr::left_join(txtref2) %>%
  dplyr::left_join(frags_upper) %>%
  dplyr::left_join(frags_lower) %>%
  dplyr::mutate(Mod = ifelse(AvgFrags0_4 > 35, "skeletal", ""))
  


# Landform, slope, canopy cover
names(cond)
cond <- read.csv("CSVs\\ME_COND.csv")
cond <- dplyr::select(cond, PLOT, INVYR, SLOPE, ASPECT, PHYSCLCD, LIVE_CANOPY_CVR_PCT, NVCS_LEVEL_1_CD:NVCS_LEVEL_8_CD)
table(cond$PHYSCLCD)


  
  


# Derive tree variables
trees <- read.csv("CSVs\\ME_TREE.csv")
head(trees)

# Read in species list 
sp_ref <- read.csv("Lookups\\FIA_REF_SPECIES.csv")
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
colnames(live_trees_wide)[2:81] <- paste0(colnames(live_trees_wide)[2:81], "_trees")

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

# Calculate relative abundances
live_trees_wide$TotalTrees <- rowSums(live_trees_wide[, 2:81])
# Could cross-reference total trees against COND_STATUS_CD from the condition table, where 1 = forest
tree_abundance <- live_trees_wide
for (i in 2:(ncol(live_trees_wide) - 1)) {
  tree_abundance[i] <- (tree_abundance[i] / tree_abundance$TotalTrees) * 100
}


live_saplings_wide$TotalSaplings <- rowSums(live_saplings_wide[, 2:71])
sap_abundance <- live_saplings_wide
for (i in 2:(ncol(live_saplings_wide) - 1)) {
  sap_abundance[i] <- (sap_abundance[i] / sap_abundance$TotalSaplings) * 100
}




