# Ingesting FIA data

library(tidyverse)


# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA")

# Read in soils table
soils_lab <- read.csv("CSVs\\ME_SOILS_LAB.csv")
names(soils_lab)
unique(soils_lab$LAYER_TYPE)
soils_lab_select <- dplyr::select(soils_lab, INVYR, PLOT, LAYER_TYPE, COARSE_FRACTION_PCT, PH_H2O)
soils_lab_select$COARSE_FRACTION_PCT <- as.numeric(soils_lab_select$COARSE_FRACTION_PCT)
soils_lab_select$PH_H2O <- as.numeric(soils_lab_select$PH_H2O)
# Extract fragments from 0-4 inches
frags_upper <- dplyr::filter(soils_lab_select, LAYER_TYPE == "MIN_1") # Should this include ORG_1?
# Find average rock fragments by plot and year
# First make a new column with year measured and plot
frags_upper <- tidyr::unite(frags_upper, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE)
frags_upper$COARSE_FRACTION_PCT <- as.numeric(frags_upper$COARSE_FRACTION_PCT)
frags_upper <- frags_upper %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::summarise(AvgFrags0_4 = mean(COARSE_FRACTION_PCT))

# Extract fragments from 4-8inches
frags_lower <- dplyr::filter(soils_lab_select, LAYER_TYPE == "MIN_2") # Should this include ORG_1?
# Find average rock fragments by plot and year
# First make a new column with year measured and plot
frags_lower <- tidyr::unite(frags_lower, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE)
frags_lower $COARSE_FRACTION_PCT <- as.numeric(frags_lower$COARSE_FRACTION_PCT)
frags_lower <- frags_lower %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::summarise(AvgFrags4_8 = mean(COARSE_FRACTION_PCT))

# Join frags tables
frags <- dplyr::left_join(frags_upper, frags_lower)


# Build PH table
str(soils_lab_select)
ph <- soils_lab_select %>%
  dplyr::filter(LAYER_TYPE == "MIN_1" | LAYER_TYPE == "MIN_2") %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  dplyr::select(PlotYear, LAYER_TYPE, PH_H2O) %>%
  na.omit() %>%
  dplyr::group_by(PlotYear, LAYER_TYPE) %>%
  dplyr::summarise(AvgPH = mean(PH_H2O)) %>%
  tidyr::pivot_wider(names_from = LAYER_TYPE, values_from = AvgPH) %>%
  dplyr::rename(ph_0_4 = MIN_1, ph_4_8 = MIN_2)





# Read in soils location table
soils_loc <- read.csv("CSVs\\ME_SOILS_SAMPLE_LOC.csv")
names(soils_loc)
# Select vars to keep
soils_loc_select <- dplyr::select(soils_loc, PLOT, INVYR, FORFLTHK, LTRLRTHK, TXTRLYR1, TXTRLYR2, DPTHSBSL)
str(soils_loc_select)
# Make a new column with year measured and plot
soils_loc_select <- tidyr::unite(soils_loc_select, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = FALSE)
# Many with NA for texture and depth to restrictive - eliminate these
soils_loc_select <- dplyr::filter(soils_loc_select, !(is.na(TXTRLYR1) & !(is.na(TXTRLYR2) & !(is.na(DPTHSBSL)))))
# Separate by variable 
depth <- soils_loc_select %>%
  dplyr::select(PlotYear, DPTHSBSL) %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::summarise(Depth_restrict = mean(DPTHSBSL))
depth$Depth_restrict <- depth$Depth_restrict * 2.54
# Look at ranges in plots/years
depth_range <- soils_loc_select %>%
  dplyr::select(PLOT, DPTHSBSL) %>%
  dplyr::group_by(PLOT) %>%
  dplyr::summarise(DepthRange = max(DPTHSBSL, na.rm = TRUE) - min(DPTHSBSL, na.rm = TRUE))
# Ranges in frags and depths are LARGE - might be worth looking at sample numbers individually if these correspond to vegetation subplots?

# Textures - catalog presence of texture type in each layer
txt1 <- soils_loc_select %>%
  dplyr::select(PlotYear, TXTRLYR1) %>%
  dplyr::filter(!is.na(TXTRLYR1))  %>%
  dplyr::mutate(Texture = ifelse(TXTRLYR1 == 0, "org_0_4",
                                 ifelse(TXTRLYR1 == 1, "loam_0_4",
                                        ifelse(TXTRLYR1 == 2, "clay_0_4",
                          ifelse(TXTRLYR1 == 3 | TXTRLYR1 == 4, "sand_0_4",
                                 ifelse(TXTRLYR1 == 9, NA, NA)))))) %>%
  na.omit() %>%
  dplyr::select(-TXTRLYR1) %>%
  dplyr::mutate(Yes = 1) %>%
  tidyr::pivot_wider(names_from = Texture, values_from = Yes, values_fill = 0)
# Second depth interval
txt2 <- soils_loc_select %>%
  dplyr::select(PlotYear, TXTRLYR2) %>%
  dplyr::filter(!is.na(TXTRLYR2))  %>%
  dplyr::mutate(Texture = ifelse(TXTRLYR2 == 0, "org_4_8",
                                 ifelse(TXTRLYR2 == 1, "loam_4_8",
                                        ifelse(TXTRLYR2 == 2, "clay_4_8",
                                               ifelse(TXTRLYR2 == 3 | TXTRLYR2 == 4, "sand_4_8",
                                                      ifelse(TXTRLYR2 == 9, NA, NA)))))) %>%
  na.omit() %>%
  dplyr::select(-TXTRLYR2) %>%
  dplyr::mutate(Yes = 1) %>%
  tidyr::pivot_wider(names_from = Texture, values_from = Yes, values_fill = 0)
# Join tables
textures <- dplyr::left_join(txt1, txt2)

  


# Landform, slope, canopy cover
cond <- read.csv("CSVs\\ME_COND.csv")
names(cond)
cond <- dplyr::select(cond, PLOT, INVYR, SLOPE, ASPECT, PHYSCLCD, LIVE_CANOPY_CVR_PCT, NVCS_LEVEL_1_CD:NVCS_LEVEL_8_CD)
cond <- tidyr::unite(cond, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE)

table(cond$PHYSCLCD)

slope <- cond %>%
  dplyr::select(PlotYear, Slope = SLOPE) %>%
  na.omit() %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::summarise(Slope = mean(Slope))


  
  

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
# Check that rowsums = 100
tree_abundance$rowsum <- rowSums(tree_abundance[, 2:81])
tree_abundance <- dplyr::select(tree_abundance, -rowsum)
# Modify column names
colnames(tree_abundance)[2:81] <- paste0(colnames(tree_abundance)[2:81], "_RA")
# Remove generic tree species column
tree_abundance <- dplyr::select(tree_abundance, -2)



live_saplings_wide$TotalSaplings <- rowSums(live_saplings_wide[, 2:71])
sap_abundance <- live_saplings_wide
for (i in 2:(ncol(live_saplings_wide) - 1)) {
  sap_abundance[i] <- (sap_abundance[i] / sap_abundance$TotalSaplings) * 100
}
# Check that rowsums = 100
sap_abundance$rowsum <- rowSums(sap_abundance[, 2:71])
sap_abundance <- dplyr::select(sap_abundance, -rowsum)
# Modify column names
colnames(sap_abundance)[2:71] <- paste0(colnames(sap_abundance)[2:71], "_RA")
# Remove generic tree species column
sap_abundance <- dplyr::select(sap_abundance, -2)


# Count snags
snags <- trees %>%
  dplyr::select(PLOT, INVYR, STATUSCD, SPCD, DIA) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  dplyr::filter(STATUSCD == 2 & DIA > 4.73) %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::summarise(Snag_count = n())

