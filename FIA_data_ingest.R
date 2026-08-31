# Ingesting FIA data

library(tidyverse)
library(stringr)


# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA")

analysis.table <- read.csv("CSVs\\FIA_analysistable.csv")



# Read in FIA reference tables
for_type <- read.csv("CSVs\\REF_FOREST_TYPE.csv")

######################### Pulling data in from csv FIA files
# Condition table - site attributes and land types
cond <- read.csv("CSVs\\ME_COND.csv")
names(cond)

# Rules for including FIA plots
# 1) Must be on forest land (COND_STATUS_CD == 1)
# 2) Must not have multiple conditions mapped due to differences in tree density (MAPDEN == 1)

# How many forest types are present?
table(cond$FORTYPCD)

# How many plots have multiple conditions?
condcount <- cond %>%
  dplyr::group_by(PLOT, INVYR) %>%
  dplyr::summarise(Count = n())
# For many plots, many conditions are present in early sampling years (1995)


# Finding the single condition that makes up the greatest proportion of the plot after Costanza et al. 2018
# Then remove plots where COND_STATUS_CD != 1 to keep only majority forested plots
# And add a unique ID for each plot/year/condition for subsetting other tables
cond <- cond %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = FALSE) %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::slice(which.max(CONDPROP_UNADJ)) %>%
  dplyr::ungroup() %>%
  dplyr::filter(COND_STATUS_CD == 1) %>%
  tidyr::unite(col = "PK", c("PlotYear", "CONDID"), sep = "_", remove = FALSE)


# Landform, slope, canopy cover
table(cond$PHYSCLCD)

landform_ref <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA\\Lookups\\landforms_ref.csv")

landform <- cond %>%
  dplyr::select(PK, PHYSCLCD) %>%
  dplyr::left_join(landform_ref) %>%
  na.omit() %>%
  dplyr::distinct()
table(landform$Landform)
table(landform$Landform_type)


slope <- cond %>%
  dplyr::select(PK, Slope = SLOPE) %>%
  na.omit() %>%
  dplyr::group_by(PK) %>%
  dplyr::summarise(Slope = mean(Slope))

# Convert to northness/eastness
aspect <- cond %>%
  dplyr::select(PK, Aspect = ASPECT) %>%
  na.omit() %>%
  dplyr::mutate(Northness = cos(Aspect * (pi/180)),
                Eastness = sin(Aspect * (pi/180))) %>%
  dplyr::group_by(PK) %>%
  dplyr::summarise(Northness = mean(Northness), # For now, use average - not sure what to do about broad ranges within plot
                   Eastness = mean(Eastness)) %>%
  dplyr::mutate(across(where(is.numeric), round, 2))


canopy <- cond %>%
  dplyr::select(PK, Canopy = LIVE_CANOPY_CVR_PCT) %>%
  na.omit() %>%
  dplyr::group_by(PK) %>%
  dplyr::summarise(Avg_total_canopy_pct = mean(Canopy)) %>%
  dplyr::mutate(across(where(is.numeric), round, 1))

# NVCS code
# It seems like level 5 is the most populated and relevant to use
# Read in crossswalk - downloaded from NatureServe Explorer filtered for Maine
nvcs_crosswalk <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\USNVC\\usnvc_macrogroups_me.csv")

nvcs <- cond %>%
  dplyr::select(PlotYear, PK, NVCS_LEVEL_5_CD) %>%
  na.omit() %>%
  dplyr::mutate(macrogroup_code = str_sub(NVCS_LEVEL_5_CD, -4, -1)) %>%
  dplyr::mutate(macrogroup_code = trimws(macrogroup_code)) %>%
  dplyr::filter(!is.na(macrogroup_code) & !(macrogroup_code %in% c("", "-5", ".1.2"))) %>%
  dplyr::left_join(nvcs_crosswalk) %>%
  dplyr::distinct() 
# Two macrogroups needed to be added that were not present in the downloaded list from NatureServe but were in FIA - M302 and M014
# M014 has over 12,440 FIA plots but is not present in the USNVC catalog - I had to find a match for this code through google search

# Elevation
plotsnap <- read.csv("CSVs\\ME_PLOTSNAP.csv")
names(plotsnap)
plotsnap <- dplyr::select(plotsnap, PLOT, INVYR, ELEV)
plotsnap <- tidyr::unite(plotsnap, col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE)

elev <- plotsnap %>%
  dplyr::select(PlotYear, Elevation = ELEV) %>%
  na.omit() %>%
  dplyr::mutate(Elevation_m = Elevation/3.281) %>%
  dplyr::group_by(PlotYear) %>%
  dplyr::summarise(Elevation_m = mean(Elevation_m)) %>%
  dplyr::mutate(across(where(is.numeric), round, 0))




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

  







# Derive tree variables
trees <- read.csv("CSVs\\ME_TREE.csv")
head(trees)

# Read in species list 
sp_ref <- read.csv("Lookups\\FIA_REF_SPECIES.csv")
sp_ref <- dplyr::select(sp_ref, SPCD, PlantName_overstory = SPECIES_ABBR)

# Create condition specific PK


# Separate into live trees and filter to match COND selection
# Remove unknown tree species
trees_live <- trees %>%
  dplyr::select(PLOT, INVYR, CONDID, STATUSCD, SPCD, DIA) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  tidyr::unite(col = "PK", c("PlotYear", "CONDID"), sep = "_", remove = FALSE) %>%
  dplyr::filter(STATUSCD == 1 & DIA > 4.73) %>%
  dplyr::left_join(sp_ref) %>%
  dplyr::select(PK, PlotYear, SPCD, PlantName_overstory) %>%
  dplyr::group_by(PK, PlotYear, PlantName_overstory) %>%
  dplyr::summarise(Tree_count = n()) %>%
  dplyr::ungroup() %>%
  dplyr::filter(!PlantName_overstory %in% c("2TB", "2TE", "2TREE")) %>%
  subset(PK %in% cond$PK)
# Spread to wide table
live_trees_wide <- trees_live %>%
  tidyr::spread(key = PlantName_overstory, value = Tree_count) %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))



# Live saplings
saplings_live <- trees %>%
  dplyr::select(PLOT, INVYR, CONDID, STATUSCD, SPCD, DIA) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  tidyr::unite(col = "PK", c("PlotYear", "CONDID"), sep = "_", remove = FALSE) %>%
  dplyr::filter(STATUSCD == 1 & DIA <= 4.73) %>%
  dplyr::left_join(sp_ref) %>%
  dplyr::select(PK, PlotYear, SPCD, PlantName_overstory) %>%
  dplyr::group_by(PK, PlotYear, PlantName_overstory) %>%
  dplyr::summarise(Sapling_count = n()) %>%
  dplyr::ungroup() %>%
  dplyr::filter(!PlantName_overstory %in% c("2TB", "2TE", "2TREE")) %>%
  subset(PK %in% cond$PK)
# Spread to wide table
live_saplings_wide <- saplings_live %>%
  tidyr::spread(key = PlantName_overstory, value = Sapling_count) %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))



# Join saplings and trees and query for rare species (present at < 5 plots)
tree_sp <- live_trees_wide %>%
  dplyr::bind_rows(live_saplings_wide) %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))

colSums(tree_sp [sapply(tree_sp , is.numeric)], na.rm = TRUE)

rare <- c("ACER", "ACNE2", "AEGL", "BENI", "BETUL", "CAAL27", "CEOC", "CHTH2", "FRAXI", "FRQU", "LITU", "PATO2", "PLOC", "POHE4", "SORBU", 
          "COFL2", "MORUS", "PIPU5", "RHCA3", "SOAU", "TADI2")


# Filter out rare species
live_trees_wide <- live_trees_wide[, !(names(live_trees_wide) %in% rare)]
live_saplings_wide <- live_saplings_wide[, !(names(live_saplings_wide) %in% rare)]


# Specify trees in column names
names(live_trees_wide)
colnames(live_trees_wide)[3:64] <- paste0(colnames(live_trees_wide)[3:64], "_trees")


# Specify saplings in column names
colnames(live_saplings_wide)[3:60] <- paste0(colnames(live_saplings_wide)[3:60], "_saplings")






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
  dplyr::select(PLOT, INVYR, CONDID, STATUSCD, SPCD, DIA) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = FALSE) %>%
  tidyr::unite(col = "PK", c("PlotYear", "CONDID"), sep = "_", remove = FALSE) %>%
  dplyr::filter(STATUSCD == 2) %>%
  dplyr::group_by(PK,PlotYear) %>%
  dplyr::summarise(Snag_count = n()) %>%
  dplyr::ungroup() %>%
  subset(PK %in% cond$PK)







# Join all into analysis table
analysis.table <- nvcs %>%
  dplyr::left_join(elev) %>%
  dplyr::left_join(aspect) %>%
  dplyr::left_join(slope) %>%
  dplyr::left_join(landform) %>%
  dplyr::left_join(depth) %>%
  dplyr::left_join(txt1) %>%
  dplyr::left_join(txt2) %>%
  dplyr::left_join(frags_upper) %>%
  dplyr::left_join(canopy) %>%
  dplyr::left_join(live_saplings_wide) %>%
  dplyr::left_join(live_trees_wide) %>%
  dplyr::left_join(snags) 

# Replace NA with 0 for species columns
names(analysis.table)
analysis.table <- dplyr::mutate(analysis.table, across(25:145, ~replace_na(., 0)))




write.csv(analysis.table, "CSVs\\FIA_analysistable.csv", row.names = FALSE)



# If we omit all NAs, how many are left?
x <- na.omit(analysis.table)
# Which has the most NA?
which.max(colSums(is.na(analysis.table)))
sort(colSums(is.na(analysis.table)), decreasing = TRUE)
# Soil variables are the most incomplete 