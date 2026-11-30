# Ingesting FIA data

library(tidyverse)
library(stringr)
library(data.table)
library(BiodiversityR)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA")

# Read in analysis table
analysis.table <- read.csv("CSVs\\FIA_analysistable.csv")



# Read in FIA reference tables
for_type <- read.csv("CSVs\\REF_FOREST_TYPE.csv")
ref_sp <- read.csv("CSVs\\REF_SPECIES.csv")
ref_sp_group <- read.csv("CSVs\\REF_SPECIES_GROUP.csv")

# Show csvs
list.files(path = "C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\FIA\\CSVs", pattern = "\\.csv$", ignore.case = TRUE)

######################### Pulling data in from csv FIA files
# Check which plots have P2VEG 
plot <- cond <- read.csv("CSVs\\ME_PLOT.csv")
names(plot)
p2status <- plot %>%
  dplyr::select(PLOT, P2VEG_SAMPLING_STATUS_CD) %>%
  dplyr::filter(P2VEG_SAMPLING_STATUS_CD == 1)


# Save fuzzed/swapped lat/long
loc <- dplyr::select(plot, PLOT, INVYR, LAT, LON)


# P2VEG done at 1139 times/plots
# P2VEG structure table is full - spp level table is empty
p2veg_str <- read.csv("CSVs\\ME_P2VEG_SUBP_STRUCTURE.csv")
names(p2veg_str)
unique(p2veg_str$GROWTH_HABIT_CD)
# Select columns to keep
understory_fgs <- p2veg_str %>%
  dplyr::select(PLOT, INVYR, CONDID, SUBP, GROWTH_HABIT_CD, LAYER, COVER_PCT) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  tidyr::unite(col = "PK", c("PlotYear", "CONDID"), sep = "_", remove = TRUE) %>%
  subset(PK %in% fia_at$PK)
# Calculate mean functional group for each layer (mean across subplots) and keep the "aerial estimate" cover by FG
understory_fgs <- understory_fgs %>%
  dplyr::group_by(PK, GROWTH_HABIT_CD, LAYER) %>%
  dplyr::summarise(MEAN_FG_COVER_PCT = mean(COVER_PCT)) %>%
  dplyr::filter(LAYER == 5) %>%
  tidyr::spread(key = GROWTH_HABIT_CD, value = MEAN_FG_COVER_PCT) %>%
  dplyr::select(-LAYER) %>%
  dplyr::ungroup()


# VEG_PLOT_SPECIES is the full species list for each plot (subplots combined)
veg_sp <- read.csv("CSVs\\ME_VEG_PLOT_SPECIES.csv")
names(veg_sp)
# ME_VEG_SUBPLOT has ground cover, canopy cover by layer
veg_subplot <- read.csv("CSVs\\ME_VEG_SUBPLOT.csv")
names(veg_subplot)
# Subplot sp has percent cover by sp, total and by layer
veg_subplot_sp <- read.csv("CSVs\\ME_VEG_SUBPLOT_SPP.csv")
names(veg_subplot_sp)
# Select columns to keep
understory_sp <- veg_subplot_sp %>%
  dplyr::select(PLOT, INVYR, SUBP, VEG_SPCD, SP_CANOPY_COVER_TOTAL) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  dplyr::group_by(PlotYear, VEG_SPCD) %>%
  dplyr::summarise(MEAN_SP_COVER_PCT = mean(SP_CANOPY_COVER_TOTAL)) %>%
  dplyr::ungroup() %>%
  dplyr::filter(!grepl("^2", VEG_SPCD)) %>%
  tidyr::spread(key = VEG_SPCD, value = MEAN_SP_COVER_PCT) %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))

# Write to csv
write.csv(understory_fgs, "CSVs\\understory_fgs.csv", row.names = FALSE)
write.csv(understory_sp, "CSVs\\understory_sp.csv", row.names = FALSE)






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


# FIA forest type
names(cond)
forest_type <- cond %>%
  dplyr::select(PLOT, INVYR, VALUE = FORTYPCD) %>%
  dplyr::left_join(for_type) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_") %>%
  dplyr::select(PlotYear, FIA_type_code = VALUE, FIA_type = MEANING)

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
names(trees)

# Read in species list 
sp_ref <- read.csv("Lookups\\FIA_REF_SPECIES.csv")
sp_ref <- dplyr::select(sp_ref, SPCD, PlantName_overstory = SPECIES_ABBR)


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



# Calculate species importance value, with basal area in square feet
head(trees)
iv <- trees %>%
  dplyr::select(PLOT, INVYR, CONDID, STATUSCD, SPCD, DIA) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  tidyr::unite(col = "PK", c("PlotYear", "CONDID"), sep = "_", remove = FALSE) %>%
  dplyr::filter(STATUSCD == 1 & DIA > 1) %>%
  dplyr::left_join(sp_ref) %>%
  dplyr::select(PK, PlantName_overstory, DIA) %>%
  dplyr::mutate(Count = rep(1, each = nrow(.)),
                BasalArea = 0.005454*DIA^2,
                forest = "all_plots") %>%
  dplyr::select(-DIA) 


# Sum of relative abundance and basal area of species in each plot, multiplied by 100
# Absolute calcs
iv_sum <- iv %>%
  dplyr::group_by(PK, PlantName_overstory) %>%
  dplyr::summarise(abs_density = n(),
                   abs_dominance = sum(BasalArea),
                   presence = 1) %>%
  dplyr::ungroup()
# Relative calcs
iv_rel <- iv_sum %>%
  dplyr::group_by(PK) %>%
  dplyr::mutate(rel_density = (abs_density/sum(abs_density))*100,
                rel_dominance = (abs_dominance/sum(abs_dominance))*100,
                IVI = rel_density + rel_dominance) %>%
  dplyr::ungroup() %>%
  dplyr::select(PK, PlantName_overstory, IVI) %>%
  dplyr::filter(!PlantName_overstory %in% c("2TB", "2TE", "2TREE")) 

iv_wide <- tidyr::pivot_wider(iv_rel, names_from = PlantName_overstory, values_from = IVI, values_fill = 0)
# Specify IV in column names
names(iv_wide)
colnames(iv_wide)[2:87] <- paste0(colnames(iv_wide)[2:87], "_IV")



# Pull out damage codes; look for EAB
# AGENTCD 10 == insect damage
# DAMAGE_AGENT_CD 15087 == emerald ash borer
pests <- trees %>%
  dplyr::select(PLOT, INVYR, CONDID, STATUSCD, AGENTCD, DAMAGE_AGENT_CD1, DAMAGE_AGENT_CD2, DAMAGE_AGENT_CD3) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE) %>%
  tidyr::unite(col = "PK", c("PlotYear", "CONDID"), sep = "_", remove = FALSE) %>%
  dplyr::filter(AGENTCD == 10 | DAMAGE_AGENT_CD1 == 15087 | 
                  DAMAGE_AGENT_CD2 == 15087 | DAMAGE_AGENT_CD3 == 15087)







# Join all into analysis table
analysis.table <- nvcs %>%
  dplyr::left_join(forest_type) %>%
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
  dplyr::left_join(iv_wide) %>%
  dplyr::left_join(snags) 

# Replace NA with 0 for species columns
names(analysis.table)
analysis.table <- dplyr::mutate(analysis.table, across(27:146, ~replace_na(., 0)))


write.csv(analysis.table, "CSVs\\FIA_analysistable.csv", row.names = FALSE)



# If we omit all NAs, how many are left?
x <- na.omit(analysis.table)
# Which has the most NA?
which.max(colSums(is.na(analysis.table)))
sort(colSums(is.na(analysis.table)), decreasing = TRUE)
# Soil variables are the most incomplete 