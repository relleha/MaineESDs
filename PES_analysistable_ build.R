# Build an analysis ready table from ingested PES data

library(tidyverse)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\PES")


# Read in tables
horizon <- read.csv("CSVs\\horizon.csv")
obs_sp <- read.csv("CSVs\\obs_sp.csv")
overstory <- read.csv("CSVs\\overstory.csv")
pedon <- read.csv("CSVs\\pedon.csv")
site <- read.csv("CSVs\\site.csv")
site_obs <- read.csv("CSVs\\site_obs.csv")
transects <- read.csv("CSVs\\transects.csv")
understory <- read.csv("CSVs\\understory.csv")
vegplot <- read.csv("CSVs\\vegplot.csv")


# How many plots per site?
table(site_obs$Ecosite_name)
# 10 sites with > 5 plots


# Build soil table
names(pedon)
soil_select <- dplyr::select(pedon, Pedon_ID_PK, Site_Obs_PK, Primary_drainage, Depth_restrict,
                      Particle_size_class)

names(site)
site_select <- dplyr::select(site, Site_ID_PK, Slope, Elevation, Aspect, Landscape_position, Parent_material)

names(site_obs)
site_obs_select <- dplyr::select(site_obs, Site_Obs_PK, Site_ID_PK, Surface_frags, Ecosite_name)

names(vegplot)
vegplot_select <- dplyr::select(vegplot, VegPlot_ID_PK, Site_Obs_PK, Avg_total_canopy_pct)

names(horizon)
horizon_select <- dplyr::select(horizon, Horizon_ID_PK, Pedon_ID_PK = Pedon_ID_FK, Horizon, H_depth_upper, H_depth_lower,
                                Texture, Rock_frags, pH)
# Calculate soil variables for standardized horizons
horizon_select$H_depth_upper_in <- horizon_select$H_depth_upper/2.54 
horizon_select$H_depth_lower_in <- horizon_select$H_depth_lower/2.54 
# Textures by standardized horizons
txt_upper <- horizon_select %>%
  dplyr::filter(H_depth_lower_in < 4.1) %>%
  dplyr::select(Horizon_ID_PK, Pedon_ID_PK, H_depth_upper_in, H_depth_lower_in, Texture, Horizon)
unique(txt_upper$Horizon)
org_text_0_4 <- txt_upper %>%
  dplyr::filter(Horizon %in% c("Oi", "Oe", "O", "Oa", "oa", "oe")) %>%
  dplyr::select(Pedon_ID_PK) %>%
  dplyr::mutate(org_0_4 = TRUE)
unique(txt_upper$Texture)
loamy_text_0_4 <- txt_upper %>%
  dplyr::filter(Texture %in% c("sil", "fsl", "vfsl", "l", "sl")) %>%
  dplyr::select(Pedon_ID_PK) %>%
  dplyr::mutate(loam_0_4 = TRUE)

txt_lower <- horizon_select %>%
  dplyr::filter(H_depth_upper_in > 4 & H_depth_upper_in < 8.1) %>%
  dplyr::select(Horizon_ID_PK, Pedon_ID_PK, H_depth_upper_in, H_depth_lower_in, Texture, Horizon)

names(overstory)
# This table is multiple rows per plot so we will reshape it to a wide table 
# Build saplings
saplings <- overstory %>%
  dplyr::select(VegPlot_ID_PK, PlantName_overstory, Sapling_count) %>%
  tidyr::spread(key = PlantName_overstory, value = Sapling_count) %>%
  dplyr::select(-'<NA>') %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))

colnames(saplings)[2:28] <- paste0(colnames(saplings)[2:28], "_saplings")


# Build trees
trees <- overstory %>%
  dplyr::select(VegPlot_ID_PK, PlantName_overstory, Tree_count_12cm_greater) %>%
  tidyr::spread(key = PlantName_overstory, value = Tree_count_12cm_greater) %>%
  dplyr::select(-'<NA>') %>%
  dplyr::mutate_all(~replace(., is.na(.), 0))

colnames(trees)[2:28] <- paste0(colnames(trees)[2:28], "_trees")
# Join overstory tables
overstory_select <- saplings %>%
  dplyr::left_join(trees)


# Count number of tree IDs
tree_sp_count <- overstory %>%
  dplyr::group_by(PlantName_overstory) %>%
  dplyr::summarise(Count = n()) %>%
  dplyr::rename(PlantName = PlantName_overstory) %>%
  dplyr::left_join(obs_sp)


# Join all select tables
analysis.table <- soil_select %>%
  dplyr::left_join(site_obs_select) %>%
  dplyr::left_join(site_select) %>%
  dplyr::left_join(vegplot_select) %>%
  dplyr::left_join(overstory_select)

# Count NAs in each column
na_counts <- colSums(is.na(analysis.table))
print(na_counts)

# Remove all NAs
analysis.table <- na.omit(analysis.table)

# How many plots per ecosite?
ecosites <- analysis.table %>%
  dplyr::group_by(Ecosite_name) %>%
  dplyr::summarise(Count = n()) %>%
  dplyr::filter(Count > 5)

# Filter for ecosites with > 5 plots
analysis.table <- subset(analysis.table, analysis.table$Ecosite_name %in% ecosites$Ecosite_name)

# Save to csv
# write.csv(analysis.table, "CSVs\\PES_analysistable_plotting.csv", row.names = FALSE)

# Save as separate files for python project
# Convert ecological site names to numbers
ecosites$EcositeNumber <- seq.int(nrow(ecosites))
ecosites_nums <- dplyr::select(ecosites, Ecosite_name, EcositeNumber)

analysis.table <- dplyr::left_join(analysis.table, ecosites_nums)

analysis.table <- analysis.table %>%
  dplyr::mutate(SaplingCount = rowSums(select(., 14:40), na.rm = TRUE)) %>%
  dplyr::mutate(TreeCount = rowSums(select(., 41:67), na.rm = TRUE)) %>%
  dplyr::select(PlotName = Site_Obs_PK, EcositeNumber, SaplingCount, TreeCount,
                AvgCanopyCover = Avg_total_canopy_pct, SoilDepth = Depth_restrict)

# Save to csv
# write.csv(analysis.table, "C:\\Users\\alexandra.heller\\Documents\\DSE 502 Data Science with Python\\Final Project\\PES_analysistable_plotting.csv", row.names = FALSE)


# Check python calcs
names(analysis.table)
summarystats <- analysis.table %>%
  dplyr::select(EcositeNumber:SoilDepth) %>%
  dplyr::group_by(EcositeNumber) %>%
  dplyr::summarise(min_saps = min(SaplingCount),
                   min_trees = min(TreeCount),
                   min_canopy = min(AvgCanopyCover),
                   min_depth = min(SoilDepth),
                   max_saps = max(SaplingCount),
                   max_trees = max(TreeCount),
                   max_can = max(AvgCanopyCover),
                   max_depth = max(SoilDepth),
                   mean_saps = mean(SaplingCount),
                   mean_trees = mean(TreeCount),
                   mean_can = mean(AvgCanopyCover),
                   mean_depth = mean(SoilDepth),
                   med_saps = median(SaplingCount),
                   med_trees = median(TreeCount),
                   med_can = median(AvgCanopyCover),
                   med_depth = median(SoilDepth),
                   StDev_saplings = sd(SaplingCount),
                   StDev_trees = sd(TreeCount),
                   StDev_canopy = sd(AvgCanopyCover),
                   StDev_depth = sd(SoilDepth))


names(summarystats)
saps <- dplyr::select(summarystats, EcositeNumber, min_saps, max_saps, mean_saps, med_saps, StDev_saplings)




  
# As separate tables  
psc <- dplyr::select(analysis.table, PlotName, EcositeNumber, Particle_size_class)

sapling_sum <- analysis.table %>%
  dplyr::mutate(SaplingCount = rowSums(select(., 14:40), na.rm = TRUE)) %>%
  dplyr::select(PlotName = Site_Obs_PK, EcositeNumber, SaplingCount)

tree_sum <- analysis.table %>%
  dplyr::mutate(TreeCount = rowSums(select(., 41:67), na.rm = TRUE)) %>%
  dplyr::select(PlotName = Site_Obs_PK, EcositeNumber, TreeCount)

canopy <- dplyr::select(analysis.table, PlotName = Site_Obs_PK, EcositeNumber, AvgCanopyCover = Avg_total_canopy_pct)

depth <- dplyr::select(analysis.table, PlotName = Site_Obs_PK, EcositeNumber, SoilDepth = Depth_restrict)





# Save to csv
# write.csv(psc, "C:\\Users\\alexandra.heller\\Documents\\DSE 502 Data Science with Python\\Final Project\\psc.csv", row.names = FALSE)
# write.csv(sapling_sum, "C:\\Users\\alexandra.heller\\Documents\\DSE 502 Data Science with Python\\Final Project\\sapling_count.csv", row.names = FALSE)
# write.csv(tree_sum, "C:\\Users\\alexandra.heller\\Documents\\DSE 502 Data Science with Python\\Final Project\\tree_count.csv", row.names = FALSE)
# write.csv(canopy, "C:\\Users\\alexandra.heller\\Documents\\DSE 502 Data Science with Python\\Final Project\\canopy_cover.csv", row.names = FALSE)
# write.csv(depth, "C:\\Users\\alexandra.heller\\Documents\\DSE 502 Data Science with Python\\Final Project\\soil_depth.csv", row.names = FALSE)
# write.csv(ecosites_nums, "C:\\Users\\alexandra.heller\\Documents\\DSE 502 Data Science with Python\\Final Project\\site_labels.csv", row.names = FALSE)
