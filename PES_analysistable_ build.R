# Build an analysis ready table from ingested PES data

library(tidyverse)
library(stringr)
library(elevatr)
library(ggplot2)
library(sf)
library(tigris)
library(terra)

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
site_select <- dplyr::select(site, Site_ID_PK, Slope, Landscape_position, Parent_material)

names(site_obs)
site_obs_select <- dplyr::select(site_obs, Site_Obs_PK, Site_ID_PK, Surface_frags, Ecosite_name)

names(vegplot)
vegplot_select <- dplyr::select(vegplot, VegPlot_ID_PK, Site_Obs_PK, Avg_total_canopy_pct)

names(horizon)
horizon_select <- dplyr::select(horizon, Pedon_ID_PK = Pedon_ID_FK, Horizon, H_depth_upper, H_depth_lower,
                                Texture, Rock_frags, pH)


# Calculate elevation and aspect
# Download elevation data
# Pull in state boundaries
us_states <- tigris::states(cb = TRUE)
me <- dplyr::filter(us_states, NAME == "Maine")
ggplot(data = me) + geom_sf()

names(site)
loc <- dplyr::select(site, Site_ID_PK, Easting, Northing)
loc <- na.omit(loc)
# Create spatial layer
loc_proj <- sf::st_as_sf(loc, coords = c("Easting", "Northing"), crs = 26919)
# Check projection
ggplot() + 
  geom_sf(data = me) +
  geom_sf(data = loc_proj)
# Convert to lat/long
loc_proj <- sf::st_transform(loc_proj, crs = "EPSG:4326")
# Check projection
ggplot() + 
  geom_sf(data = me) +
  geom_sf(data = loc_proj)

dem <- elevatr::get_elev_raster(locations = loc_proj, z = 12, clip = "locations")
elev_values <- terra::extract(rast(dem), vect(loc_proj))
elevation <- cbind(loc_proj, elev_values)
elevation <- elevation %>%
  sf::st_drop_geometry() %>%
  dplyr::select(1, 3)
names(elevation)[2] <- "Elevation_m"

# Calculate aspect
aspect_raster <- terra::terrain(dem, opt = "aspect", unit = "degrees")
plot(aspect_raster)
# Extract to points
options(scipen = 999)
aspect_values <- terra::extract(rast(aspect_raster), vect(loc_proj))
aspect_values$aspect <- round(aspect_values$aspect, digits = 1)
aspect <- cbind(loc_proj, aspect_values)
aspect <- aspect %>%
  sf::st_drop_geometry() %>%
  dplyr::select(1, 3)



# Calculate soil variables for standardized horizons
horizon_select$H_depth_upper_in <- horizon_select$H_depth_upper/2.54 
horizon_select$H_depth_lower_in <- horizon_select$H_depth_lower/2.54 
# Textures by standardized horizons (e.g., is sandy texture present in 0-4 inches)
txt_upper <- horizon_select %>%
  dplyr::filter(H_depth_lower_in < 4.1 | H_depth_upper_in == 0) %>%
  dplyr::select(Pedon_ID_PK, H_depth_upper_in, H_depth_lower_in, Texture, Horizon)
unique(txt_upper$Horizon)
txt_upper$Horizon <- tolower(txt_upper$Horizon)
org_text_0_4 <- txt_upper %>%
  dplyr::mutate(org_0_4 = case_when(str_detect(Horizon, '^o') ~ 1, TRUE ~ 0)) %>%
  dplyr::select(Pedon_ID_PK, org_0_4) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::slice_max(org_0_4, n = 1, with_ties = FALSE)
unique(txt_upper$Texture)
loamy_text_0_4 <- txt_upper %>%
  dplyr::mutate(loam_0_4 = ifelse(Texture %in% c("sil", "l", "vfsl", "sl", "fsl"), 1, 0)) %>%
  dplyr::select(Pedon_ID_PK, loam_0_4) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::slice_max(loam_0_4, n = 1, with_ties = FALSE)
# No clay or sand in 0-4 inches
txt_lower <- horizon_select %>%
  dplyr::filter(H_depth_upper_in > 3.9) %>%
  dplyr::select(Pedon_ID_PK, H_depth_upper_in, H_depth_lower_in, Texture, Horizon)
txt_lower$Horizon <- tolower(txt_lower$Horizon)
org_text_4_8 <- txt_lower %>%
  dplyr::mutate(org_4_8 = case_when(str_detect(Horizon, '^o') ~ 1, TRUE ~ 0)) %>%
  dplyr::select(Pedon_ID_PK, org_4_8) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::slice_max(org_4_8, n = 1, with_ties = FALSE)
unique(txt_lower$Texture)
loamy_text_4_8 <- txt_lower %>%
  dplyr::mutate(loam_4_8 = ifelse(Texture %in% c("sil", "l", "vfsl", "vsfl", "cosl", "sl", "fsl"), 1, 0)) %>%
  dplyr::filter(H_depth_lower_in < 9) %>%
  dplyr::select(Pedon_ID_PK, loam_4_8) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::slice_max(loam_4_8, n = 1, with_ties = FALSE)
clay_text_4_8 <- txt_lower %>%
  dplyr::mutate(clay_4_8 = ifelse(Texture %in% c("sicl"), 1, 0)) %>%
  dplyr::filter(H_depth_lower_in < 9) %>%
  dplyr::select(Pedon_ID_PK, clay_4_8) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::slice_max(clay_4_8, n = 1, with_ties = FALSE)
sand_text_4_8 <- txt_lower %>%
  dplyr::mutate(sand_4_8 = ifelse(Texture %in% c("lcos", "lfs", "ls", "lvfs", "s", "cos", "fs", "fls"), 1, 0)) %>%
  dplyr::filter(H_depth_lower_in < 9) %>%
  dplyr::select(Pedon_ID_PK, sand_4_8) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::slice_max(sand_4_8, n = 1, with_ties = FALSE)
# Calculate mean pH for standardized depths
ph_upper <- horizon_select %>%
  dplyr::filter(H_depth_lower_in < 4.1 | H_depth_upper_in == 0) %>%
  dplyr::select(Pedon_ID_PK, H_depth_upper_in, H_depth_lower_in, pH) %>%
  dplyr::filter(!(is.na(pH))) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::summarise(mean_ph_0_4 = mean(pH))
ph_lower <- horizon_select %>%
  dplyr::filter(H_depth_upper_in > 3.9) %>%
  dplyr::select(Pedon_ID_PK, H_depth_upper_in, H_depth_lower_in, pH) %>%
  dplyr::filter(!(is.na(pH))) %>%
  dplyr::filter(H_depth_lower_in < 9) %>%
  dplyr::group_by(Pedon_ID_PK) %>%
  dplyr::summarise(mean_ph_4_8 = mean(pH))
# Join horizon tables
horizon_join <- org_text_0_4 %>%
  dplyr::left_join(org_text_4_8) %>%
  dplyr::left_join(loamy_text_0_4) %>%
  dplyr::left_join(loamy_text_4_8) %>%
  dplyr::left_join(sand_text_4_8) %>%
  dplyr::left_join(clay_text_4_8) %>%
  dplyr::left_join(ph_upper) %>%
  dplyr::left_join(ph_lower)
# Replace NAs with 0
horizon_join <- horizon_join %>% 
  dplyr::mutate(across(where(is.numeric), ~replace_na(.x, 0)))




# Build overstory tables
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


# Build snags
snags <- overstory %>%
  dplyr::select(VegPlot_ID_PK, Snag_count_12cm_greater) %>%
  dplyr::group_by(VegPlot_ID_PK) %>%
  dplyr::summarise(TotalSnags = sum(Snag_count_12cm_greater))



# Join overstory tables
overstory_select <- saplings %>%
  dplyr::left_join(trees) %>%
  dplyr::left_join(snags)


# Count number of tree IDs
tree_sp_count <- overstory %>%
  dplyr::group_by(PlantName_overstory) %>%
  dplyr::summarise(Count = n()) %>%
  dplyr::rename(PlantName = PlantName_overstory) %>%
  dplyr::left_join(obs_sp)


# Join all select tables
analysis.table <- soil_select %>%
  dplyr::left_join(horizon_join) %>%
  dplyr::left_join(site_obs_select) %>%
  dplyr::left_join(site_select) %>%
  dplyr::left_join(vegplot_select) %>%
  dplyr::left_join(overstory_select)%>%
  dplyr::left_join(aspect) %>%
  dplyr::left_join(elevation)
# Reorder variables
names(analysis.table)
analysis.table <- dplyr::select(analysis.table, Site_Obs_PK, Site_ID_PK, Pedon_ID_PK, Ecosite_name, Elevation_m, 
                                Aspect = aspect, Slope, Landscape_position, Parent_material,
                                Primary_drainage:mean_ph_4_8, Surface_frags, Avg_total_canopy_pct:TotalSnags)


# Count NAs in each column
na_counts <- colSums(is.na(analysis.table))
print(na_counts)




# Remove all NAs
# analysis.table <- na.omit(analysis.table)

# How many plots per ecosite?
ecosites <- analysis.table %>%
  dplyr::group_by(Ecosite_name) %>%
  dplyr::summarise(Count = n()) 

# Save to csv
write.csv(analysis.table, "CSVs\\PES_analysistable.csv", row.names = FALSE)


# Calculate tree/sapling numbers as relative abundance
pes_at <- read.csv("CSVS\\PES_analysistable.csv")
names(pes_at)
pes_at <- pes_at %>%
  dplyr::mutate(TotalSaplings = rowSums(across(c(23:49))),
                TotalTrees= rowSums(across(c(50:76))))

sap_abundance <- dplyr::select(pes_at, Site_ID_PK, ABBA_saplings:ULAM_saplings, TotalSaplings)

sap_abundance <- sap_abundance
for (i in 2:(ncol(sap_abundance) - 1)) {
  sap_abundance[i] <- (sap_abundance[i] / sap_abundance$TotalSaplings) * 100
}
# Check that rowsums = 100
sap_abundance$rowsum <- rowSums(sap_abundance[, 2:28])
sap_abundance <- dplyr::select(sap_abundance, -rowsum)
# Modify column names
colnames(sap_abundance)[2:28] <- paste0(colnames(sap_abundance)[2:28], "_RA")




tree_abundance <- dplyr::select(pes_at, Site_ID_PK, ABBA_trees:ULAM_trees, TotalTrees)


for (i in 2:(ncol(tree_abundance) - 1)) {
  tree_abundance[i] <- (tree_abundance[i] / tree_abundance$TotalTrees) * 100
}
# Check that rowsums = 100
tree_abundance$rowsum <- rowSums(tree_abundance[, 2:28])
tree_abundance <- dplyr::select(tree_abundance, -rowsum)
# Modify column names
colnames(tree_abundance)[2:28] <- paste0(colnames(tree_abundance)[2:28], "_RA")


# Join to analysis table
pes_at <- pes_at %>%
  dplyr::left_join(sap_abundance) %>%
  dplyr::left_join(tree_abundance)


# Save to csv
write.csv(pes_at, "CSVs\\PES_analysistable.csv", row.names = FALSE)
