# Working with data from Jamin's access database

library(tidyverse)
library(RODBC)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\PES")

# Read in data from access database
dta <- RODBC::odbcConnectAccess2007("PES Inventory Data.accdb")
# See data tables
RODBC::sqlTables(dta)

# Pull in data
horizon <- RODBC::sqlFetch(dta, "Horizon")
obs_sp <- RODBC::sqlFetch(dta, "Observed_spp")
overstory <- RODBC::sqlFetch(dta, "Overstory")
pedon <- RODBC::sqlFetch(dta, "Pedon")
site <- RODBC::sqlFetch(dta, "Site")
site_obs <- RODBC::sqlFetch(dta, "Site_observation")
transects <- RODBC::sqlFetch(dta, "Transects")
understory <- RODBC::sqlFetch(dta, "Understory")
vegplot <- RODBC::sqlFetch(dta, "VegPlot")


# Clean horizons table
names(horizon)
horizon <- dplyr::rename(horizon, Redox = '%Redox',
                         Clay_pct = '%Clay', HorizonNotes = Notes)

# Clean obs_sp table
names(obs_sp)
obs_sp <- dplyr::rename(obs_sp, PlantName = Symbol, PlantName_sci = 'Scientific Name with Author',
                        PlantName_common = 'National Common Name', Plant_family = Family)

# Clean overstory table
names(overstory)
overstory <- dplyr::select(overstory, -Natl_plant_name, -Genus, -Species, -Scientific_Name, -'%dead_trees',
                           -'Ave_DBH_trees_>_12cm')
overstory <- dplyr::rename(overstory, Obs_ID_PK = ID, VegPlot_ID_PK = VegPlot_ID_FK, PlantName = Plant_symbol,
                           PlantName_common = Local_name, Plant_FG = Functional_Group, Cov_10m_greater = 'Cov_>10m',
                           Cov_5m_10m = 'Cov_5-10m', Cov_5m_less = 'Cov_<_5m', Sapling_count = '#Saplings', 
                           Snag_count_12cm_greater = '#_snags_>12cm', Tree_count_12cm_greater = '#_live_trees_>12cm')
colnames(overstory)[12:71] <- paste0("DbH_", colnames(overstory)[12:71])

# Clean pedon table 
names(pedon)
pedon <- dplyr::rename(pedon, Site_Obs_PK = Site_Observation_ID_FK, Observer_pedon = Observer,
                       Primary_soil_series = Soil_Series, Primary_series_modifier = Series_modifier, 
                       Primary_series_pct = '%Primary_soil', Primary_drainage = Drainage_primary, Secondary_soil_series = Secondary_soil,
                       Secondary_series_pct = '%Secondary_soil', Secondary_drainage = Drainage_secondary, Restrict_layer = Restrict_kind, 
                       Water_table_depth = Water_table, Pedon_notes = Notes, Soil_order = Order, Soil_suborder = Suborder, Soil_great_group = Great_group,
                       Soil_subgroup = Subgroup, Particle_size_class = 'Particle-size_class')

# Clean site table
names(site)
site <- dplyr::rename(site, Transects_ID_PK = Transects_ID_FK, Slope = '%Slope', DEM_slope = 'DEM_%Slope', Soil_moisture_regime = SMR, Soil_temp_regime = STR, 
                      Landscape_position = Position, Avg_annual_precip = Ave_Ann_Precip, Avg_annual_max_temp = Ave_Ann_MaxTemp, Avg_annual_min_temp = Ave_Ann_MinTemp,
                      Slope_shape_V = Slope_shape_vert, Slope_shape_H = Slope_shape_horiz)

# Clean site_obs table 
names(site_obs)
site_obs <- dplyr::rename(site_obs, Date = Date_of_Observation, Rock_outcrop = '%Rock_outcrop', Surface_frags = '%Surface_frags', Comm_phase_number = Community_phase_number,
                          Comm_phase_name = Community_phase, Site_obs_notes = Notes)

# Clean transects table 
names(transects)
transects <- dplyr::rename(transects, Transect_ID = 'Transect#', Land_ownership_type = Ownership_type, Land_parcel_name = Parcel_name, Land_contact_name = 'Contact name', Land_contact_email = Contact_email,
                           Land_contact_phone = Contact_phone, Land_permission_type = permission type)