# Looking at FRNI across FIA plots

library(tidyverse)
library(vegan)
library(cluster)
library(randomcoloR)
library(indicspecies)
library(ggplot2)
library(ggbump)



# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\")


# Read in FIA data assigned to soil series by Nick Butler in NRCS office as a remote sensing exercise
fia_nrcs <- read.csv("NRCS\\COMPLETE_summary.csv")

# Join MLRA and ecosite
fia_nrcs <- tidyr::unite(fia_nrcs, "MLRA_ecosite", MLRA, EcoSite, sep = "_", remove = FALSE)
# Count plots within ecosite
fia_by_site <- fia_nrcs %>%
  dplyr::group_by(MLRA_ecosite) %>%
  dplyr::summarise(Count = n())



################################################################ 
# Read in analysis table
fia_at <- read.csv("FIA\\CSVs\\FIA_analysistable.csv")
head(fia_at)

# Join probable ecosite to analysis table
ecosites <- dplyr::select(fia_nrcs, PLOT, MLRA_ecosite, EcoSite) # Create new dataframe with just plot, ecosite, and mlra
# Create place column to join tables
fia_at$PLOT <- sub("_.*", "", fia_at$PlotYear) # Extract plot from PlotYear
ecosites$PLOT <- as.factor(ecosites$PLOT) # Convert to factor
fia_at$PLOT <- as.factor(fia_at$PLOT) # Convert to factor
fia_at <- dplyr::left_join(fia_at, ecosites) # Join ecosites to analysis table


# Subset analysis table for plots that with black ash presence
frni <- dplyr::filter(fia_at, FRNI_saplings > 0 | FRNI_trees > 0)
# Separate PlotYear ID into place and time
frni <- tidyr::separate_wider_delim(frni, PlotYear, delim = "_", names = c("Place", "Time"))
# Look at how many plots in each ecological site have black ash presence
table(frni$EcoSite)
# How many unique places have black ash presence
unique(frni$Place) # 307 plots with > 0 FRNI saps or trees

# Join with understory data
understory_fgs <- read.csv("FIA\\CSVs\\understory_fgs.csv")
understory_sp <- read.csv("FIA\\CSVs\\understory_sp.csv")
str(understory_fgs)
str(understory_sp)
str(frni)

# Adjust data types
understory_fgs$PK <- as.factor(understory_fgs$PK)
understory_sp$PlotYear <- as.factor(understory_sp$PlotYear)
frni$PK <- as.factor(frni$PK)
frni$EcoSite <- as.factor(frni$EcoSite)
# Add PlotYear to FRNI - understory_sp doesn't have a PK field, and join FRNI with understory tables
# Define understory columns so that the NAs created with the leftjoin can be replaced ONLY for understory tables
# where NA is a 0 (absence), but not for frni columns where NA means no data
understory_cols <- setdiff(c(names(understory_fgs), names(understory_sp)), names(frni))
frni <- frni %>%
  tidyr::unite(col = "PlotYear", c("Place", "Time"), sep = "_", remove = FALSE) %>%
  dplyr::left_join(understory_fgs) %>%
  dplyr::left_join(understory_sp) %>%
  dplyr::mutate(dplyr::across(all_of(understory_cols) & where(is.numeric), ~tidyr::replace_na(., 0)))

# Add fuzzed/swapped plot location
plot <- read.csv("FIA\\CSVs\\ME_PLOT.csv")
names(plot)
loc <- plot %>%
  dplyr::select(PLOT, INVYR, LAT, LON) %>%
  tidyr::unite(col = "PlotYear", c("PLOT", "INVYR"), sep = "_", remove = TRUE)

# Join to FRNI table
frni <- dplyr::left_join(frni, loc)
frni <- dplyr::select(frni, PlotYear:ULRU_trees, Snag_count:LON)

# Subset to variables of interest (remove IV columns; remove species with no presence after subsetting for FRNI)
names(frni)
frni <- frni %>%
  dplyr::select(PlotYear:Avg_total_canopy_pct, LAT, LON, MLRA_ecosite, EcoSite, FB:TT, Snag_count, ABBA_saplings:ULRU_trees,
                ABBA:VISO) %>%
  dplyr::select(!(ABBA_saplings:VISO) | where(~ any(. != 0, na.rm = FALSE)))



# Save to csv
write.csv(frni, "FIA\\CSVs\\frni_analysistable.csv", row.names = FALSE)


unique(frni$MLRA_ecosite)






# Parallelling python code

frni_recent <- dplyr::filter(frni, Time == max(Time, na.rm = TRUE))

numeric_sums <- frni_recent %>%
  summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE)))



frni_understory <- subset(understory_sp, understory_sp$PlotYear %in% frni$PlotYear)






frni_501 <- dplyr::filter(frni, EcoSite == 501 & FRNI_IV > 8)

unique(frni_501$Place)

palette_colors <- randomcoloR::distinctColorPalette(22)


frni_501 %>%
  dplyr::filter(FRNI_IV > 8) %>%
  ggplot(aes(x = Time, y = FRNI_IV, color = Place)) + 
  geom_bump(linewidth = 1) + 
  geom_point() +
  scale_color_manual(values = palette_colors) +
  theme(legend.position = "none") 



frni %>%
  dplyr::filter(EcoSite %in% c("302", "304", "301", "501", "502", "503", "507", "702")) %>%
  dplyr::mutate(FRNI_total = FRNI_trees + FRNI_saplings) %>%
  ggplot(aes(x = Time, y = FRNI_total, color = EcoSite)) + 
  geom_bump(linewidth = 1) + 
  geom_point() +
  scale_color_manual(values = palette_colors) +
  theme(legend.position = "none") 



frni %>%
  dplyr::mutate(FRNI_total = FRNI_trees + FRNI_saplings) %>%
  ggplot(aes(x = Time, y = FRNI_total, color = EcoSite, shape = EcoSite)) + 
  geom_point() +
  scale_color_manual(values = palette_colors) +
  theme(legend.position = "none") 


plot_count <- frni %>%
  dplyr::group_by(Place) %>%
  dplyr::summarise(Time_Count = n())
