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


# Read in FIA data assigned to soil series
fia <- read.csv("NRCS\\COMPLETE_summary.csv")

# Join MLRA and ecosite
fia <- tidyr::unite(fia, "MLRA_ecosite", MLRA, EcoSite, sep = "_", remove = FALSE)
fia_by_site <- fia %>%
  dplyr::group_by(MLRA_ecosite) %>%
  dplyr::summarise(Count = n())



################################################################ FIA
# Playing around with FIA data
fia_at <- read.csv("FIA\\CSVs\\FIA_analysistable.csv")


# Join probable ecosite to analysis table
ecosites <- dplyr::select(fia, PLOT, MLRA_ecosite, EcoSite)
# Create plot column for join
fia_at$PLOT <- sub("_.*", "", fia_at$PlotYear)
ecosites$PLOT <- as.factor(ecosites$PLOT)
fia_at$PLOT <- as.factor(fia_at$PLOT)

fia_at <- dplyr::left_join(fia_at, ecosites)



frni <- dplyr::filter(fia_at, FRNI_saplings > 0 | FRNI_trees > 0)

frni <- tidyr::separate_wider_delim(frni, PlotYear, delim = "_", names = c("Place", "Time"))

table(frni$EcoSite)

frni_501 <- dplyr::filter(frni, EcoSite == 501)

ggplot(frni_501, aes(x = Time, y = FRNI_IV, color = Place)) + 
  geom_bump() + 
  geom_point() +
  theme(legend.position = "none") 


