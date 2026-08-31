# Data exploration across forest inventory datasets

library(tidyverse)
library(vegan)
library(cluster)
library(randomcoloR)
library(indicspecies)


# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\")


# Read in FIA data assigned to soil series
fia <- read.csv("NRCS\\COMPLETE_summary.csv")

# Summarize by MLRA, ecosite
table(fia$MLRA)
# 1 outlier in 142 (north of Adirondacks in NY/VT)
# 50 outliers in 144A (south of Adirondacks in NY and across NY states, including southern coastal Maine up to Portland)

# Join MLRA and ecosite
fia <- tidyr::unite(fia, "MLRA_ecosite", MLRA, EcoSite, sep = "_", remove = FALSE)
fia_by_site <- fia %>%
  dplyr::group_by(MLRA_ecosite) %>%
  dplyr::summarise(Count = n())

# Read in full list of ecosites
site_names <- read.csv("ESD_name_crosswalk.csv")
# Pull MLRA/site number
site_names$MLRA <- substr(site_names$id, 2, 5)
site_names$MLRA <- gsub("X", "", site_names$MLRA)
site_names$site <- substr(site_names$id, 7, 9)
site_names$site <- sub("^0", "", site_names$site)
site_names <- tidyr::unite(site_names, "MLRA_ecosite", MLRA, site, sep = "_")

site_count <- fia_by_site %>%
  dplyr::filter(MLRA_ecosite != "_") %>%
  dplyr::left_join(site_names) %>%
  dplyr::select(-PESname)





# Read in PES data
# Analysis table
pes_at <- read.csv("PES\\CSVs\\PES_analysistable.csv")


# Read in Maine ESD keys
key143 <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\SiteKeyOutput_MLRA143X.csv")
key144 <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\SiteKeyOutput_MLRA144B.csv")
key146 <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\SiteKeyOutput_MLRA146X.csv")
sitenames <- read.csv("C:\\Users\\alexandra.heller\\Documents\\ESDKeysWorking-main\\Maine keys\\maineESDs.csv")

# Check soil vars present in keys
masterkey <- rbind(key143, key144)
masterkey <- rbind(masterkey, key144)
unique(masterkey$Property)
names(masterkey)
sitenames <- dplyr::select(sitenames, siteid = id, name)
masterkey <- dplyr::left_join(masterkey, sitenames)
names(masterkey)
masterkey <- dplyr::select(masterkey, siteid, name, Property, representativeLow, representativeHigh)

# Unique landforms
landforms <- masterkey %>%
  dplyr::filter(Property == "Landform" | Property == "DrainageClass" | Property == "FloodingFrequency" | Property == "PondingFrequency")




table(pes_at$Ecosite_name)
# Try some cluster analysis
# First remove as many NAs as possible
sort(colSums(is.na(pes_at)), decreasing = TRUE)
names(pes_at)
pes_at <- dplyr::select(pes_at, -Ecosite_name, -Surface_frags) 
pes_at <- dplyr::select(pes_at, Site_Obs_PK:TotalTrees) 
pes_at <- na.omit(pes_at)
# Build vegetation bray-curtis matrix
names(pes_at)
veg <- pes_at %>%
  dplyr::select(Avg_total_canopy_pct:TotalSnags)
# Remove NA values
veg <- na.omit(veg)
# Remove columns with colsum of 0
veg <- veg %>%
  dplyr::select(where(~ !all(. == 0)))
# Convert to bray-curtis dissimilarity matrix
veg.dist <- vegan::vegdist(veg, method = "bray", binary = FALSE)
# Run a PCoA on tree indicators
vegPCA <- cmdscale(veg.dist, eig = TRUE, k = 2)
# Extract site scores
scores <- as.data.frame(vegPCA$points)
colnames(scores) <- c("Axis1", "Axis2")
# View ordination
vegan::ordiplot(vegPCA, type = "text")
# Look at functional group correlation with ordination axes and plot over ordination
fit <- vegan::envfit(vegPCA, veg, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "red")
# Groups of species differentiated along axes: PIRU + PIMA + ALIN (typo, likely an alder sp), low total canopy cover
# THOC2 + PIRU + FRNI, low total canopy cover
# ABBA + ACRU
# FAGR + ACSA2
# ACPE, high total canopy cover
# Color by env vars
pes_at <- dplyr::mutate(pes_at, Ecosite_name = ifelse(is.na(Ecosite_name), "Unknown", Ecosite_name))
vegan::ordiplot(vegPCA, type = "none")
ecosites <-as.factor(pes_at$Ecosite_name)
pscs <- as.factor(pes_at$Particle_size_class)
dc <- as.factor(pes_at$Primary_drainage)
unique(pes_at$Primary_drainage)
palette_colors <- randomcoloR::distinctColorPalette(7)
palette_colors <- palette_colors[1:length(levels(dc))]
point_colors <- palette_colors[dc]
plot(scores$Axis1, scores$Axis2, type = "none")
points(scores$Axis1, scores$Axis2, col = point_colors, pch = 16, cex = 1.2)
plot.new()
legend("center", legend = levels(dc), col = palette_colors, pch = 16, bty = "n",
       pt.cex = 1, cex = 0.5)



# Indicator species analysis
colSums(veg)
indveg <- dplyr::select(veg, -Avg_total_canopy_pct, -TotalSnags)
indval <- indicspecies::multipatt(veg.dist, ecosites, control = how(nperm = 999), duleg = TRUE)
summary(indval)



# Look at environmental variable correlation with ordination axes
# First, create a matrix of environmental variables
names(pes_at)
env <- dplyr::select(pes_at, Elevation_m:Surface_frags)
ordiplot(vegPCA, type = "text")
fit <- envfit(vegPCA, env, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.01, col = "blue")
# Too messy to see anything really


# Test cluster number metrics
library(labdsv)
fg.KM.cascade <- vegan::cascadeKM(veg.dist, inf.gr = 3, sup.gr = 20, iter = 100, criterion = "ssi")
plot(fg.KM.cascade, sortg = TRUE) # 17 or 10
library(NbClust)
NbClust::NbClust(veg, diss = veg.dist, distance = NULL, min.nc = 3, max.nc = 20, method = "kmeans", index = "ch")
par(mfrow=c(1,1))
# Fails when index set to all
# Silhouette index: 6
# Dunn index: 8

# Fuzzy clustering
# Start with number of clusters indicated by cluster metrics (k)
# Adjust fuzziness/crispness with membership exponent approaching 2 for fuzzier classification
veg.fanny <- cluster::fanny(veg.dist, k = 7, memb.exp = 1.2, maxit = 1000, keep.diss = TRUE)
# Display's Dunn's partition coefficient (low coeff = very fuzzy, near 1 = crisp)
veg.fanny$coeff
# Build a dataframe of membership values
fanny.mems <- as.data.frame(veg.fanny$membership)
fanny.mems <- fanny.mems %>%
  mutate_if(is.numeric, round, digits = 3)
# Ordination of clusters
cluster::clusplot(veg.fanny, lines = 0, labels = 3, plotchar = FALSE, col.text = "black", cex.text = 0.9)
# Or, with ordiplot
colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4")
# Ordinate
ordiplot(vegPCA, main = "Fuzzy Clusters - Plant Abundance")
stars(veg.fanny$membership, locatio = vegPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.12, 
      col.segments = colors)
ordihull(vegPCA, veg.fanny$clustering, col = "black")
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
# Vectors
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "blue")












# Playing around with FIA data
fia_at <- read.csv("FIA\\CSVs\\FIA_analysistable.csv")

# Try some cluster analysis
# First remove as many NAs as possible
which.max(colSums(is.na(fia_at)))
sort(colSums(is.na(fia_at)))
# Try doing only most recent year for each plot
fia_latest <- dplyr::mutate(fia_at, Plot = str_extract(Site_ID_PK, "^[^_]+"))
fia_latest$Year <- as.integer(fia_latest$Year)
fia_latest <- fia_latest %>%
  dplyr::slice_max(order_by = Year, by = Plot)
sort(colSums(is.na(fia_latest)))

fia_latest <- dplyr::select(fia_latest, -Depth_restrict, -clay_0_4, -org_0_4, -loam_0_4, -sand_0_4, -loam_4_8, -org_4_8,
                            -clay_4_8, -sand_4_8, -AvgFrags0_4)
fia_latest <- na.omit(fia_latest)
# Split by site type
unique(fia_at$Landform_type)
mesic <- dplyr::filter(fia_latest, Landform_type == "mesic")
xeric <- dplyr::filter(fia_at, Landform_type == "xeric")
hydric <- dplyr::filter(fia_at, Landform_type == "hydric")
# Most are mesic, hydric > xeric



# Choose plots that have soil vars
fia_complete <- na.omit(fia_at)
table(fia_complete$macrogroup_code)
table(fia_complete$Landform_type)
table(fia_complete$Landform)



# Build vegetation bray-curtis matrix
veg <- fia_complete %>%
  dplyr::select(ABBA_saplings_RA:ULRU_trees_RA, Snag_count)
# Remove NA values
veg <- na.omit(veg)
# Convert to bray-curtis dissimilarity matrix
veg.dist <- vegan::vegdist(veg, method = "bray", binary = FALSE)
# Run a PCoA on tree indicators
vegPCA <- cmdscale(veg.dist, eig = TRUE, k = 2)
# Extract site scores
scores <- as.data.frame(vegPCA$points)
colnames(scores) <- c("Axis1", "Axis2")
# View ordination
vegan::ordiplot(vegPCA, type = "text")
# Look at functional group correlation with ordination axes and plot over ordination
fit <- vegan::envfit(vegPCA, veg, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "red")
# Color by ecological sites
vegan::ordiplot(vegPCA, type = "none")
landform <-as.factor(fia_complete$Landform)
palette_colors <- randomcoloR::distinctColorPalette(8)
palette_colors <- palette_colors[1:length(levels(landform))]
point_colors <- palette_colors[landform]
plot(scores$Axis1, scores$Axis2, type = "none")
points(scores$Axis1, scores$Axis2, col = point_colors, pch = 16, cex = 1.2)
plot.new()
legend("center", legend = levels(landform), col = palette_colors, pch = 16, bty = "n",
       pt.cex = 1, cex = 0.5)
plot(fit, p.max = 0.05, col = "red")
# Env vars
names(fia_complete)
env <- dplyr::select(fia_complete, Elevation_m:Slope, Landform:clay_4_8)
ordiplot(vegPCA, type = "text")
fit <- envfit(vegPCA, env, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.01, col = "blue")

# Test cluster number metrics
library(labdsv)
fg.KM.cascade <- vegan::cascadeKM(veg.dist, inf.gr = 3, sup.gr = 20, iter = 100, criterion = "ssi")
plot(fg.KM.cascade, sortg = TRUE) # 12
library(NbClust)
NbClust::NbClust(data = veg, diss = veg.dist, distance = NULL, min.nc = 3, max.nc = 20, method = "kmeans", index = "silhouette")
par(mfrow=c(1,1))
# Silhouette

# Fuzzy clustering
# Start with number of clusters indicated by cluster metrics (k)
# Adjust fuzziness/crispness with membership exponent approaching 2 for fuzzier classification
veg.fanny <- cluster::fanny(veg.dist, k = 3, memb.exp = 1.2, maxit = 1000, keep.diss = TRUE)
# Display's Dunn's partition coefficient (low coeff = very fuzzy, near 1 = crisp)
veg.fanny$coeff
# Build a dataframe of membership values
fanny.mems <- as.data.frame(veg.fanny$membership)
fanny.mems <- fanny.mems %>%
  mutate_if(is.numeric, round, digits = 3)
# Ordination of clusters
cluster::clusplot(veg.fanny, lines = 0, labels = 3, plotchar = FALSE, col.text = "black", cex.text = 0.9)
# Or, with ordiplot
colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4")
# Ordinate
coords <- as.data.frame(vegPCA$points)
colnames(coords) <- c("PCoA1", "PCoA2")
ordiplot(vegPCA, main = "Fuzzy Clusters - Plant Abundance")
stars(veg.fanny$membership, locations = coords, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.12, 
      col.segments = colors)
ordihull(vegPCA, veg.fanny$clustering, col = "black")
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
# Vectors
fit <- envfit(vegPCA, veg, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "blue")






