# Data exploration across forest inventory datasets

library(tidyverse)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\")

# Read in PES data
# Analysis table
pes_at <- read.csv("PES\\CSVs\\PES_analysistable_plotting.csv")
names(pes_at)
# Individual tables
horizon <- read.csv("CSVs\\horizon.csv")
obs_sp <- read.csv("CSVs\\obs_sp.csv")
overstory <- read.csv("PES\\CSVs\\overstory.csv")
pedon <- read.csv("CSVs\\pedon.csv")
site <- read.csv("CSVs\\site.csv")
site_obs <- read.csv("CSVs\\site_obs.csv")
transects <- read.csv("CSVs\\transects.csv")
understory <- read.csv("CSVs\\understory.csv")
vegplot <- read.csv("CSVs\\vegplot.csv")
