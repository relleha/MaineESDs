# Data exploration across forest inventory datasets

library(tidyverse)

# Set wd to data folder
setwd("C:\\Users\\alexandra.heller\\Documents\\ESDs\\Data\\")

# Read in PES data
# Analysis table
pes_at <- read.csv("PES\\CSVs\\PES_analysistable_plotting.csv")
names(pes_at)
# Individual tables
horizon <- read.csv("PES\\CSVs\\horizon.csv")
obs_sp <- read.csv("PES\\CSVs\\obs_sp.csv")
overstory <- read.csv("PES\\CSVs\\overstory.csv")
pedon <- read.csv("PES\\CSVs\\pedon.csv")
site <- read.csv("PES\\CSVs\\site.csv")
site_obs <- read.csv("PES\\CSVs\\site_obs.csv")
transects <- read.csv("PES\\CSVs\\transects.csv")
understory <- read.csv("PES\\CSVs\\understory.csv")
vegplot <- read.csv("PES\\CSVs\\vegplot.csv")
