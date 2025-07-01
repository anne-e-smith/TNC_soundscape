library(ggplot2)
library(tidyverse)
library(lubridate)
library(here)
library(dplyr)
library(car)
library(patchwork)
library(ggpubr)
library(rstatix)

#load data
CVOW01Dist <- read.csv(here("_data/CVOW01DistMonopiles.csv "), header = TRUE)
CVOW25Dist <- read.csv(here("_data/CVOW25DistMonopiles.csv "), header = TRUE)
PWNVA01Dist <- read.csv(here("_data/PWNVA01DistMonopiles.csv "), header = TRUE)

#rename columns
CVOW01Dist <- CVOW01Dist %>% 
  rename(
    site = IN_FID,
    monopile_name = WTG_ID,
    distance_km = NEAR_DIST
  )
CVOW25Dist <- CVOW25Dist %>% 
  rename(
    site = IN_FID,
    monopile_name = WTG_ID,
    distance_km = NEAR_DIST
  )
PWNVA01Dist <- PWNVA01Dist %>% 
  rename(
    site = IN_FID,
    monopile_name = WTG_ID,
    distance_km = NEAR_DIST
  )

CVOW01Dist$site <- "CVOW01"
CVOW25Dist$site <- "CVOW25"
PWNVA01Dist$site <- "PWNVA01"

#combine all recorders & filter out not relevant data
PileDist <- CVOW01Dist %>%
  full_join(CVOW25Dist)%>%
  full_join(PWNVA01Dist)
PileDist <- subset(PileDist, select = c(site, distance_km, NEAR_RANK, Longitude, Latitude, monopile_name, Fishkill))

#correct units
PileDist <- PileDist %>%
  mutate(distance_km = distance_km/1000)

write.csv(PileDist, "MonopileDistances.csv")


