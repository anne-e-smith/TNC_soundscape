library(ggplot2)
library(ggalt)
library(readxl)
library(PAMscapes)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(here)
library(dplyr)
library(car)
library(patchwork)
library(ggpubr)
library(rstatix)
library(PAMmisc)
library(dunn.test)
library(smplot2)
library(scales)
library(ggpmisc)
library(paletteer)

#devtools::install_github("hrbrmstr/ggalt")
# Read in spreadsheet with deployment dates 

Deployment_data <- read.csv("_data/ICES_data/Deployment_timeline.csv")
Deployment_data$SITE_NAME = factor(Deployment_data$SITE_NAME,
                           levels= c("COX01", "NS05", "South Fork", "Vineyard Wind", "Revolution Wind", "CVOW01", "CB02", "CVOW"),
                           labels= c("SNE A", "SNE B", "SNE WEA 1", "SNE WEA 2", "SNE WEA 3", "Mid-Atl A", "Mid-Atl B", "Mid-Atl WEA 1"))
Deployment_data$REGION <- factor(Deployment_data$REGION, levels = c("SNE", "Mid-Atl"))
Status_order <- c("SUCCESS", "ERROR", "NOT RECOVERED", "Pile Driving")

# plot - used by Annie
deployment_timelines <- ggplot(Deployment_data, aes(y= SITE_NAME)) +
  geom_dumbbell(size=3,
                aes(x = as.Date(START_USABLE_DATE_UTC, format = "%m/%d/%Y"),
                    xend = as.Date(END_USABLE_DATE_UTC, format = "%m/%d/%Y"), 
                    colour = factor(Status, level = Status_order)))+
  scale_color_manual(name = "", values = c("SUCCESS" = "#abd9e9",
                                           "Pile Driving" ="#F5AF4d",
                                           "ERROR"= "#CC0000",
                                           "NOT RECOVERED" = "darkgrey")) +
  
  ylab("") + xlab("DEPLOYMENT PERIOD (Month/Year)") + 
  ggtitle("Deployments and Pile Driving")+
  scale_x_date (date_breaks = "5 months", date_labels = "%m/%Y")+
  scale_y_discrete(limits=rev)+
  theme(axis.text = element_text(size = 12), # format axis font 
        axis.title.x = element_text(size = 12, face = "bold"),
        axis.title.y = element_text(size = 12, face = "bold"),
        text = element_text(size=12), 
        panel.background = element_blank(), 
        axis.line = element_line(colour = "black"),
        legend.text=element_text(size=12)) 

plot(deployment_timelines)


#overlaid plot
CB02_202206 <- format(seq(ymd_hms("2022-06-10 00:00:00"), ymd_hms("2022-12-27 23:00:00"), by = "1 day"))
CB02_202206 <- data.frame(UTC= CB02_202206)
CB02_202303 <- format(seq(ymd_hms("2023-03-20 00:00:00"), ymd_hms("2023-06-07 23:00:00"), by = "1 day"))
CB02_202303 <- data.frame(UTC= CB02_202303)
CB02_202306 <- format(seq(ymd_hms("2023-06-07 00:00:00"), ymd_hms("2023-11-24 23:00:00"), by = "1 day"))
CB02_202306 <- data.frame(UTC= CB02_202306)
CB02_202311 <- format(seq(ymd_hms("2023-11-24 00:00:00"), ymd_hms("2024-05-22 23:00:00"), by = "1 day"))
CB02_202311 <- data.frame(UTC= CB02_202311)
CB02_202405 <- format(seq(ymd_hms("2024-05-22 00:00:00"), ymd_hms("2024-11-08 23:00:00"), by = "1 day"))
CB02_202405 <- data.frame(UTC= CB02_202405)
CB02_202411 <- format(seq(ymd_hms("2024-11-08 00:00:00"), ymd_hms("2025-04-23 23:00:00"), by = "1 day"))
CB02_202411 <- data.frame(UTC= CB02_202411)
CB02_full <- CB02_202206 %>%
  full_join(CB02_202303) %>%
  full_join(CB02_202306)%>%
  full_join(CB02_202311)%>%
  full_join(CB02_202405) %>%
  full_join(CB02_202411)
CB02_full$Region <- "Mid-Atl"
CB02_full$site <- "Mid-Atl B"
CB02_full$CB02 <- "1"

CVOW01_202402 <- format(seq(ymd_hms("2024-02-04 00:00:00"), ymd_hms("2024-04-19 23:00:00"), by = "1 day"))
CVOW01_202402 <- data.frame(UTC= CVOW01_202402)
CVOW01_202406 <- format(seq(ymd_hms("2024-06-04 00:00:00"), ymd_hms("2024-10-06 23:00:00"), by = "1 day"))
CVOW01_202406 <- data.frame(UTC= CVOW01_202406)
CVOW01_202502 <- format(seq(ymd_hms("2025-02-25 00:00:00"), ymd_hms("2025-07-30 23:00:00"), by = "1 day"))
CVOW01_202502 <- data.frame(UTC= CVOW01_202502)
CVOW01_202507 <- format(seq(ymd_hms("2025-07-30 00:00:00"), ymd_hms("2026-01-13 23:00:00"), by = "1 day"))
CVOW01_202507 <- data.frame(UTC= CVOW01_202507)
CVOW01_full <- CVOW01_202402 %>%
  full_join(CVOW01_202406) %>%
  full_join(CVOW01_202502) %>%
  full_join(CVOW01_202507)
CVOW01_full$Region <- "Mid-Atl"
CVOW01_full$site <- "Mid-Atl A"
CVOW01_full$CVOW01 <- "1"

NS05_202211 <- format(seq(ymd_hms("2022-11-19 00:00:00"), ymd_hms("2023-03-25 23:00:00"), by = "1 day"))
NS05_202211 <- data.frame(UTC= NS05_202211)
NS05_202304 <- format(seq(ymd_hms("2023-04-13 00:00:00"), ymd_hms("2023-09-07 23:00:00"), by = "1 day"))
NS05_202304 <- data.frame(UTC= NS05_202304)
NS05_202309 <- format(seq(ymd_hms("2023-09-07 00:00:00"), ymd_hms("2024-01-31 23:00:00"), by = "1 day"))
NS05_202309 <- data.frame(UTC= NS05_202309)
NS05_202401 <- format(seq(ymd_hms("2024-01-31 00:00:00"), ymd_hms("2024-07-14 23:00:00"), by = "1 day"))
NS05_202401 <- data.frame(UTC= NS05_202401)
NS05_202412 <- format(seq(ymd_hms("2024-12-16 00:00:00"), ymd_hms("2025-05-08 23:00:00"), by = "1 day"))
NS05_202412 <- data.frame(UTC= NS05_202412)
NS05_202505<- format(seq(ymd_hms("2025-05-08 00:00:00"), ymd_hms("2025-10-08 23:00:00"), by = "1 day"))
NS05_202505 <- data.frame(UTC= NS05_202505)
NS05_202510 <- format(seq(ymd_hms("2025-10-08 00:00:00"), ymd_hms("2026-03-11 23:00:00"), by = "1 day"))
NS05_202510 <- data.frame(UTC= NS05_202510)
NS05_full <- NS05_202211 %>%
  full_join(NS05_202304)%>%
  full_join(NS05_202309) %>%
  full_join(NS05_202401) %>%
  full_join(NS05_202412) %>%
  full_join(NS05_202505)%>%
  full_join(NS05_202510)
NS05_full$Region <- "SNE"
NS05_full$site <- "SNE B"
NS05_full$NS05 <- "1"

COX01_202211 <- format(seq(ymd_hms("2022-11-19 00:00:00"), ymd_hms("2023-03-25 23:00:00"), by = "1 day"))
COX01_202211 <- data.frame(UTC= COX01_202211)
COX01_202302 <- format(seq(ymd_hms("2023-02-02 00:00:00"), ymd_hms("2023-04-15 23:00:00"), by = "1 day"))
COX01_202302 <- data.frame(UTC= COX01_202302)
COX01_202304 <- format(seq(ymd_hms("2023-04-15 00:00:00"), ymd_hms("2023-09-08 23:00:00"), by = "1 day"))
COX01_202304 <- data.frame(UTC= COX01_202304)
COX01_202309 <- format(seq(ymd_hms("2023-09-08 00:00:00"), ymd_hms("2024-01-26 23:00:00"), by = "1 day"))
COX01_202309 <- data.frame(UTC= COX01_202309)
COX01_202402 <- format(seq(ymd_hms("2024-02-03 00:00:00"), ymd_hms("2024-06-25 23:00:00"), by = "1 day"))
COX01_202402 <- data.frame(UTC= COX01_202402)
COX01_202407<- format(seq(ymd_hms("2024-07-10 00:00:00"), ymd_hms("2024-12-03 23:00:00"), by = "1 day"))
COX01_202407 <- data.frame(UTC= COX01_202407)
COX01_202412 <- format(seq(ymd_hms("2024-12-03 00:00:00"), ymd_hms("2025-05-05 23:00:00"), by = "1 day"))
COX01_202412 <- data.frame(UTC= COX01_202412)
COX01_202510 <- format(seq(ymd_hms("2025-10-07 00:00:00"), ymd_hms("2026-03-24 23:00:00"), by = "1 day"))
COX01_202510 <- data.frame(UTC= COX01_202510)
COX01_full <- COX01_202211 %>%
  full_join(COX01_202302)%>%
  full_join(COX01_202304)%>%
  full_join(COX01_202309) %>%
  full_join(COX01_202402) %>%
  full_join(COX01_202407) %>%
  full_join(COX01_202412) %>%
  full_join(COX01_202510)
COX01_full$Region <- "SNE"
COX01_full$site <- "SNE A"
COX01_full$COX01 <- "1"

SF_full <- format(seq(ymd_hms("2023-06-19 00:00:00"), ymd_hms("2023-08-07 23:00:00"), by = "1 day"))
SF_full <- data.frame(UTC= SF_full)
SF_full$SF <- "1"
SF_full$Region <- "SNE"
VW_full <- format(seq(ymd_hms("2023-06-06 00:00:00"), ymd_hms("2023-12-28 23:00:00"), by = "1 day"))
VW_full <- data.frame(UTC= VW_full)
VW_full$VW <- "1"
VW_full$Region <- "SNE"
RW1_full <- format(seq(ymd_hms("2024-05-10 00:00:00"), ymd_hms("2024-10-21 23:00:00"), by = "1 day"))
RW1_full <- data.frame(UTC= RW1_full)
RW1_full$RW1 <- "1"
RW1_full$Region <- "SNE"
RW2_full <- format(seq(ymd_hms("2025-05-01 00:00:00"), ymd_hms("2025-08-14 23:00:00"), by = "1 day"))
RW2_full <- data.frame(UTC= RW2_full)
RW2_full$RW2 <- "1"
RW2_full$Region <- "SNE"
SR_full <- format(seq(ymd_hms("2025-06-04 00:00:00"), ymd_hms("2025-10-27 23:00:00"), by = "1 day"))
SR_full <- data.frame(UTC= SR_full)
SR_full$SR <- "1"
SR_full$Region <- "SNE"
CVOW1_full <- format(seq(ymd_hms("2024-05-22 00:00:00"), ymd_hms("2024-09-23 23:00:00"), by = "1 day"))
CVOW1_full <- data.frame(UTC= CVOW1_full)
CVOW1_full$CVOW1 <- "1"
CVOW1_full$Region <- "Mid-Atl"
CVOW2_full <- format(seq(ymd_hms("2025-05-02 00:00:00"), ymd_hms("2025-10-07 23:00:00"), by = "1 day"))
CVOW2_full <- data.frame(UTC= CVOW2_full)
CVOW2_full$CVOW2 <- "1"
CVOW2_full$Region <- "Mid-Atl"

complete_timeline <- CB02_full %>%
  full_join(CVOW01_full) %>%
  full_join(NS05_full) %>%
  full_join(COX01_full) %>%
  full_join(SF_full) %>%
  full_join(VW_full) %>%
  full_join(RW1_full) %>%
  full_join(RW2_full) %>%
  full_join(CVOW1_full) %>%
  full_join(CVOW2_full) %>%
  full_join(SR_full)
  

complete_timeline$UTC1 <- as.Date(paste(year(complete_timeline$UTC), month(complete_timeline$UTC), day(complete_timeline$UTC), sep = "-"), format= "%Y-%m-%d")
complete_timeline$COX01 <- as.factor(complete_timeline$COX01)
complete_timeline$NS05 <- as.factor(complete_timeline$NS05)
complete_timeline$CB02 <- as.factor(complete_timeline$CB02)
complete_timeline$CVOW01 <- as.factor(complete_timeline$CVOW01)
complete_timeline$CVOW1 <- as.factor(complete_timeline$CVOW1)
complete_timeline$CVOW2 <- as.factor(complete_timeline$CVOW2)
complete_timeline$SF <- as.factor(complete_timeline$SF)
complete_timeline$VW <- as.factor(complete_timeline$VW)
complete_timeline$RW1 <- as.factor(complete_timeline$RW1)
complete_timeline$RW2 <- as.factor(complete_timeline$RW2)
complete_timeline$SR <- as.factor(complete_timeline$SR)
  
runDetectionExplorer(complete_timeline)
complete_timelineFormatted<- loadDetectionData(x=complete_timeline, source='csv', detectionType='presence', wide=TRUE, 
                  tz='UTC', presenceDuration='1day', extraCols=c('Region', 'site'), 
                  speciesCols=c('CB02', 'CVOW01', 'COX01', 'NS05', 'SF', 'RW1', 'VW', 'RW2', 'CVOW1', 'CVOW2', 'SR'), detectedValues='1')
complete_timelineFormatted$Region <- factor(complete_timelineFormatted$Region, levels = c("SNE", "Mid-Atl"))
#complete_timelineFormatted$species = factor(complete_timelineFormatted$species,
#                                   levels= c("COX01", "NS05", "SF", "VW", "RW1", "Rw2", "CVOW01", "CB02", "CVOW1", "CVOW2"),
 #                                  labels= c("SNE A", "SNE B", "SNE WEA 1", "SNE WEA 2", "SNE WEA 3", "SNE WEA 3", "Mid-Atl A", "Mid-Atl B", "Mid-Atl WEA", "Mid-Atl WEA"))


plotAcousticScene(x=complete_timelineFormatted, by='Region', combineYears=FALSE, freqMap=data.frame(species=c('CB02', 'CVOW1', 'CVOW01', 'CVOW2', 'NS05', 'VW', 'SF', 'RW1', 'RW2', 'SR', 'COX01'), freqMin=c(0, 0, 1.75, 0, 0, 0, 0, 0, 0, 0, 1.75), freqMax=c(1.5, 3.25, 3.25, 3.25, 1.5, 3.25, 3.25, 3.25, 3.25, 3.25, 3.25)), alpha= 0.75)+
theme_bw()+
  ylim(0,3.25)+
  scale_fill_manual(values= c("#998ec3", "#FFAB38","#998ec3",  "#FFAB38","#998ec3","#FFAB38","#FFAB38", "#FFAB38","#FFAB38","#FFAB38","#998ec3" ))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size= 16),
        axis.title= element_text(size= 18),
        axis.text.y= element_blank(),
        axis.title.y= element_blank(),
        axis.ticks.y = element_blank(),
        legend.position= "none",
        strip.text= element_text(size= 16))+
  scale_x_datetime(date_breaks = "3 months", date_labels= "%b-%Y", minor_breaks = NULL)
