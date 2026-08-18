library(ggplot2)
library(ggalt)
library(readxl)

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

