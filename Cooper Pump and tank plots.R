library(dplyr)
library(stringr)
library(plotly)

tank<-read.csv("Cooper well pumping/HQ Tanks Water Tank 20250401-20251010.csv")
colnames(tank)<-c("DateTime","wl_in","vol_gal")
tank$DateTime<-as.POSIXct(tank$DateTime,format="%Y-%m-%d %H:%M:%S")
tank<-tank[ tank$DateTime<"2025-05-12 08:00:00"& tank$DateTime>"2025-04-25",]
ggplot(tank)+geom_line(aes(x=DateTime,y=vol_gal))+theme_bw()

Pumplog<-read.csv("Cooper well pumping/Cooper Well Activity Log.csv")
Pumplog <- Pumplog %>% filter(!grepl("request", Message, ignore.case = TRUE))
Pumplog <- Pumplog %>% filter(!grepl("settings", Message, ignore.case = TRUE))

Pumplog <- Pumplog %>%
  mutate(status = case_when(
    str_detect(Message, " on ") ~ "on",
    str_detect(Message, " off ") ~ "off",
    TRUE ~ "na"
  ))

colnames(Pumplog)<-c("DateTime","Message","pct","status")
Pumplog$DateTime<-as.POSIXct(Pumplog$DateTime,format="%m/%d/%Y %H:%M")
Pumplog<-Pumplog[ Pumplog$DateTime<"2025-05-12 08:00:00"& Pumplog$DateTime>"2025-04-25",]
Pumplog<-merge(Pumplog,tank,by="DateTime",all.x=TRUE,all.y=FALSE)


g<-ggplot(tank)+geom_line(aes(x=DateTime,y=vol_gal))+theme_bw()+
  geom_point(data = subset(Pumplog, status == "off"),
             aes(x = DateTime, y = 10000),
             color = "red", size = 3, shape = 19)+
  geom_point(data = subset(Pumplog, status == "on"),
             aes(x = DateTime, y = 7000),
             color = "green", size = 3, shape = 19)

ggplotly(g)
