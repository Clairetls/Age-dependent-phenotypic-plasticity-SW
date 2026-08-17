library(ggplot2)
library(readxl)
library(car)
library (sjPlot)
library(tidyverse)
library(ggeffects)


# set working direcctory----
# setwd("X:\\01-BackupHD_230626\\Hannah\\MSc students\\Francien\\Analysis for paper\\")
# 
# # read data, and check where the split is ----
# Nests_per_week_with_climwinData0=read.csv("Nests_per_week_with_climwinData.csv")


Nests_per_week_with_climwinData0<-readxl::read_excel('2025_11_25_Nests_per_week_with_climwinData.xlsx')
tail(Nests_per_week_with_climwinData0[Nests_per_week_with_climwinData0$Period=="early",], n=1)$Year


head(Nests_per_week_with_climwinData0)

#omit 2001 and 2020
Nests_per_week_with_climwinData=Nests_per_week_with_climwinData0%>%
  filter(Year!=2001 & Year !=2020)

# check if we now have the correct years
unique(Nests_per_week_with_climwinData$Year)

NpWData=Nests_per_week_with_climwinData
NpWData$NpW<-NpWData$Total_Nests_per_week

View(NpWData)
####################### rain model
rainlm=glm(NpW~ClimwinRain+Period+I(ClimwinRain^2)+
   ClimwinRain*Period+I(ClimwinRain^2)*Period
   , family=Gamma(link="log"), data=NpWData)

#rain graph




mydf=ggpredict(rainlm, terms = c("ClimwinRain[-100:80, by=2]", "Period"))

jpeg(filename ="Results//Rain_prediction.jpg",
     width = 900, height =650)#


p=ggplot(mydf, aes(x = x, y = predicted, colour = group)) +
  scale_fill_discrete(guide="none")+
  geom_line() +
  geom_ribbon( aes(ymin = conf.low, ymax = conf.high, fill = group, color = NULL), alpha = .15, show.legend = F) +
  ylim(0,40) + xlim(-100,51)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_color_manual(values=c('blue','red'))+
  scale_fill_manual(values=c("blue", "red"))+
  geom_point(data=NpWData, aes(x=ClimwinRain, y=NpW, color = Period), inherit.aes = F)+  theme(legend.position="none")+
  scale_color_manual(values = c("early" = "blue",
                                "late"  = "red"), 
                     name = "Time period",
                     labels = c("early" = "Early (1997-2010)","late"  = "Later (2011-2024)")) +
  labs(x = "Rate of change in cumulative rainfall (mm)/week",
       y = "Total nests per week") +
  theme_classic(base_size = 20)

p+theme(legend.position="none")
dev.off()

p
########################################
tavglm=glm(NpW~ClimwinTavg+Period+I(ClimwinTavg^2)+
             ClimwinTavg*Period+I(ClimwinTavg^2)*Period
           , family=Gamma(link="log"), data=NpWData)

#rain graph




mydf=ggpredict(tavglm, terms = c("ClimwinTavg[-0.45:0.25, by=0.01]", "Period"))

jpeg(filename ="Results//Tavg_prediction.jpg",
     width = 900, height =650)#

p_temp=ggplot(mydf, aes(x = x, y = predicted, colour = group)) +
  scale_fill_discrete(guide="none")+
  geom_line() +
  geom_ribbon( aes(ymin = conf.low, ymax = conf.high, fill = group, color = NULL), alpha = .15, show.legend = F) +
  ylim(0,50) +
  theme_bw() +
  theme(legend.position = "none")+
  scale_color_manual(values=c('blue','red'))+
  scale_fill_manual(values=c("blue", "red"))+
  geom_point(data=NpWData, aes(x=ClimwinTavg, y=NpW, color = Period), inherit.aes = F)+  theme(legend.position="none")+
  scale_color_manual(values = c("early" = "blue",
                                "late"  = "red"), name = "Time period",
                     labels = c("early" = "Early (1997-2010)","late"  = "Later (2011-2024)")) +
  labs(x = "Rate of change in average temperature  (°C)/week",
       y = "Total nests per week") +
  theme_classic(base_size = 20)

p+theme(legend.position="none")
dev.off()
p_temp
