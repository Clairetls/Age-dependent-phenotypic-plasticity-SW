

library(climwin)
library(tidyverse)
library(ggpubr)
#set woking directory-----
setwd("X:\\01-BackupHD_230626\\Hannah\\MSc students\\Francien\\Analysis for paper\\")
############################# upload climwin result- data----

# 
sliderain=readRDS("sliderain10-11_wo01.rds")
RandwinresultsRain=readRDS(file = "RandwinresultsTavg10-11_wo01.rds")
NpWData_early=read.csv("NpWData_early.csv")
NpWData_late=read.csv("NpWData_late.csv")
NpWData=rbind(NpWData_early,NpWData_late)


## Check if I have the correct years
unique(NpWData$Year)


WeeklyWeather_early=read.csv("WeeklyWeather_early.csv")
WeeklyWeather_late=read.csv("WeeklyWeather_late.csv")

WeeklyWeather_early$Year<-as.numeric(str_sub(WeeklyWeather_early$date,1,4))
WeeklyWeather_late$Year<-as.numeric(str_sub(WeeklyWeather_late$date,1,4))


WeeklyWeather <- rbind(WeeklyWeather_early,WeeklyWeather_late[WeeklyWeather_late$Year!=WeeklyWeather_late$Year[1],])
## check whether I have the right amount of weeks in a year (i.e. 52 or 53)


WeeklyWeather |> count(Year)

View(WeeklyWeather_early)

##### climwin plot of Rain ----
pb=plotbest(sliderain[[7]]$Dataset,
         bestmodel = sliderain[[7]]$BestModel,
         bestmodeldata =sliderain[[7]]$BestModelData);pb
        
pd=plotdelta(dataset = sliderain[[7]]$Dataset,arrow=TRUE);pd

ph=plothist(datasetrand = RandwinresultsRain[[1]], dataset = sliderain[[7]]$Dataset);ph

pw=plotweights(dataset = sliderain[[7]]$Dataset,arrow=TRUE, cw1 = 0.95, cw2 = 0.75, cw3 = 0.25);pw

pwi=plotwin(dataset = sliderain[[7]]$Dataset, cw = 0.95);pwi


#plotall(sliderain[[7]]$Dataset,cex.axis = 10,
#        datasetrand =RandwinresultsRain[[1]],
#        bestmodel = sliderain[[7]]$BestModel,
#        bestmodeldata =sliderain[[7]]$BestModelData,
#        cw1 = 0.95,
#        cw2 = 0.5,
#        cw3 = 0.25,
#        title = "",#Effect of change in cumulative weekly rain on Nr of Nests 1997-2010",
#        arrow = TRUE)


jpeg(filename ="Results//Rain_2010-2011.jpg",
     width = 900, height =650)#, res=300, pointsize=12/devide)

ggarrange(pd, pw,0, ph,pwi,pb, ncol = 3, nrow = 2, labels = c("A","B","","C","D","E"), font.label=list(size=20))

dev.off()



sliderain[[7]]$Dataset[1:16,]
sum(sliderain[[7]]$Dataset$ModWeight[1:16])
 

########### #climwin plot for T average----





slidet_avg=readRDS("slidet_avg10-11_wo01.rds")
RandwinresultsTavg=readRDS(file = "RandwinresultsTavg10-11_wo01.rds")

pb=plotbest(slidet_avg[[6]]$Dataset,
            bestmodel = slidet_avg[[6]]$BestModel,
            bestmodeldata =slidet_avg[[6]]$BestModelData);pb

pd=plotdelta(dataset = slidet_avg[[6]]$Dataset,arrow=TRUE);pd

ph=plothist(datasetrand = RandwinresultsTavg[[1]], dataset = slidet_avg[[6]]$Dataset);ph

pw=plotweights(dataset = slidet_avg[[6]]$Dataset,arrow=TRUE, cw1 = 0.95, cw2 = 0.75, cw3 = 0.25);pw

pwi=plotwin(dataset = slidet_avg[[6]]$Dataset, cw = 0.95);pwi




jpeg(filename ="Results//Tavg_2010-2011.jpg",
     width = 900, height =650)#, res=300, pointsize=12/devide)

ggarrange(pd, pw,0, ph,pwi,pb, ncol = 3, nrow = 2, labels = c("A","B","","C","D","E"), font.label=list(size=20))

dev.off()

sum(slidet_avg[[6]]$Dataset$ModWeight[1:4])
slidet_avg[[6]]$Dataset[c(1:7),]
################################# rainfall, temperature, nests per week -----


ggplot(data=WeeklyWeather_early, aes(x=WeekNr, y=weeklyTavg))+
  geom_point()+
  geom_smooth(method="lm")+
  ylim(24,31)
ggplot(data=WeeklyWeather_late, aes(x=WeekNr, y=weeklyTavg))+
  geom_point()+
  geom_smooth(method="lm")+
  ylim(24,31)

# WeeklyWeather<-filter(WeeklyWeather, WeeklyWeather$Year %!in% c(2001,1996))

### make year variable for plot axis
years_weeks=WeeklyWeather|>
  group_by(Year)|>
  summarize(
    Week=first(WeekNr),
    Year=first(Year))
years_weeks$Four=c(rep(c(1,2,3,4),nrow(years_weeks)/4)-1, 0)

######################## Tavg

WeeklyWeather<-left_join(WeeklyWeather, years_weeks, by='Year')

jpeg(filename ="Results//Fig1A_Tavg_trend.jpg",
     width = 900, height =650)
tempplot<-ggplot(data=WeeklyWeather, aes(x=WeekNr, y=weeklyTavg))+
  geom_point()+
  geom_smooth(data=WeeklyWeather[WeeklyWeather$Year<2011,], method="lm")+
  geom_smooth(data=WeeklyWeather[WeeklyWeather$Year>2010,], method="lm", col="red")+
  ylab("weekly average temperature (ºC)")+
  xlab("Year")+xlim(1997,2024)+
  theme_classic()+
  theme(axis.text=element_text(size=20),
                     axis.title=element_text(size=24))+
  scale_x_continuous(breaks=c(years_weeks$Week[years_weeks$Four==0]),
                   labels=c(factor(years_weeks$Year[years_weeks$Four==0])))
dev.off()

jpeg(filename ="Results//Fig1B_Rain_trend.jpg",
     width = 900, height =650)
rainplot<-ggplot(data=WeeklyWeather, aes(x=WeekNr, y=weeklyRain))+
  geom_point()+
  geom_smooth(data=WeeklyWeather[WeeklyWeather$Year<2011,], method="lm")+
  geom_smooth(data=WeeklyWeather[WeeklyWeather$Year>2010,], method="lm", col="red")+
  ylab("weekly cumulative rainfall (mm)")+
  xlab("Year")+
  theme_classic()+
  theme(axis.text=element_text(size=20),
        axis.title=element_text(size=24))+
  scale_x_continuous(breaks=c(years_weeks$Week[years_weeks$Four==0]),
                     labels=c(factor(years_weeks$Year[years_weeks$Four==0])))

dev.off()


ggarrange(tempplot, rainplot)
