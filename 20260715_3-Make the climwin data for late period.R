
library(DHARMa)

setwd("X:\\01-BackupHD_230626\\Hannah\\MSc students\\Francien\\Analysis for paper\\")

WeeklyWeather_e=read.csv("WeeklyWeather_early.csv")
WeeklyWeather_l=read.csv("WeeklyWeather_late.csv")

WeeklyWeather=rbind(WeeklyWeather_e,WeeklyWeather_l[WeeklyWeather_l$WeekNr>783,])

WeeklyWeather_early=WeeklyWeather[WeeklyWeather$Year<2011,]
WeeklyWeather_late=WeeklyWeather[WeeklyWeather$Year>2010,]

NpWdata=rbind(read.csv("NpWData_early.csv"),read.csv("NpWData_late.csv"))

NpWData_early=NpWdata[NpWdata$Year<2011,]
NpWData_late=NpWdata[NpWdata$Year>2010,]
###################### early period
slopes=c(rep(NA, nrow(WeeklyWeather_early)))

ClimwinData=WeeklyWeather_early

for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-6 | WeekNr==week-7 | WeekNr==week-8 | WeekNr==week-9)
  subsetWeeks$number=c(1:nrow(subsetWeeks))
  slope=as.numeric(lm(weeklyRain~number, data=subsetWeeks)$coefficients[2])
  
  slopes[i]=slope
  
  }
ClimwinData$slopesRain=slopes


for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-3 |
                                  WeekNr==week-4 | WeekNr==week-5 | WeekNr==week-6 | 
                                  WeekNr==week-7 |WeekNr==week-8 |WeekNr==week-9)
  subsetWeeks$number=c(1:nrow(subsetWeeks))
  slope=as.numeric(lm(weeklyTavg~number, data=subsetWeeks)$coefficients[2])
  
  slopes[i]=slope
  
}

ClimwinData$slopesTavg=slopes

for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-2| WeekNr==week-3 |
                       WeekNr==week-4 | WeekNr==week-5 | WeekNr==week-6 | 
                       WeekNr==week-7 |WeekNr==week-8 |WeekNr==week-9)
  subsetWeeks$number=c(1:nrow(subsetWeeks))
  slope=as.numeric(lm(weeklyTmin~number, data=subsetWeeks)$coefficients[2])
  
  slopes[i]=slope
  
}


ClimwinData$slopesTmin=slopes



for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-6 | 
                       WeekNr==week-7 |WeekNr==week-8 |WeekNr==week-9|WeekNr==week-10)
  subsetWeeks$number=c(1:nrow(subsetWeeks))
  slope=mean(subsetWeeks$weeklyTmax)
  
  slopes[i]=slope
  
}
ClimwinData$slopesTmax=slopes


NpWData_early$ClimwinRain=ClimwinData$slopesRain[match(NpWData_early$WeekNr,ClimwinData$WeekNr)]
NpWData_early$ClimwinTavg=ClimwinData$slopesTavg[match(NpWData_early$WeekNr,ClimwinData$WeekNr)]
NpWData_early$ClimwinTmin=ClimwinData$slopesTmin[match(NpWData_early$WeekNr,ClimwinData$WeekNr)]
NpWData_early$ClimwinTmax=ClimwinData$slopesTmax[match(NpWData_early$WeekNr,ClimwinData$WeekNr)]

data.frame(NpWData_early,BestRain)
#data.frame(NpWData_early,BestTavg)
#data.frame(NpWData_early,BestTmin)
#data.frame(NpWData_early,BestTmax)


########################################### late Period

ClimwinData=WeeklyWeather_late
slopes=c(rep(NA, nrow(WeeklyWeather_late)))

for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-6 | WeekNr==week-7 | WeekNr==week-8 | WeekNr==week-9)
  subsetWeeks$number=c(1:4)
  slope=as.numeric(lm(weeklyRain~number, data=subsetWeeks)$coefficients[2])
  
  slopes[i]=slope
  
}
ClimwinData$slopesRain=slopes


for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-3 |
                       WeekNr==week-4 | WeekNr==week-5 | WeekNr==week-6 | 
                       WeekNr==week-7 |WeekNr==week-8 |WeekNr==week-9)
  subsetWeeks$number=c(1:nrow(subsetWeeks))
  slope=as.numeric(lm(weeklyTavg~number, data=subsetWeeks)$coefficients[2])
  
  slopes[i]=slope
  
}

ClimwinData$slopesTavg=slopes

for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-2| WeekNr==week-3 |
                       WeekNr==week-4 | WeekNr==week-5 | WeekNr==week-6 | 
                       WeekNr==week-7 |WeekNr==week-8 |WeekNr==week-9)
  subsetWeeks$number=c(1:nrow(subsetWeeks))
  slope=as.numeric(lm(weeklyTmin~number, data=subsetWeeks)$coefficients[2])
  
  slopes[i]=slope
  
}


ClimwinData$slopesTmin=slopes



for(i in c(16:nrow(ClimwinData))){
  week=ClimwinData$WeekNr[i]
  subsetWeeks=subset(ClimwinData, WeekNr==week-6 | 
                       WeekNr==week-7 |WeekNr==week-8 |WeekNr==week-9|WeekNr==week-10)
  subsetWeeks$number=c(1:nrow(subsetWeeks))
  slope=mean(subsetWeeks$weeklyTmax)
  
  slopes[i]=slope
  
}
ClimwinData$slopesTmax=slopes

NpWData_late$ClimwinRain=ClimwinData$slopesRain[match(NpWData_late$WeekNr,ClimwinData$WeekNr)]
NpWData_late$ClimwinTavg=ClimwinData$slopesTavg[match(NpWData_late$WeekNr,ClimwinData$WeekNr)]
NpWData_late$ClimwinTmin=ClimwinData$slopesTmin[match(NpWData_late$WeekNr,ClimwinData$WeekNr)]
NpWData_late$ClimwinTmax=ClimwinData$slopesTmax[match(NpWData_late$WeekNr,ClimwinData$WeekNr)]



#####################################
# add period to data

NpWData_early$Period="early"
NpWData_late$Period="late"

write.csv(rbind(NpWData_early,NpWData_late),"Nests_per_week_with_climwinData.csv")

Nests_per_week_with_climwinData=readxl::read_excel("2025_11_25_Nests_per_week_with_climwinData.xlsx")

Nests_per_week_with_climwinData$NpW=Nests_per_week_with_climwinData$Total_Nests_per_week


#Nests_per_week_with_climwinData=rbind(NpWData_early,NpWData_late)
ggplot(subset(Nests_per_week_with_climwinData,Period=="early"), aes(x=ClimwinRain, y=NpW))+
  geom_point(col="blue")+
  geom_smooth(method="lm",formula = y~poly(x,2),se=T)+
  geom_point(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinRain, y=NpW,col="red"))+
  geom_smooth(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinRain, y=NpW, col="red"),
              method="lm",formula = y~poly(x,2),se=T)


ggplot(subset(Nests_per_week_with_climwinData,Period=="early"), aes(x=ClimwinTavg, y=NpW))+
  geom_point(col="blue")+
  geom_smooth(method="lm",formula = y~poly(x,2),se=T)+
  geom_point(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinTavg, y=NpW,col="red"))+
  geom_smooth(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinTavg, y=NpW, col="red"),
              method="lm",formula = y~poly(x,2),se=T)

ggplot(subset(Nests_per_week_with_climwinData,Period=="early"), aes(x=ClimwinTmin, y=NpW))+
  geom_point(col="blue")+
  geom_smooth(method="lm",formula = y~poly(x,2),se=T)+
  geom_point(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinTmin, y=NpW,col="red"))+
  geom_smooth(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinTmin, y=NpW, col="red"),
              method="lm",formula = y~poly(x,2),se=T)

ggplot(subset(Nests_per_week_with_climwinData,Period=="early"), aes(x=ClimwinTmax, y=NpW))+
  geom_point(col="blue")+
  geom_smooth(method="lm",formula = y~poly(x,2),se=T)+
  geom_point(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinTmax, y=NpW,col="red"))+
  geom_smooth(data=subset(Nests_per_week_with_climwinData,Period=="late"), aes(x=ClimwinTmax, y=NpW, col="red"),
              method="lm",formula = y~poly(x,2),se=T)


Data=read.csv("Nests_per_week_with_climwinData.csv")

lm0=glm(NpW~
         ClimwinTavg*Period+
         I(ClimwinTavg^2)+I(ClimwinTavg^2):Period, family=Gamma(link = "log"), data=Data)
drop1(lm0, test="Chisq")
summary(lm0)

sim=simulateResiduals(lm0, plot=T)

lm0a=glm(NpW~
          ClimwinTavg*Period+
          I(ClimwinTavg^2), family=Gamma(link = "log"), data=Data)
drop1(lm0a, test="Chisq")
summary(lm0a)

sim=simulateResiduals(lm0a, plot=T)


#RAIN

lm1= glm(NpW~ClimwinRain+Period+I(ClimwinRain^2)+ClimwinRain:Period+I(ClimwinRain^2):Period, data=Data)
library(effects)
allEffects(lm1)
summary(lm1)
library(DHARMa)
sim=simulateResiduals(lm1)
plot(sim)

datalate=subset(Data, Period=="early")
lm2= lm(NpW~ClimwinRain+I(ClimwinRain^2), data=datalate)
sim=simulateResiduals(lm2)
plot(sim)
summary(lm2)
