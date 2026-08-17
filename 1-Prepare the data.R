
rm(list=ls())
#################libraries and data----
#libraries
library(readxl)
library(tidyverse)
library(lubridate)
library(lme4)

## set working directory
# setwd("X:\\01-BackupHD_230626\\Hannah\\MSc students\\Francien\\Analysis for paper")
#Upload nest data, and change it in nests per day

###########################I got the daily weather data from here: https://meteostat.net/en/station/63980?t=2016-01-01/2024-12-31
#load nest data
dfnest <- read_excel("Nestquery.xlsx")
### upload weather data and divide into early (before 2010) and late (2010 onwards)
Weather=read_xlsx("WeatherMahe.xlsx",
                  col_types=c("date","guess","guess","guess","guess","numeric","numeric","numeric","numeric","guess","guess","guess","guess","guess"))

Weather=Weather[-c(10592,10593),]

## add months and weeks
nrWs=nrow(Weather)/7
Weather$WeekNr=c(rep(1:nrWs,each=7))
Weather=Weather[-c(10592,10593),]

WeeklyWeather=Weather|>
  group_by(WeekNr)|>
  summarise(
    Rain=sum(prcp, na.rm=T),
    Var_rain=var(prcp, na.rm=T),
    Tavg=mean(tavg, na.rm=T),
    Tmin=mean(tmin, na.rm=T),
    Tmax=mean(tmax, na.rm=T),
    Year=first(Year))


ggplot(WeeklyWeather, aes(y=Tavg,x=WeekNr))+
  geom_point()+
  geom_smooth()
  

ggplot(WeeklyWeather, aes(y=Rain,x=WeekNr))+
  geom_point()+
  geom_smooth()


YearlyWeather=Weather|>
  group_by(Year)|>
  summarise(
    WeekNr=first(WeekNr),
    Rain=sum(prcp, na.rm=T),
    varRain=var(prcp,na.rm=T),
    Tavg=mean(tavg, na.rm=T),
    Tmin=mean(tmin, na.rm=T),
    Tmax=mean(tmax, na.rm=T))

# YearlyWeather

## divide in Early and late
Weather$fmonth=as.character(Weather$Month)
Weather_early=Weather%>%
  filter(Year<2011)

Weather_late=Weather%>%
  filter(Year>2009)


#calculate mean weather per day in the month for early dataset and late dataset, and replace missing values with that)----

## rain
rainearly=Weather_early%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_rain=mean(prcp, na.rm=T))

rainlate=Weather_late%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_rain=mean(prcp, na.rm=T))

Weather_early$mean_rain=rainearly$mean_rain[match(paste(Weather_early$fmonth,Weather_early$Day),rainearly$`paste(fmonth, Day)`)]  
Weather_late$mean_rain=rainlate$mean_rain[match(paste(Weather_late$fmonth,Weather_late$Day),rainlate$`paste(fmonth, Day)`)] 


plot(Weather_early$prcp~Weather_early$SerialMonth, cex=0.2)
points(Weather_early$mean_rain[is.na(Weather_early$prcp)]~Weather_early$SerialMonth[is.na(Weather_early$prcp)], cex=0.2, col="red")

Weather_early$prc_p=ifelse(is.na(Weather_early$prcp),Weather_early$mean_rain,Weather_early$prcp)
Weather_late$prc_p=ifelse(is.na(Weather_late$prcp),Weather_late$mean_rain,Weather_late$prcp)

## tavg
tavgearly=Weather_early%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_tavg=mean(tavg, na.rm=T))

tavglate=Weather_late%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_tavg=mean(tavg, na.rm=T))

Weather_early$mean_tavg=tavgearly$mean_tavg[match(paste(Weather_early$fmonth,Weather_early$Day),tavgearly$`paste(fmonth, Day)`)]  
Weather_late$mean_tavg=tavglate$mean_tavg[match(paste(Weather_late$fmonth,Weather_late$Day),tavglate$`paste(fmonth, Day)`)] 


plot(Weather_early$tavg~Weather_early$SerialMonth, cex=0.2)
points(Weather_early$mean_tavg[is.na(Weather_early$tavg)]~Weather_early$SerialMonth[is.na(Weather_early$tavg)], cex=0.2, col="red")

Weather_early$t_avg=ifelse(is.na(Weather_early$tavg),Weather_early$mean_tavg,Weather_early$tavg)
Weather_late$t_avg=ifelse(is.na(Weather_late$tavg),Weather_late$mean_tavg,Weather_late$tavg)




## tmin
tminearly=Weather_early%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_tmin=mean(tmin, na.rm=T))

tminlate=Weather_late%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_tmin=mean(tmin, na.rm=T))

Weather_early$mean_tmin=tminearly$mean_tmin[match(paste(Weather_early$fmonth,Weather_early$Day),tminearly$`paste(fmonth, Day)`)]  
Weather_late$mean_tmin=tminlate$mean_tmin[match(paste(Weather_late$fmonth,Weather_late$Day),tminlate$`paste(fmonth, Day)`)] 


plot(Weather_early$tmin~Weather_early$SerialMonth, cex=0.2)
points(Weather_early$mean_tmin[is.na(Weather_early$tmin)]~Weather_early$SerialMonth[is.na(Weather_early$tmin)], cex=0.2, col="red")

Weather_early$t_min=ifelse(is.na(Weather_early$tmin),Weather_early$mean_tmin,Weather_early$tmin)
Weather_late$t_min=ifelse(is.na(Weather_late$tmin),Weather_late$mean_tmin,Weather_late$tmin)


### tmax

tmaxearly=Weather_early%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_tmax=mean(tmax, na.rm=T))

tmaxlate=Weather_late%>%
  group_by(paste(fmonth,Day))%>%  
  dplyr::summarize(mean_tmax=mean(tmax, na.rm=T))

Weather_early$mean_tmax=tmaxearly$mean_tmax[match(paste(Weather_early$fmonth,Weather_early$Day),tmaxearly$`paste(fmonth, Day)`)]  
Weather_late$mean_tmax=tmaxlate$mean_tmax[match(paste(Weather_late$fmonth,Weather_late$Day),tmaxlate$`paste(fmonth, Day)`)] 


plot(Weather_early$tmax~Weather_early$SerialMonth, cex=0.2)
points(Weather_early$mean_tmax[is.na(Weather_early$tmax)]~Weather_early$SerialMonth[is.na(Weather_early$tmax)], cex=0.2, col="red")

Weather_early$t_max=ifelse(is.na(Weather_early$tmax),Weather_early$mean_tmax,Weather_early$tmax)
Weather_late$t_max=ifelse(is.na(Weather_late$tmax),Weather_late$mean_tmax,Weather_late$tmax)

Weather_early=Weather_early|>
  mutate(date=as.Date(date))

is.Date(Weather_early$date)

############### calculate weekly averages, Early and Late period #####################################

WeeklyWeather_early=Weather_early|>
  group_by(WeekNr)|>
  summarize(
    weeklyRain=sum(prc_p),
    Var_rain=var(prc_p),
    weeklyTavg=mean(t_avg),
    weeklyTmin=mean(t_min),
    weeklyTmax=mean(t_max),
    weeklyDate=last(date))
ggplot(WeeklyWeather_early, aes(y=weeklyRain, x=weeklyDate))+
  geom_line()+
  ylab("Cumulative rainfall (mm)")

ggplot(WeeklyWeather_early,aes(y=weeklyTmin, x=weeklyDate))+
  geom_line(aes(y=weeklyTmin, x=weeklyDate),col="royalblue")+
  geom_line(aes(y=weeklyTavg, x=weeklyDate),color="burlywood4")+
  geom_line(aes(y=weeklyTmax, x=weeklyDate),col="red")+
  ylab("Temperature")

WeeklyWeather_late=Weather_late|>
  group_by(WeekNr)|>
  summarize(
    weeklyRain=sum(prc_p),
    Var_rain=var(prc_p),
    weeklyTavg=mean(t_avg),
    weeklyTmin=mean(t_min),
    weeklyTmax=mean(t_max),
    weeklyDate=last(date))

ggplot(WeeklyWeather_late, aes(y=weeklyRain, x=weeklyDate))+
  geom_line()+
  ylab("Cumulative rainfall (mm)")

ggplot(WeeklyWeather_late,aes(y=weeklyTmin, x=weeklyDate))+
  geom_line(aes(y=weeklyTmin, x=weeklyDate),col="steelblue")+
  geom_line(aes(y=weeklyTavg, x=weeklyDate),color="coral4")+
  geom_line(aes(y=weeklyTmax, x=weeklyDate),col="brown2")+
  ylab("Temperature")
################################################## nest information----


#delete all NW monsoon(Winter season)data
# Function to get monsoon from a date
monsoon <- function(date) {
  m <- month(date)
  if (m %in% c(12, 1, 2, 3)) {
    return("NW Monsoon")
  } else if (m %in% c(5, 6, 7, 8, 9)) {
    return("SE Monsoon")
  } else {
    return("Transition") }}

#laydate estimate -> day in between earliest and latest date. If only one is known, keep that as estimate.
dfnestLD <- dfnest |>
  mutate(
    LayDateEarliest = as.Date(LayDateEarliest),
    LayDateLatest = as.Date(LayDateLatest),
    LayDateEst = case_when(
      !is.na(LayDateEarliest) & !is.na(LayDateLatest) ~ as.Date(
        (as.numeric(LayDateEarliest) + as.numeric(LayDateLatest)) / 2,
        origin = "1970-01-01" ),
      is.na(LayDateEarliest) & !is.na(LayDateLatest) ~ LayDateLatest,
      !is.na(LayDateEarliest) & is.na(LayDateLatest) ~ LayDateEarliest,
      TRUE ~ as.Date(NA)))

#remove all NW monsoon data, as we only want data from main breeding season
dfnestSE<-dfnestLD|>
  mutate(Monsoon = sapply(LayDateEst, monsoon))|>
  filter(Monsoon == "SE Monsoon")

#make sure date is in date class, not a character string
dfnestSE$LayDateEst <- as.Date(dfnestSE$LayDateEst)
is.Date(dfnestSE$LayDateEst)



breeders_f=dfnestSE|>
  filter(Status=="BrF")

breeders_m=dfnestSE|>
  filter(Status=="BrM")


breeders_full=full_join(breeders_f,breeders_m,by = c("NestName","TerritoryID","FieldPeriodID","LayDateEarliest","BreedGroupID",
                                                     "LayDateLatest","Island","PeriodYear","LayDateEst",
                                                     "Monsoon"))

breeders_wide1=breeders_full|>
  distinct(NestName, .keep_all = TRUE)
breeders_wide=breeders_wide1|>
  select(!c(Status.x,Status.y))

names(breeders_wide)[c(2,12)]=c("FemaleID","MaleID")

#only first nest per year per pair ----
breeders_wide <- breeders_wide %>%
  group_by(FemaleID, MaleID, PeriodYear)|>
  arrange(LayDateEst) |>  
  slice(1) |>
  ungroup()

nrow(breeders_wide %>% filter(LayDateEst == as.Date("1995-06-24")))
nrow(breeders_wide %>% filter(LayDateEst == as.Date("1997-07-07")))


#make sure laydateest is in the right format
breeders_wide <- breeders_wide |>
  mutate(LayDateEst = as.Date(format(LayDateEst, "%Y-%m-%d")))

#count number of nests per day
Nests_per_dayData <- breeders_wide |>
  group_by(LayDateEst)|>
  summarise(
    NpD=length(NestName))


#write.csv(Nests_per_dayData, "Nests_per_day.csv")
#Nests_per_dayData=read.csv("Nests_per_day.csv")

# take only data from 1997 or later

NpDData=Nests_per_dayData|>
  mutate(date=as.Date(LayDateEst,"%d/%m/%y"))
is.Date(NpDData$date)

NpDData=Nests_per_dayData|>
  filter(LayDateEst>"1996-12-31")

## add weeknr to Nest per day data and calulate number of nests per week----
Weather=Weather|>
  mutate(date=as.Date(date,"%d/%m/%y"))
is.Date(Weather$date)

NpDData=NpDData|>
  mutate(date=as.Date(LayDateEst,"%d/%m/%y"))
is.Date(NpDData$date)

NpDData$WeekNr=Weather$WeekNr[match(NpDData$LayDateEst,Weather$date)]

NpWData=NpDData|>
  group_by(WeekNr)|>
  summarize(
    NpW=sum(NpD),
    weeklyDate=last(date))




NpWData=NpWData|>
  mutate(date=as.Date(weeklyDate,"%d/%m/%y"))
is.Date(NpWData$weeklyDate)

NpWData=NpWData|>
  mutate(
    Year=year(weeklyDate))



NpWData=NpWData|>
  mutate(date=as.Date(weeklyDate,"%d/%m/%y"))
is.Date(NpWData$weeklyDate)

# divide nests per day data into early and late----

NpWData_early=NpWData|>
  filter(weeklyDate<"2011-01-01")

NpWData_late=NpWData|>
  filter(weeklyDate>"2011-01-01")

############################## plot the whole period (NpD and weather) ----
NpWplot=data.frame("date"=WeeklyWeather_early$weeklyDate,
                   "year"=year(WeeklyWeather_early$weeklyDate),
                   "month"=month(WeeklyWeather_early$weeklyDate),
                   "day"=day((WeeklyWeather_early$weeklyDate)))
NpWplot=NpWplot|>
  filter(month>5 &month<11)
NpWplot$NpW=NpWData_early$NpW[match(NpWplot$date,NpWData$weeklyDate)]

ggplot(NpWplot, aes(y=NpW, x=paste(month,day), fill=factor(year)))+
  geom_bar(stat="identity", position=position_dodge())

############### make sure dates are dates----
WeeklyWeather_early=WeeklyWeather_early|>
  mutate(date=as.Date(weeklyDate, format= "%d/%m/%y"))
is.Date(WeeklyWeather_early$date)


NpWData_early=NpWData_early|>
  mutate(date=as.Date(weeklyDate,, format= "%d/%m/%y"))
is.Date(NpWData_early$date)

WeeklyWeather_late=WeeklyWeather_late|>
  mutate(date=as.Date(weeklyDate, format= "%d/%m/%y"))
is.Date(WeeklyWeather_early$date)


NpWData_late=NpWData_late|>
  mutate(date=as.Date(weeklyDate,, format= "%d/%m/%y"))
is.Date(NpWData_early$date)

write.csv(rbind(Weather_early,Weather_late), "Weather_early_and_late.csv")


write.csv(WeeklyWeather_early,"WeeklyWeather_early.csv")
write.csv(WeeklyWeather_late,"WeeklyWeather_late.csv")
write.csv(NpWData_early,"NpWData_early.csv")
write.csv(NpWData_late,"NpWData_late.csv")

library(Hmisc)
rcorr(WeeklyWeather_early$weeklyTmin,WeeklyWeather_early$weeklyTavg)
cor.test(WeeklyWeather_early$weeklyTmin,WeeklyWeather_early$weeklyTavg)

rcorr(Weather_early$tmax,Weather_early$tavg)
cor.test(WeeklyWeather_early$weeklyTmax,WeeklyWeather_early$weeklyTavg)

plot(Weather_early$tmin,Weather_early$tavg)
plot(Weather_early$tmax,Weather_early$tavg)

names(WeeklyWeather_early)

