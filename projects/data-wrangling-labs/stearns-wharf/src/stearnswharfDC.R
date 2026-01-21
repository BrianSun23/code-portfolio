rm(list=ls())
setwd('Desktop')
##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)

##PART 1
library(dplyr)
##Q1 Q2
mySecretCode=read.csv("mySecretCode.csv")
key=c(1:26)
set.seed(as.numeric(mySecretCode))
index=sample(key,3,replace=TRUE) 

##Q3
code=c(LETTERS[index[1]],LETTERS[index[2]],LETTERS[index[3]])
cat("My secret code is", code)

##PART 2
##Q1
set.seed(PERMID)
stearnsWharfTemp_data=read_csv('stearnsWharfTemp.csv')
stearnsWharfTemp=stearnsWharfTemp_data %>% filter(temperature<100) %>% select(temperature,theYear,theMonth,theDay,theMinute,theHour)
##Q2
stearnsWharfTemp_Celsius=stearnsWharfTemp %>% mutate(temperatureCelsius=(temperature-32)/1.8) %>% select(-temperature)
##Q3
stearnsWharfTemp_summary=stearnsWharfTemp_Celsius %>% summarize(minTemp=min(temperatureCelsius),
  averageTemp=mean(temperatureCelsius),maxTemp=max(temperatureCelsius),.by=theYear)

stearnsWharfTemp_data
stearnsWharfTemp
stearnsWharfTemp_Celsius
stearnsWharfTemp_summary
##Q4
plot_temp <- plot(stearnsWharfTemp_summary$theYear,stearnsWharfTemp_summary$maxTemp,main = 'Hottest Annual Temperatures',xlab = 'Year',ylab = 'Temperature in Degrees Celsius',type = 'l')

plot_temp