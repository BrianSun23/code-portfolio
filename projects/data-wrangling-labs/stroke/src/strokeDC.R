rm(list=ls())

##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)
library(knitr)
strokeData=read_csv('strokeData.csv')

strokeData_cleaned=strokeData %>% mutate(obese=case_when(bmi>=30~1,.default=0)) %>%
  transform(ever_married=case_when(ever_married=='No'~0,.default=1)) %>% 
  mutate(ever_smoked=case_when((smoking_status=='smokes'|smoking_status=='formerly smoked')~1,.default=0)) %>% 
  filter(bmi!='N/A') %>% transform(bmi=as.numeric(bmi))

strokeData_cleaned=as.tibble(strokeData_cleaned)
strokePatients=strokeData_cleaned %>% filter(stroke==1)

strokePatientPercentages=as.numeric(c(
  strokePatients %>% tally(gender=='Female')/strokePatients %>% tally()*100,
  strokePatients %>% tally(age>65)/strokePatients %>% tally()*100,
  strokePatients %>% tally(hypertension==1)/strokePatients %>% tally()*100,
  strokePatients %>% tally(heart_disease==1)/strokePatients %>% tally()*100,
  strokePatients %>% tally(ever_smoked==1)/strokePatients %>% tally()*100,
  strokePatients %>% tally(obese==1)/strokePatients %>% tally()*100))
names(strokePatientPercentages)=c('Female','Over 65 Years','Hypertension','Heart Disease','Ever Smoked','Obese')

nonStrokePatients=strokeData_cleaned %>% filter(stroke==0)


nonStrokePatientPercentages=as.numeric(c(
    nonStrokePatients %>% tally(gender=='Female')/nonStrokePatients %>% tally()*100,
    nonStrokePatients %>% tally(age>65)/nonStrokePatients %>% tally()*100,
    nonStrokePatients %>% tally(hypertension==1)/nonStrokePatients %>% tally()*100,
    nonStrokePatients %>% tally(heart_disease==1)/nonStrokePatients %>% tally()*100,
    nonStrokePatients %>% tally(ever_smoked==1)/nonStrokePatients %>% tally()*100,
    nonStrokePatients %>% tally(obese==1)/nonStrokePatients %>% tally()*100))

names(nonStrokePatientPercentages)=c('Female','Over 65 Years','Hypertension','Heart Disease','Ever Smoked','Obese')


strokePlot=barplot(strokePatientPercentages,main='Special Group Percentages for Stroke Patients',las=2,ylab='Percentage of group',col=rgb(0.8,0.1,0.1,0.6),angle=c(0,45,90,11,36,22),density=c(5,10,20,30,7,15),cex.names=.6)
nonStrokePlot=barplot(nonStrokePatientPercentages,main='Special Group Percentages for non-Stroke Patients',las=2,ylab='Percentage of group ',col=rgb(0.8,0.1,0.1,0.6),angle=c(0,45,90,11,36,22),density=c(5,10,20,30,7,15),cex.names=.6)
kable(nonStrokePatientPercentages)