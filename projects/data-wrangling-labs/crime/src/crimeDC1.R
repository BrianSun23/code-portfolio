rm(list=ls())

##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)
library(tidyverse)

library(janitor)
library(lubridate)
library(gridExtra)

crimeData1=read_csv('crimeData.csv') 
crimeData2=crimeData1 %>% clean_names() %>% distinct(dr_no,.keep_all=TRUE) %>% select(-location,-cross_street,-lat,-lon,-dr_no)
crimeData3=crimeData2 %>% separate_wider_delim(mocodes,delim=' ',names=c('mocodes_1','mocodes_2','mocodes_3','mocodes_4','mocodes_5','mocodes_6','mocodes_7','mocodes_8','mocodes_9','mocodes_10'),too_few='align_start',too_many='merge')
crimeData4=as_tibble(crimeData3 %>% transform(vict_descent=ifelse(as.character(vict_descent)=='X',no=vict_descent,yes=NA),vict_sex=ifelse(as.character(vict_sex)=='X',no=vict_sex,yes=NA),status=ifelse(as.character(status)=='CC',no=status,yes=NA)))
crimeData5=as_tibble(crimeData4 %>% transform(date_occ=mdy_hm(paste(substr(date_occ,1,11),time_occ,tz='UTC'))) %>% select(-time_occ))
meanAge1=mean(crimeData5$vict_age,na.rm=TRUE)
ageHistogram1=hist(crimeData5$vict_age,breaks=50,xlab='Age',main='Histogram of Victims Ages')
crimeData6=as_tibble(crimeData5 %>% transform(vict_age=case_when(vict_age<1~NA,.default=vict_age)))
meanAge2=mean(crimeData6$vict_age,na.rm=TRUE)
ageHistogram2=hist(crimeData6$vict_age,breaks=50,xlab='Age',main='Histogram of Victims Ages')
crimeData7=as_tibble(crimeData6 %>% mutate(weapon_category=case_when(weapon_used_cd<200~'firearm',weapon_used_cd<300~'sharp',weapon_used_cd<400~'blunt',weapon_used_cd==400~'body',!is.na(weapon_used_cd)~'other',.default=NA)))
crimeData8=as_tibble(crimeData7 %>% mutate(vict_race=case_when(str_detect(vict_descent,'[ACDFJKZVL]')~'Asian',
                                                               vict_descent=='W'~'White',vict_descent=='B'~'Black',
                                                               vict_descent=='H'~'Hispanic',vict_descent=='I'~'American Indian',
                                                               vict_descent=='O'~'Other',str_detect(vict_descent,
                                                              '[PSUG]')~'Pacific Islander',.default=NA)))
crimeData7 %>% group_by(vict_descent) %>% summarise()

