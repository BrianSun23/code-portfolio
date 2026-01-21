rm(list=ls())

##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)
library(tidyverse)
library(tidyr)
library(dplyr)

library(stringr)
library(gridExtra)
airbnbData=read_csv('airbnb.csv')
airbnbData_cleaned=as.tibble(airbnbData %>% mutate(new=case_when(rating=='New'~1,.default=0)) %>% transform(rating=as.numeric(rating),features=tolower(features),hourse_rules=tolower(hourse_rules),amenities=tolower(amenities)) )
airbnbData_country=airbnbData_cleaned %>% mutate(country=str_split_i(address,', ',-1)) %>% select(-address)


airbnbData_features=as.tibble(airbnbData_country %>%  separate(features,c('feature1','feature2','feature3','feature4'),sep=","))
airbnbData_capacity=as.tibble(airbnbData_features %>% 
                                mutate(
                                  guests=case_when(
                                    str_detect(feature1, "guest")~parse_number(feature1),
                                    str_detect(feature2, "guest")~parse_number(feature2),
                                    str_detect(feature3, "guest")~parse_number(feature3),
                                    str_detect(feature4, "guest")~parse_number(feature4)
                                  ),
                                  beds=case_when(
                                    str_detect(feature1, "bed$|beds")~parse_number(feature1),
                                    str_detect(feature2, "bed$|beds")~parse_number(feature2),
                                    str_detect(feature3, "bed$|beds")~parse_number(feature3),
                                    str_detect(feature4, "bed$|beds")~parse_number(feature4)
                                  )
                                )
                                %>% select(-feature1,-feature2,-feature3,-feature4))

airbnbData_amenities=as.tibble(airbnbData_capacity %>% mutate(petsAllowed=case_when(str_detect(amenities,'pet')~1,.default=0),airCon=case_when(str_detect(amenities,'air conditioning|ac ')~1,.default=0),beachAccess=case_when(str_detect(amenities,'beach')~1,.default=0)))

countryStats=airbnbData_amenities  %>% group_by(country) 
%>% summarise(n=n(),medianBeds=median(as.numeric(beds),na.rm=TRUE),aveRating=mean(rating,na.rm=TRUE),airc=sum(airCon),newc=sum(new),pets=sum(petsAllowed),abmg=sum(guests>median(airbnbData_amenities$guests,na.rm=TRUE),na.rm=TRUE))
countryStats=countryStats %>% filter(n>300) %>% mutate(numRentals=n,propNew=newc/n,propPets=pets/n,propAirCon=airc/n,aboveMedianGuests=abmg/n)
%>% select(country,numRentals,propNew,aveRating,propPets,propAirCon,medianBeds,aboveMedianGuests)

petPolicyStats=airbnbData_amenities%>% group_by(petsAllowed) %>% 
  summarise(n=n(),medianBeds=median(as.numeric(beds),na.rm=TRUE),aveRating=mean(rating,na.rm=TRUE),airc=sum(airCon),medianGuests=median(as.numeric(guests),na.rm=TRUE))
petPolicyStats=petPolicyStats %>% mutate(numRentals=n, propAirCon=airc/n) %>% select(-airc,-n)

beachstats=airbnbData_amenities %>% group_by(beachAccess) %>% summarise(n=n(),medianBeds=median(as.numeric(beds),na.rm=TRUE),aveRating=mean(rating,na.rm=TRUE),airc=sum(airCon),medianGuests=median(as.numeric(guests),na.rm=TRUE))%>% mutate(numRentals=n, propAirCon=airc/n) %>% select(-airc,-n)
grid.table(beachstats)