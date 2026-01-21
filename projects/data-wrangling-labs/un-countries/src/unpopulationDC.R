rm(list=ls())

##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)
library(tidyverse)

un_population_data=read_csv('un_population_data.csv')
un_data=un_population_data %>% setNames(c('country','country_code','age_group','indicator','year','value','region','population')) %>% mutate(value=case_when(str_detect(indicator,'ASFR')~value/10,.default=value))
total_fertility_region_data=un_data %>%filter(str_detect(indicator,'TFR')==TRUE) %>% group_by(region,year)%>% summarise(region_fertility=weighted.mean(value,population)) 
total_fertility_region_plot= ggplot(total_fertility_region_data,aes(x=year,y=region_fertility,color=region))+geom_line()+ylab('fertility rate')+ggtitle('Time plot of fertility rate by region')
total_fertility_region_plot
age_group_fertility_region_table=un_data %>%filter(str_detect(indicator,'ASFR')==TRUE)%>% group_by(region,year,age_group) %>% summarise(age_group_fertility=weighted.mean(value,population))
age_group_fertility_region_plot <- age_group_fertility_region_table %>%
  ggplot(aes(x=year, y=age_group_fertility, color=age_group))+
  geom_line()+
  facet_wrap(~region,scales = 'free_x')
  theme_minimal()+ylab('fertility rate')
age_group_fertility_region_plot
below_replacement_region_data=un_data %>%filter(str_detect(indicator,'TFR')==TRUE) %>% mutate(decade=case_when(
  year >= 1950 & year <= 1959 ~ "1950",
  
  year >= 1960 & year <= 1969 ~ "1960",
  
  year >= 1970 & year <= 1979 ~ "1970",
  
  year >= 1980 & year <= 1989 ~ "1980",
  
  year >= 1990 & year <= 1999 ~ "1990",
  
  year >= 2000 & year <= 2009 ~ "2000",
  
  year >= 2010 ~ "2010",.default=NA))%>% mutate(val=case_when((value<2.1)==TRUE~TRUE,.default=FALSE)) %>% group_by(region,decade)  %>% summarise(under_replacement_perc=(sum(val==TRUE)/n())*100) %>% mutate(under_replacement_perc=case_when(under_replacement_perc==Inf~0,.default=under_replacement_perc)) %>% mutate(decade=as.numeric(decade))
below_replacement_region_plot=below_replacement_region_data %>% ggplot(aes(x=decade,y=under_replacement_perc,color=region))+geom_bar(position='dodge',stat='identity')+xlab('Decade')+ylab('Percentage of countries below replacement total fertility rate')+ggtitle('Barplot of total fertility rate percentages by decade and region')

below_replacement_region_plot
