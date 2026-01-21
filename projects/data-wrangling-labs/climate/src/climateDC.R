rm(list=ls())

##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)

library(tidyverse)
library(janitor)
library(lubridate)
library(ggplot2)
library(gridExtra)
world_climate_data=read_csv('world_climate_data.csv',show_col_types = FALSE)
country_climate_data=read_csv('country_climate_data.csv',,show_col_types = FALSE)
world_data=world_climate_data %>% mutate(date= gsub('[[:punct:] ]+',' ',date)) %>% 
  separate_wider_delim(date,names=c('month','day','year'),delim=' ',too_few='align_end') %>% 
  mutate(month=match(month,month.name)) %>% 
  mutate(xday=as.numeric(day)) %>% 
  mutate(day=case_when(is.na(month)~NA,.default=day)) %>% 
  mutate(month=case_when(is.na(month)~xday,.default=month)) %>% 
  mutate(month=case_when(is.na(month)~1,.default=as.numeric(month)),day=case_when(is.na(day)~1,.default=as.numeric(day))) %>% 
  mutate(ldate=paste(year,month,day)) %>% mutate(date=as.Date(ldate,format="%Y%m%d")) %>% select(date,everything(),-ldate,-day,-month,-year,-xday)
seasonality_data=world_data %>% mutate(quarter=quarter(date)) %>% group_by(quarter) %>% summarise(co2_seasonality=mean(co2-co2_deseasonalized,na.rm=TRUE),methane_seasonality=mean(methane-methane_trend,na.rm=TRUE)) %>% drop_na()
co2_data=world_data %>% select(date,co2_deseasonalized) %>% drop_na()
global_temp_data=world_data %>% select(date,global_temp) %>% drop_na()
plotdata=merge(co2_data,global_temp_data,all=TRUE)
co2_temp_plot1=plotdata %>% 
  ggplot(aes(date))+
  geom_line(data=plotdata %>% filter(!is.na(co2_deseasonalized)),aes(y=co2_deseasonalized,color='CO2'))+
  geom_line(data=plotdata %>% filter(!is.na(global_temp)),aes(y=global_temp*400,color='Temp'))+
  scale_y_continuous(name='CO2',sec.axis=sec_axis(~./400,name='Temp'))+ggtitle('CO2 and Global Temperature Plot over Time')

co2_temp_plot1

co2_temp_plot2=plotdata %>% 
  ggplot(aes(date))+
  geom_line(data=plotdata %>% filter(!is.na(co2_deseasonalized)) %>% mutate(co2_deseasonalized=co2_deseasonalized-first(co2_deseasonalized,order_by=date)),aes(y=co2_deseasonalized,color='CO2'))+
  geom_line(data=plotdata %>% filter(!is.na(global_temp)),aes(y=global_temp*100,color='Temp'))+
  scale_y_continuous(name='CO2',sec.axis=sec_axis(~./100,name='Temp'))+ggtitle('CO2 and Global Temperature Plot over Time')
co2_temp_plot2

sea_level_data=world_data %>% select(date,sea_level) %>% drop_na()
ocean_heat_data=world_data %>% select(date,ocean_heat) %>% drop_na()
plotdata2=merge(sea_level_data,ocean_heat_data,all=TRUE)
sea_level_ocean_heat_plot=plotdata2 %>% 
  ggplot(aes(date))+
  geom_line(data=plotdata2 %>% filter(year(date)>=1990)%>% filter(!is.na(sea_level)),aes(y=sea_level,color='Sea Level'))+
  geom_line(data=plotdata2 %>% filter(year(date)>=1990)%>% filter(!is.na(ocean_heat)),aes(y=ocean_heat,color='Ocean Heat'))+
  scale_y_continuous(name='Sea Level',sec.axis=sec_axis(~./1,name='Ocean Heat'))+ggtitle('Sea Level Ocean Heat Plot over Time')
sea_level_ocean_heat_plot

country_data1=read_csv('country_climate_data.csv') %>% mutate(population=co2/co2_per_capita,gdp_per_capita=gdp/population) %>% filter(year>=1970)
country_data2=country_data1  %>% mutate(
  gdp = if_else(country=="World",sum(gdp,na.rm=TRUE),gdp),gdp_per_capita=if_else(country=="World",gdp/population,gdp_per_capita),.by=year) %>%
  group_by(country) %>%
  filter(any(!is.na(gdp))) %>% 
  ungroup()

gdp_co2_world_plot1=country_data2 %>% filter(country=='World') %>% ggplot(aes(year))+
  geom_line(aes(y=gdp,color='GDP'))+geom_line(aes(y=co2*1000,color='CO2'))+
  scale_y_continuous(name='GDP',trans='log10',sec.axis=sec_axis(~./1000,name='CO2'))+ggtitle('World GDP and CO2 over Time')
gdp_co2_world_plot1

gdp_co2_world_plot2=country_data2 %>% filter(country=='World') %>% ggplot(aes(year))+
  geom_line(aes(y=gdp_per_capita,color='GDP per Capita'))+geom_line(aes(y=co2_per_capita*1000,color='CO2 per Capita'))+
  scale_y_continuous(name='GDP per Capita',trans='log10',sec.axis=sec_axis(~./1000,name='CO2 per Capita'))+ggtitle('World GDP and CO2 per Capita over Time')
gdp_co2_world_plot2

gdp_co2_world_plots=grid.arrange(gdp_co2_world_plot1,gdp_co2_world_plot2)

country_data3=country_data2 %>% mutate(percent_gdp_change=(log(gdp)-lag(log(gdp))),percent_co2_change=(log(co2)-lag(log(co2))),.by=country)
gdp_co2_change_plot=country_data3 %>% filter(country %in% c('United States','China','Japan','Germany','India','World')) %>% 
  ggplot(aes(year))+geom_line(aes(y=percent_gdp_change,color='Percent GDP change'))+geom_line(aes(y=percent_co2_change,color='Percent CO2 change'))+
  scale_y_continuous(name='Percent GDP change',sec.axis=sec_axis(~.,name='Percent CO2 change'))+facet_wrap(~country,scales='free_y')+ggtitle('Country Percent GDP and CO2 Change Plots over Time')
gdp_co2_change_plot
gdp_co2_world_plots

grid.table(seasonality_data)