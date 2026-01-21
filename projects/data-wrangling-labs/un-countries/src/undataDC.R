rm(list=ls())

##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)
library(tidyverse)






un_data=read_csv('un_data2.csv') 
un_data=un_data%>% transform(infantMortality=infantMortality*10) %>% mutate(gdp_per_capita=gdp/(population*1000)) %>% filter(year>=1970&year<=2015)
un_data_tfr=un_data %>% filter(indicator=='TFR')
un_data_mac=un_data %>% filter(indicator=='MAC')
un_data_tfr_2010=un_data_tfr %>% filter(year==2010)

par(mfrow= c(2,2))
plot(un_data_tfr_2010$gdp_per_capita,un_data_tfr_2010$hdi)
plot(un_data_tfr_2010$gdp_per_capita,un_data_tfr_2010$infantMortality)
plot(un_data_tfr_2010$gdp_per_capita,un_data_tfr_2010$contraPerc)
plot(un_data_tfr_2010$gdp_per_capita,un_data_tfr_2010$urbanization)

par(mfrow= c(2,2))
plot(log(un_data_tfr_2010$gdp_per_capita,base=10),un_data_tfr_2010$hdi)
plot(log(un_data_tfr_2010$gdp_per_capita,base=10),un_data_tfr_2010$infantMortality)
plot(log(un_data_tfr_2010$gdp_per_capita,base=10),un_data_tfr_2010$contraPerc)
plot(log(un_data_tfr_2010$gdp_per_capita,base=10),un_data_tfr_2010$urbanization)

un_data_tfr_gdp=un_data_tfr %>% group_by(year,region)%>% summarise(gdp_per_capita=sum(gdp,na.rm=TRUE)/sum(population,na.rm=TRUE))
gdp_per_capita_region_plot=ggplot(un_data_tfr_gdp,aes(x=year,y=log(gdp_per_capita,base=10),color=region))+geom_line()
un_data_mac_summary=un_data_mac %>%group_by(year,region) %>% summarise(infantMortality=weighted.mean(infantMortality,population),urbanization=weighted.mean(urbanization,population),contraPerc=weighted.mean(contraPerc,population),MAC=weighted.mean(value,population))

img=ggplot(un_data_mac_summary,aes(x=year,y=infantMortality,color=region))+geom_line()
ug=ggplot(un_data_mac_summary,aes(x=year,y=urbanization,color=region))+geom_line()
cpg=ggplot(un_data_mac_summary,aes(x=year,y=contraPerc,color=region))+geom_line()
macg=ggplot(un_data_mac_summary,aes(x=year,y=MAC,color=region))+geom_line()

#fig=ggarrange(img,ug,cpg,macg,nrow=2,ncol=2)

un_data_hdi_category=un_data_tfr_2010 %>% filter(!is.na(hdicode)) %>% group_by(region,hdicode) %>% summarise(hdiNum=n()) %>%mutate(hdiPerc=round(hdiNum/sum(hdiNum),3))
fig2=ggplot(un_data_hdi_category,aes(x="",y=hdiPerc,fill=hdicode))+geom_bar(stat="identity")+coord_polar(theta='y',start=0)+geom_text(aes(label = hdiPerc),position = position_stack(vjust = 0.5)) +scale_fill_brewer(palette="Set1")+theme_void()+facet_wrap(~region)
fig2
