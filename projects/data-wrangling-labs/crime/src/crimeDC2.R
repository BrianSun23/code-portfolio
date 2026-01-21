rm(list=ls())

##PermID
PERMID<-"7183643"
PERMID<-as.numeric(gsub("\\D","",PERMID))
set.seed(PERMID)
library(tidyverse)

library(janitor)
library(lubridate)
library(gridExtra)
library(stringr)
library(purrr)

crimeData_clean=read_csv("crimeData_clean.csv")
bureauPop=read_csv("bureauPop.csv")
crimes_by_month_data=crimeData_clean %>% mutate(month_occ=floor_date(date_occ,"month")) %>%group_by(month_occ) %>%  summarise(n=n())
crimes_by_month_plot=ggplot(crimes_by_month_data,aes(x=month_occ,y=n))+geom_line()+labs(title='LA Crime Incidents by Year')+xlab('Time')+ylab('# incidents')
crimes_by_month_plot
crime_race_counts=crimeData_clean %>% filter(!is.na(vict_race)) %>% tabyl(vict_race) %>% adorn_pct_formatting()

crime_bureau_per_capita=crimeData_clean %>% tabyl(bureau,violent_crime) %>% rename(nonviolent='0',violent='1') %>% merge(bureauPop) %>%  transform(nonviolent=((nonviolent/population)*1000),violent=((violent/population)*1000)) %>% select(-population) %>% adorn_totals('col')  %>% adorn_rounding(digits=2)


  # %>% summarise(n=n(),violent=sum(violent_crime),nonviolent=sum(n-violent),.by=bureau) %>%  
 # merge(bureauPop) %>% transform(violent=round((violent/population)*1000,2),nonviolent=round((nonviolent/population)*1000,2)) %>% mutate(Total=nonviolent+violent)
crime_by_weapon_percentages=crimeData_clean %>%transform(weapon_category=replace_na(weapon_category,'No Weapon or Unknown')) %>% tabyl(violent_crime,weapon_category) %>% adorn_totals(c("row")) %>% adorn_percentages("row") %>% adorn_pct_formatting() %>% adorn_rounding(digits=2) %>% select(violent_crime,blunt,body,firearm,sharp,other,'No Weapon or Unknown')
#%>%transform(weapon_category=replace_na(weapon_category,"Unknown")) %>% group_by(violent_crime,weapon_category)%>%summarise(n=n(),blunt=case_when(weapon_category=='blunt'~n(),.default=NA),body=case_when(weapon_category=='body'~n(),.default=NA),firearm=case_when(weapon_category=='firearm'~n(),.default=NA),other=case_when(weapon_category=='other'~n(),.default=NA),sharp=case_when(weapon_category=='sharp'~n(),.default=NA),Unknown=case_when(weapon_category=="Unknown"~n(),.default=0)) %>% distinct()
crimeData=as_tibble(crimeData_clean %>% 
                    #mutate(age_bin = cut(vict_age,breaks=c(0,15,25,35,45,55,65,Inf),
                    #labels=c('0-15','16-25','26-35','36-45','46-55','56-65','Over65'),.missing=NA)) 
                    mutate(age_bin=case_when(
                                             vict_age >= 0 & vict_age <= 15 ~ "0-15",
                                             
                                             vict_age >= 16 & vict_age <= 25 ~ "16-25",
                                             
                                             vict_age >= 26 & vict_age <= 35 ~ "26-35",
                                             
                                             vict_age >= 36 & vict_age <= 45 ~ "36-45",
                                             
                                             vict_age >= 46 & vict_age <= 55 ~ "46-55",
                                             
                                             vict_age >= 56 & vict_age <= 65 ~ "56-65",
                                             
                                             vict_age > 65 ~ "Over65",.default=NA))
                    %>% mutate(status=case_when(
  str_detect(status,"AA|JA")~'Arrested',
  str_detect(status,"IC")~'Investigation Ongoing',
  str_detect(status,"AO|JO")~'Other')))

crimeData_clean %>%group_by(status) %>% count()
trimeData=crimeData_clean %>% select(status,status_desc)

bureau_by_status_by_crime_percentages=crimeData %>% tabyl(bureau,status,violent_crime) %>% adorn_totals('row')%>% adorn_percentages() %>% adorn_pct_formatting() 
names(bureau_by_status_by_crime_percentages)=c('0','1')
age_bin_by_crime_percentages=crimeData %>% filter(!is.na(vict_age))%>% tabyl(age_bin,violent_crime) %>%adorn_totals("row") %>% adorn_percentages()%>% adorn_pct_formatting()
crime_by_age_bin_percentages=crimeData %>% filter(!is.na(vict_age))%>% tabyl(violent_crime,age_bin) %>%adorn_totals("row")%>% adorn_percentages()%>% adorn_pct_formatting() 

grid.table(crime_by_age_bin_percentages)
grid.table(age_bin_by_crime_percentages)
grid.table(crime_bureau_per_capita)
  
