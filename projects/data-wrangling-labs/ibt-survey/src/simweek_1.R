rm(list=ls()) 
PERMID <- "7183643" 
PERMID <- as.numeric(gsub("\\D", "", PERMID))  
set.seed(PERMID) 

library(tidyverse)
library(lubridate)
library(janitor)
library(dplyr)
library(gridExtra)

ibt_data=read_csv('ibt_data.csv') 
ibt_data1=(ibt_data %>% clean_names())[-c(1,2),]
ibt_data_finished=ibt_data1 %>% filter(finished==TRUE) %>% drop_na(english)
ibt_data2=ibt_data_finished %>% select(duration_in_seconds,finished,q65_page_submit,q66_page_submit,nationality,english)
nationality_count=ibt_data2 %>% summarise(n=n(),.by=nationality)
ibt_data_cleaned <- ibt_data2 %>%
  
  mutate(
    
    nationality_category = case_when(
      
      str_detect(nationality, regex("russian", ignore_case = TRUE)) ~ "Not_USA",
      
      str_detect(nationality, regex("american|USA|us|u\\.s\\.|u\\.s\\.citizen|united states", ignore_case = TRUE)) ~ "USA",
      
      is.na(nationality) |
        
        str_detect(nationality, regex("white|asian|black|african|af|citizen|hispanic|middle-eastern|pacific islander", ignore_case = TRUE)) ~ "Other",
      
      TRUE ~ "Not_USA"
      
    )
    
  )


nationality_count_cleaned <- ibt_data_cleaned %>%
  group_by(nationality_category) %>%
  summarise(n = n()) %>%
  arrange(desc(n))

q65_avg <- mean(as.numeric(ibt_data_cleaned$q65_page_submit), na.rm = TRUE)


# 
# nationality_q65_stat <- ibt_data_cleaned %>%
#   filter(!is.na(q65_page_submit)) %>% 
#   group_by(nationality_category) %>%
#   summarise(above_average = sum(q65_page_submit>avg_q65,na.rm=TRUE), .groups = "drop")



nationality_q65_stat <- ibt_data_cleaned %>% mutate(q65_indicator = ifelse(as.numeric(q65_page_submit) >= q65_avg, "above_average", "below_average")) %>% 
  group_by(nationality_category) %>%
  summarise(
    above_average = sum(q65_indicator == "above_average", na.rm = TRUE),
    below_average = sum(q65_indicator == "below_average", na.rm = TRUE),
    total = n(),
    .groups = "drop"
  )  

totals <- ibt_data_cleaned %>%mutate(q65_indicator = ifelse(as.numeric(q65_page_submit) >= q65_avg, "above_average", "below_average")) %>% 
  summarise(
    above_average = sum(q65_indicator == "above_average", na.rm = TRUE),
    below_average = sum(q65_indicator == "below_average", na.rm = TRUE),
    total = n(),
    nationality_category='Total'
  ) 

# Combine tables
nationality_q65_stat <- bind_rows(nationality_q65_stat, totals)

nationality_q65_stat <- nationality_q65_stat %>%  mutate(above_average=as.numeric(above_average),below_average=as.numeric(below_average)) %>% 
  select(nationality_category, above_average, below_average) %>% rename(nationality=nationality_category) %>% adorn_percentages() 




q66_avg <- mean(as.numeric(ibt_data_cleaned$q66_page_submit), na.rm = TRUE)

nationality_q66_stat <- ibt_data_cleaned %>% mutate(q66_indicator = ifelse(as.numeric(q66_page_submit) >= q66_avg, "above_average", "below_average")) %>% 
  group_by(nationality_category) %>%
  summarise(
    above_average = sum(q66_indicator == "above_average", na.rm = TRUE),
    below_average = sum(q66_indicator == "below_average", na.rm = TRUE),
    total = n(),
    .groups = "drop"
  )

totals <- ibt_data_cleaned %>%mutate(q66_indicator = ifelse(as.numeric(q66_page_submit) >= q66_avg, "above_average", "below_average")) %>% 
  summarise(
    above_average = sum(q66_indicator == "above_average", na.rm = TRUE),
    below_average = sum(q66_indicator == "below_average", na.rm = TRUE),
    total = n(),
    nationality_category='Total'
  ) 

# Combine tables
nationality_q66_stat <- bind_rows(nationality_q66_stat, totals)

nationality_q66_stat <- nationality_q66_stat %>% mutate(above_average=as.numeric(above_average),below_average=as.numeric(below_average)) %>% 
  select(nationality_category, above_average, below_average) %>% rename(nationality=nationality_category) %>% adorn_percentages()

grid.table(nationality_count_cleaned)
grid.table(nationality_q65_stat)
grid.table(nationality_q66_stat)



plot1=ggplot(nationality_q65_stat %>% filter(!nationality=='Total'),aes(x=nationality,y=below_average))+geom_bar(stat='identity',position='dodge')+scale_y_continuous(name ="percentage", limits=c(0,1))+ggtitle('Q65 above average response %')
plot2=ggplot(nationality_q65_stat %>% filter(!nationality=='Total'),aes(x=nationality,y=above_average))+geom_bar(stat='identity',position='dodge')+scale_y_continuous(name ="percentage", limits=c(0,1))+ggtitle('Q65 below average response %')
plot3=ggplot(nationality_q66_stat %>% filter(!nationality=='Total'),aes(x=nationality,y=below_average))+geom_bar(stat='identity',position='dodge')+scale_y_continuous(name ="percentage", limits=c(0,1))+ggtitle('Q66 above average response %')
plot4=ggplot(nationality_q66_stat %>% filter(!nationality=='Total'),aes(x=nationality,y=above_average))+geom_bar(stat='identity',position='dodge')+scale_y_continuous(name ="percentage", limits=c(0,1))+ggtitle('Q66 below average response %')
grid.arrange(plot1, plot2,plot3,plot4, ncol=2)