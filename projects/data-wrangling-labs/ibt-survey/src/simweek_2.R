

rm(list=ls()) # clear the environment
#-------Import necessary packages here-------------------#
library(tidyverse) #This is how you load a package in R
#------ Uploading PERMID --------------------------------#
PERMID <- "7183643" #Type your PERMID with the quotation marks
PERMID <- as.numeric(gsub("\\D", "", PERMID)) #Don't touch
set.seed(PERMID) #Don't touch
#------- Answers ----------------------------------------#
#----number 1----#
library(tidyverse)
library(lubridate)
library(janitor)
library(dplyr)
library(gridExtra)
library(readr)

ibt_data=read_csv('ibt_data.csv') 
ibt_data1=(ibt_data %>% clean_names())[-c(1,2),]
ibt_data_finished=ibt_data1 %>% filter(finished==TRUE) %>% drop_na(english)
ibt_data2=ibt_data_finished %>% select(duration_in_seconds,finished,q65_page_submit,q66_page_submit,nationality,english)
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

#-----question 2----#
ibt_data_summary <- ibt_data_cleaned %>%
  group_by(nationality_category) %>%
  summarize(
    count = n(),
    percent_native_english = mean(english == TRUE, na.rm = TRUE) * 100
  )



df_long=ibt_data_cleaned%>%select(q65_page_submit,q66_page_submit,english) %>% 
  pivot_longer(
    cols = starts_with("q"), # Select columns that start with "q" (q65time, q66time)
    names_to = "question_type",
    values_to = "time"
  ) %>%
  mutate(time=as.numeric(time),
    question_type = recode(question_type, q65time = "Q65", q66time = "Q66"), # Rename question types
    english = as.factor(english) # Convert english to a factor for better labeling
  ) %>% filter(time<500)

# Create the boxplot
zz=ggplot(df_long, aes(x = question_type, y = as.numeric(time), fill = english)) +
  geom_boxplot() +
  labs(
    x = "Question Type",
    y = "Time",
    fill = "English (Binary)"
  ) +
  theme_minimal()

df_long=ibt_data_cleaned%>%select(q65_page_submit,q66_page_submit,nationality_category) %>% 
  pivot_longer(
    cols = starts_with("q"), # Select columns that start with "q" (q65time, q66time)
    names_to = "question_type",
    values_to = "time"
  ) %>%
  mutate(time=as.numeric(time),
         question_type = recode(question_type, q65time = "Q65", q66time = "Q66"), # Rename question types
         nationality_category = as.factor(nationality_category) # Convert english to a factor for better labeling
  ) %>% filter(time<500)
zz=ggplot(df_long, aes(x = question_type, y = as.numeric(time), fill = nationality_category)) +
  geom_boxplot() +
  labs(
    x = "Question Type",
    y = "Time",
    fill = "Nationality Category"
  ) +
  theme_minimal()
print(zz)