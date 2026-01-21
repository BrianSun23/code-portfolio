rm(list=ls()) 
PERMID <- "7183643" 
PERMID <- as.numeric(gsub("\\D", "", PERMID))  
set.seed(PERMID) 

library(tidyverse)
library(lubridate)
library(janitor)
library(dplyr)
library(gridExtra)

olympic_medals_data1=read_csv('olympic_medals_data.csv') %>% clean_names() %>% separate(games,c('year','season'))

olympic_medals_data2=olympic_medals_data1 %>% mutate(
  sport = str_extract(event, "^[^']+(?= Men's| Women's| Mixed)"),
  sex = case_when(
    str_detect(event, "Men's") ~ "Men",
    str_detect(event, "Women's") ~ "Women",
    str_detect(event, "Mixed") ~ "Mixed"
  ),
  event = str_remove(event, "^[^']+(Men's|Women's|Mixed) ")
)
olympic_athletes_data=read_csv('olympic_athletes_data.csv') %>% clean_names()

noc_regions=read_csv('noc_regions.csv')
olympic_medals_data3 <- olympic_medals_data2 %>%
  left_join(noc_regions, by = c("noc"='NOC'),relationship='many-to-many') %>%
  rename(country = region) %>%          # Rename the region column to country
  select(-notes) %>%                    # Remove the notes column
  clean_names()

olympic_data <- olympic_athletes_data %>%
  mutate(
    year = as.character(year),
    last_name = str_extract(name, "\\b\\w+$"),
    first_initial = str_sub(name, 1, 1),        
    name_short = str_c(first_initial, ". ", last_name)  
  ) %>%
  right_join(
    olympic_medals_data3 %>%
      mutate(year = as.character(year)) %>%  # Ensure `year` is also character here
      rename(name_short = name),
    by = c("name_short", "year", "sport", "country")
  ) %>%
  select(-sex.x, -name_short, -first_initial, -last_name) %>%
  rename(
    sex = sex.y,  
    name = name   
  ) %>% 
  mutate(year = as.numeric(year)) %>%  
  select(
    name, age, height, weight, year, sport, country, noc, id, team,
    event, medal, season, sex
  )

gdp_data <- read_csv("gdpData.csv") %>%
  rename_with(tolower) %>%
  rename(country = `country or area`) %>%
  mutate(population = population * 1000) %>%
  mutate(gdp_per_capita = gdp / population)



#---part b---#

olympic_country_data <- olympic_data %>%
  filter(!is.na(country)) %>%
  group_by(country, season, noc,sport) %>%
  summarise(numMedals = sum(!is.na(medal)))

#---part c---#
olympic_gdp_data <- olympic_country_data %>%
  left_join(
    gdp_data %>%
      mutate(gdp_per_capita = gdp / population) %>%  
      select(noc, year, gdp, population, gdp_per_capita),  
    by = c("noc", "year")
  ) %>%
  group_by(year, season) %>%
  mutate(
    totalMedals = sum(numMedals, na.rm = TRUE),  
    totalGDP = sum(gdp, na.rm = TRUE),           
    totalPopulation = sum(population, na.rm = TRUE)  
  ) %>%
  mutate(
    medalsPerc = numMedals / totalMedals,        
    gdpPerc = gdp / totalGDP,                    
    populationPerc = population / totalPopulation  
  ) %>% 
  select(country, year, season, numMedals, noc, gdp, population, gdp_per_capita,
         medalsPerc, gdpPerc, populationPerc) %>%
  ungroup()  

filtered_data <- olympic_gdp_data %>%
  filter(year >= 2010 & year <= 2016)



olympic_gdp_perc_plot <- ggplot(filtered_data, aes(x = gdpPerc, y = medalsPerc)) +
  
  geom_point() +
  
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +  # Line with slope 1
  
  geom_text(
    
    aes(label = ifelse(gdpPerc >= 0.05 | medalsPerc >= 0.05, noc, "")),
    
    hjust = -0.1, vjust = 0.5, size = 3  # Label countries with at least 5% GDP or medals
    
  ) +
  
  facet_wrap(year ~ season) +  # Create one plot per year and season
  
  labs(
    
    title = "Percentage of GDP vs Percentage of Medals Won (2010-2016 Olympics)",
    
    x = "Percentage of GDP",
    
    y = "Percentage of Medals Won"
    
  ) +
  
  theme_minimal()  # Use a clean theme



# Save the plot

ggsave("olympic_gdp_perc_plot.png", plot = olympic_gdp_perc_plot, width = 10, height = 6)



#----part e----#

olympic_pop_perc_plot <- ggplot(filtered_data, aes(x = populationPerc, y = medalsPerc)) +
  
  geom_point() +  # Add points for each country
  
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "blue") +  # Line with slope 1
  
  geom_text(
    
    aes(label = ifelse(populationPerc >= 0.05 | medalsPerc >= 0.05, noc, "")),
    
    hjust = -0.1, vjust = 0.5, size = 3  # Label countries with at least 5% population or medals
  ) +
  
  facet_wrap(year ~ season) +  # Create one plot per year and season
  
  labs(
    
    title = "Percentage of Population vs Percentage of Medals Won (2010-2016 Olympics)",
    
    x = "Percentage of Population",
    
    y = "Percentage of Medals Won"
    
  ) +
  
  theme_minimal()  # Use a clean theme

olympic_pop_perc_plot
olympic_gdp_perc_plot

# Save the plot

ggsave("olympic_pop_perc_plot.png", plot = olympic_pop_perc_plot, width = 10, height = 6)

ggplot(olympic_country_data %>% filter(country=='China') %>% filter(season=='Summer'),aes(y=numMedals,x=year))+geom_line()
ggplot(olympic_country_data %>%filter(country=='China') %>% filter(season=='Summer') ,aes(x=numMedals,y=sport))+geom_bar(stat='identity')+ggtitle(label='Chinese Medal Performance by Sport in Summer Games')
