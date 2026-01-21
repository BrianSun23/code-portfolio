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

player_master_data=read_csv('Master.csv') %>% select(playerID,birthYear,birthCountry,nameFirst,nameLast,weight,height,bats,throws,debut,finalGame)
player_salary_data1=read_csv('Salaries.csv')
player_salary_data1=player_salary_data1%>% inner_join(player_master_data,by='playerID')
# Load the CPIAUCSL.csv file
cpi_data <- read_csv("CPIAUCSL.csv") %>%
  mutate(date = ymd(DATE)) %>%          # Convert the date column to a proper Date object
  filter(month(date) == 4) %>%          # Filter for April observations
  mutate(year = year(date)) %>%         # Extract the year from the date
  select(year, cpi = CPIAUCSL)             # Rename the column containing CPI values
cpi_2024_value <- cpi_data %>%
  filter(year == "2024") %>%
  pull(cpi)  # Extract the CPI value for 2024

cpi_data_2024 <- cpi_data %>%
  mutate(cpi = (cpi / cpi_2024_value) * 100)
player_salary_data2 <- player_salary_data1 %>%
  left_join(cpi_data_2024, by = c("yearID" = "year")) %>%  # Merge by year
  mutate(realSalary = (salary / cpi) * 100)  # Calculate real salary
# Load the Teams.csv file
teams_data <- read_csv("Teams.csv") %>%
  select(teamID, yearID, teamName = name, 
         worldSeriesWin = WSWin, 
         leagueWin = LgWin, 
         divisionWin = DivWin, 
         games = G, attendance)

# Join the data by teamID and yearID
player_data <- player_salary_data2 %>%
  inner_join(teams_data, by = c("teamID", "yearID"))

# Calculate numWorldSeriesWins
player_data2 <- player_data %>%
  group_by(playerID) %>%
  arrange(yearID) %>%  # Ensure data is ordered by year
  mutate(numWorldSeriesWins = cumsum(worldSeriesWin == "Y")) %>%  # Increment if World Series was won
  ungroup()

# Summarize average real salary by numWorldSeriesWins
world_series_salary_data <- player_data2 %>%
  group_by(numWorldSeriesWins) %>%
  summarize(realSalary = mean(realSalary, na.rm = TRUE)) %>%
  ungroup()

# Create the line plot
world_series_salary_plot <- ggplot(world_series_salary_data, aes(x = numWorldSeriesWins, y = realSalary)) +
  geom_line(color = "blue", size = 1.2) +  # Line plot with blue line
  geom_point(color = "red", size = 2) +   # Add points to emphasize each value
  labs(
    title = "Average Real Salary by Number of World Series Wins",
    x = "Number of World Series Wins",
    y = "Average Real Salary (in 2024 Dollars)"
  ) +
  theme_minimal()  # Use a clean theme

world_series_salary_plot 

# Summarize number of players born in each country (excluding the US)
birth_country_data <- player_data2 %>%
  filter(birthCountry != "United States") %>%  # Exclude US players
  group_by(birthCountry) %>%
  summarize(numPlayers = n()) %>%  # Count players by country
  ungroup() %>%
  arrange(desc(numPlayers)) %>% filter(birthCountry!='USA')  # Arrange from most to least players 

# Load necessary library
library(ggplot2)

# Create the horizontal bar plot
birth_country_plot <- ggplot(birth_country_data , aes(x = reorder(birthCountry, numPlayers), y = numPlayers)) +
  geom_bar(stat = "identity", fill = "steelblue") +  # Horizontal bars
  coord_flip() +  # Flip the axes for horizontal bars
  labs(
    title = "Number of Players Born in Each Country (Excluding the US)",
    x = "Country",
    y = "Number of Players"
  ) +
  theme_minimal()  # Use a clean theme

birth_country_plot


library(dplyr)

# Create the highestWin variable
player_data2 <- player_data2 %>%
  mutate(
    highestWin = case_when(
      worldSeriesWin == "Y" ~ "World Series",
      leagueWin == "Y" ~ "League",
      divisionWin == "Y" ~ "Division",
      TRUE ~ "None"
    )
  ) %>%
  group_by(playerID) %>%
  arrange(yearID, .by_group = TRUE) %>%
  mutate(
    # Calculate salary change correctly
    salaryChange = (lead(realSalary) - realSalary) / realSalary 
  ) %>%
  ungroup() 

# Summarize the mean salary change by highestWin category
highest_win_data <- player_data2 %>%
  group_by(highestWin) %>%
  summarize(averageSalaryChange = mean(salaryChange, na.rm = TRUE)) %>%
  ungroup()




highest_win_plot <- ggplot(highest_win_data, aes(x = highestWin, y = averageSalaryChange, fill = highestWin)) +
  geom_bar(stat = "identity", color = "black", width = 0.7) +  # Bar plot with black borders
  labs(
    title = "Average Change in Real Salary by Win Category",
    x = "Win Category",
    y = "Average Salary Change (%)"
  ) +
  scale_fill_brewer(palette = "Set2") +  # Nice color palette for bars
  theme_minimal() +                      # Clean theme
  theme(legend.position = "none")        # Remove legend

highest_win_plot


