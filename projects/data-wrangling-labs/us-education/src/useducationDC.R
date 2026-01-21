rm(list=ls()) # clear the environment
#-------Import necessary packages here-------------------#
library(tidyverse) #This is how you load a package in R
#------ Uploading PERMID --------------------------------#
PERMID <- "7183643" #Type your PERMID with the quotation marks
PERMID <- as.numeric(gsub("\\D", "", PERMID)) #Don't touch
set.seed(PERMID) #Don't touch
library(tidyverse)
library(lubridate)
library(janitor)
library(dplyr)
library(gridExtra)
library(readr)

schoolDataz=read_csv('schoolData.csv') %>% clean_names() %>%
  rename(
    total_students = total_students_all_grades_excludes_ae,          
    reduced_lunch_eligible = reduced_price_lunch_eligible_students,
    free_reduced = free_and_reduced_lunch_students,                    
    hispanic = hispanic_students,                     
    black = black_or_african_american_students,                           
    white = white_students,                            
    asian = asian_or_asian_pacific_islander_students                            
  )

# Filter the dataset for specific school levels and type
schoolData1 <- schoolDataz %>%
  filter(grepl("primary|middle|high|elementary|secondary", school_level, ignore.case = TRUE)) %>%
  filter(grepl("regular", school_type, ignore.case = TRUE)) %>% 
  select(-school_type)  # Remove the school_type column

cleanValues <- function(data) {
  # Replace any values that are just punctuation (e.g., †) with NA
  data <- data %>% mutate(across(everything(), ~ ifelse(grepl("^[[:punct:]]+$", .), NA, .)))
  
  # Convert columns with only numbers to numeric
  data <- type.convert(data, as.is = TRUE)
  
  return(data)
}

# Apply cleanValues() to schoolData1 and save the result as schoolData
schoolData <- cleanValues(schoolData1)

# Filter out rows where agency_name is missing
schoolData <- schoolData %>% filter(!is.na(agency_name))


districtData=read_csv('districtData.csv') %>% clean_names() %>% 
  rename(
    iep_students = individualized_education_program_students,
    total_teachers = full_time_equivalent_fte_teachers
  )
districtData1 <- cleanValues(districtData)

teacherSalaryData1=read_csv('teacherSalaryData.csv') %>% clean_names()
incomeData=read_csv('incomeData.csv') %>% clean_names()
countyIncomeData <- incomeData %>%
  filter(str_detect(geo_name, ", CA$")) %>%  # Keep rows where geo_name ends with ", CA"
  select(geo_fips, year, income, population) %>%  # Keep only specified columns
  mutate(income = as.numeric(income))
cpiData <- read_csv("CPIAUCSL.csv") %>% clean_names() 
cpiData=cpiData%>%
  mutate(date = ymd(date)) %>%                 # Ensure the date column is in Date format
  filter(month(date) == 8) %>%                # Filter rows where the month is August
  mutate(
    year = year(date),                        # Extract the year from the date
    cpi = cpiaucsl / cpiaucsl[year == 2023] * 100   # Scale CPI values so 2023 = 100
  ) %>%
  select(year, cpi)  


# Assuming schoolData is already loaded and cleaned

# Calculate the percentage for each demographic group
schoolData2 <- schoolData %>%
  mutate(
    asian_perc = asian / total_students ,
    black_perc = black / total_students ,
    hispanic_perc = hispanic / total_students ,
    white_perc = white / total_students ,
    free_reduced_perc = free_reduced / total_students ,
    migrant_students_perc = migrant_students / total_students 
  )

# Summarize the data at the district level
schoolData_summary1 <- schoolData2 %>% 
  group_by(agency_id_nces_assigned, year) %>%
  summarize(
    num_schools = n(),  # Number of schools
    num_students = sum(total_students, na.rm = TRUE),  # Total number of students
    charter_school_perc = mean(charter_school=="1-Yes", na.rm = TRUE) ,  # Percent charter schools
    title_i_perc = mean(school_wide_title_i=="1-Yes", na.rm = TRUE),  # Percent Title I schools
    asian_perc = weighted.mean(asian_perc, total_students, na.rm = TRUE),  # Weighted avg for Asian
    black_perc = weighted.mean(black_perc, total_students, na.rm = TRUE),  # Weighted avg for Black
    hispanic_perc = weighted.mean(hispanic_perc, total_students, na.rm = TRUE),  # Weighted avg for Hispanic
    white_perc = weighted.mean(white_perc, total_students, na.rm = TRUE),  # Weighted avg for White
    free_reduced_perc = weighted.mean(free_reduced_perc, total_students, na.rm = TRUE),  # Weighted avg for free/reduced lunch
    migrant_students_perc = weighted.mean(migrant_students/total_students, total_students, na.rm = TRUE),.groups='drop') 


# Perform a left join to keep only rows from schoolData_summary1
districtData2 <- schoolData_summary1%>%
  filter(!is.na(agency_id_nces_assigned)) %>%
  left_join(districtData1%>%
              filter(!is.na(agency_id_nces_assigned)), by = c("year", "agency_id_nces_assigned"))

name_cleaner = function(tstring, list_of_words) {
  tstring=str_replace_all(tstring,"-"," ")
  tstring =str_replace_all(tstring,"[[:punct:]]"," ")
  tstring=str_to_lower(tstring)
  wordpat=paste0("\\b(",paste(tolower(list_of_words),collapse='|'),")\\b")
  tstring=str_remove_all(tstring,regex(wordpat,ignore_case=TRUE))
  tstring=str_to_title(str_squish(tstring))
  return(tstring)
  
}



districtData3 <- districtData2 %>%
  mutate(
    agency_name = sapply(agency_name, name_cleaner, list_of_words = "district")
  ) 

# Clean the employer_name column in teacherSalaryData1
teacherSalaryData2 <- teacherSalaryData1 %>%
  mutate(
    employer_name = sapply(employer_name, name_cleaner, list_of_words = "district")
  )


# Perform a left join to retain only rows from districtData3
districtData4 <- districtData3 %>%
  left_join(teacherSalaryData2, 
            by = c("agency_name" = "employer_name", "year" = "year"))
districtData=districtData4 %>% 
  left_join(cpiData,by='year')

countyData1 <- districtData %>%
  group_by(year, county_number,county_name) %>%
  summarize(
    # Weighted averages for charter and Title I schools
    charter_school_perc = weighted.mean(charter_school_perc, num_schools, na.rm = TRUE),
    title_i_perc = weighted.mean(title_i_perc, num_schools, na.rm = TRUE),
    
    # Weighted average for teacher salary
    teacher_salary = weighted.mean(salary, total_teachers, na.rm = TRUE),
    
    # Weighted averages for student demographics
    asian_perc = weighted.mean(asian_perc, num_students, na.rm = TRUE),
    white_perc = weighted.mean(white_perc, num_students, na.rm = TRUE),
    black_perc = weighted.mean(black_perc, num_students, na.rm = TRUE),
    hispanic_perc = weighted.mean(hispanic_perc, num_students, na.rm = TRUE),
    free_reduced_perc = weighted.mean(free_reduced_perc, num_students, na.rm = TRUE),
    migrant_students_perc = weighted.mean(migrant_students_perc, num_students, na.rm = TRUE),
    
    # Totals for counts
    num_districts = n(),
    num_schools = sum(num_schools, na.rm = TRUE),
    num_staff = sum(total_staff, na.rm = TRUE),
    num_teachers = sum(total_teachers, na.rm = TRUE),
    num_students = sum(num_students, na.rm = TRUE)
  )
countyData2=countyData1 %>% mutate(county_number=as.numeric(county_number)) %>% 
  left_join(countyIncomeData %>% mutate(geo_fips=as.numeric(geo_fips)),by=c('county_number'='geo_fips','year'='year'))
countyData=countyData2 %>% 
  left_join(cpiData,by='year') %>% mutate(
    # Convert income and teacher_salary to 2023 dollars
    real_income = income * (100 / cpi),
    real_teacher_salary = teacher_salary * (100 / cpi)
  )



library(janitor)
library(dplyr)
nslzp_locale_table <- schoolData %>%
  # Remove rows with missing values in relevant columns
  filter(!is.na(national_school_lunch_program), !is.na(locale)) %>%
  
  # Standardize the national_school_lunch_program values
  mutate(
    national_school_lunch_program = case_when(
      national_school_lunch_program == "Yes under Community Eligibility Option (CEO)" ~ "Yes with CEO",
      national_school_lunch_program == "No" ~ "No",
      str_detect(national_school_lunch_program, regex("yes", ignore_case = TRUE))~ "Yes without CEO"
    ),
    # Simplify locale categories
    locale = case_when(
      str_detect(tolower(locale), "city") ~ "City",
      str_detect(tolower(locale), "suburb") ~ "Suburb",
      str_detect(tolower(locale), "town") ~ "Town",
      str_detect(tolower(locale), "rural") ~ "Rural",
      TRUE ~ locale
    )
  ) %>%group_by(locale) 
# Prepare the data
nslp_locale_table <- schoolData %>%
  # Remove rows with missing values in relevant columns
  filter(!is.na(national_school_lunch_program), !is.na(locale)) %>%
  
  # Standardize the national_school_lunch_program values
  mutate(
    national_school_lunch_program = case_when(
      national_school_lunch_program == "Yes under Community Eligibility Option (CEO)" ~ "Yes with CEO",
      national_school_lunch_program == "No" ~ "No",
      str_detect(national_school_lunch_program, regex("yes", ignore_case = TRUE))~ "Yes without CEO"
    ),
    # Simplify locale categories
    locale = case_when(
      str_detect(tolower(locale), "city") ~ "City",
      str_detect(tolower(locale), "suburb") ~ "Suburb",
      str_detect(tolower(locale), "town") ~ "Town",
      str_detect(tolower(locale), "rural") ~ "Rural",
      TRUE ~ locale
    )
  ) %>%group_by(locale) %>% 
  
  # Create a grouped tabyl object for year x national_school_lunch_program for each locale
  tabyl(year,national_school_lunch_program,locale) %>% adorn_percentages("row") %>%
  adorn_pct_formatting()
# Name the sub-tables by locale
names(nslp_locale_table)=c("City", "Rural","Suburb", "Town" )
# View the tabyl objects for each locale
salaryQuartilesData <- countyData %>%
  filter(!is.na(real_income)) %>%  # Exclude NA values in real_income
  group_by(year) %>%
  summarize(
    income_min = min(real_income, na.rm = TRUE),
    income_25 = quantile(real_income, 0.25, na.rm = TRUE),
    income_50 = median(real_income, na.rm = TRUE),
    income_75 = quantile(real_income, 0.75, na.rm = TRUE),
    income_max = max(real_income, na.rm = TRUE)
  )

# View the result
salaryQuartilesData

# Filter the data for relevant years and free/reduced lunch eligibility percentages
free_reduced_histogram_data <- schoolData %>% mutate(free_reduced_perc = free_reduced / total_students)  %>% 
  filter(year %in% c(1999,2004, 2009,2014, 2019)) %>%  # Filter for the specified years # Select relevant columns
  filter(!is.na(free_reduced_perc))   # Remove rows with NA values

# Create the histogram plot
free_reduced_histogram <- ggplot(free_reduced_histogram_data, aes(x=as.numeric(free_reduced_perc))) +
  geom_histogram(binwidth = .05, color = "black", fill = "red", alpha = 0.7) +
  facet_wrap(~year, ncol = 5) +  # Create side-by-side panels for each year
  labs(
    title = "Distribution of Free/Reduced Lunch Eligibility by Year",
    x = "Percentage of Students Eligible",
    y = "Number of Schools"
  ) + # Adjust x-axis
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 12, face = "bold"),
    plot.title = element_text(hjust = 0.5)
  )

# View the plot
free_reduced_histogram


# Step 1: Filter for 2019 and remove NAs
county_income_data_2019 <- countyData %>%
  filter(year == 2019)

# Step 2: Calculate quartile breakpoints using quantile function
quartile_values <- quantile(county_income_data_2019$real_income, 
                            probs = c(0, 0.25, 0.5, 0.75, 1), 
                            na.rm = TRUE)

# Step 3: Create the quartiles manually using CASE WHEN logic
county_income_quartiles_data <- county_income_data_2019 %>%
  mutate(
    quartile = case_when(
      real_income <= quartile_values[2] ~ 1,   # First quartile: lowest 25%
      real_income <= quartile_values[3] ~ 2,   # Second quartile: 25-50%
      real_income <= quartile_values[4] ~ 3,   # Third quartile: 50-75%
      real_income > quartile_values[4] ~ 4     # Fourth quartile: top 25%
    )
  ) 



# Step 3: Create the bar plot
county_income_plot <- ggplot(county_income_quartiles_data%>% mutate(quartile=as.factor(quartile)) %>% filter(!is.na(quartile)), aes(
  x = reorder(county_name, real_income),  # Order by real income
  y = real_income,
  fill = quartile  # Use quartiles for coloring
)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(
    values = c("skyblue", "lightgreen", "gold", "tomato"),
    name = "Income Quartile"
  ) +
  labs(
    title = "Average Real Income by County in 2019",
    x = "County",
    y = "Average Real Income (2019 dollars)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 8),  # Rotate x-axis labels
    plot.title = element_text(hjust = 0.5),
    legend.position = "right"
  )  # Flip axes for better visualization

# Display the plot
county_income_plot

# Step 1: Filter for 2019 data and exclude NAs in relevant columns
free_reduced_county_data <- countyData %>%
  filter(year == 2019, !is.na(free_reduced_perc))

# Step 2: Calculate the quartile breakpoints for real_income
quartile_values <- quantile(free_reduced_county_data$real_income, 
                            probs = c(0, 0.25, 0.5, 0.75, 1), 
                            na.rm = TRUE)

# Step 3: Assign quartiles to each county based on real_income
free_reduced_county_data <- free_reduced_county_data %>%
  mutate(
    quartile = case_when(
      real_income <= quartile_values[2] ~ 1,   # First quartile: lowest 25%
      real_income <= quartile_values[3] ~ 2,   # Second quartile: 25-50%
      real_income <= quartile_values[4] ~ 3,   # Third quartile: 50-75%
      real_income > quartile_values[4] ~ 4     # Fourth quartile: top 25%
    )
  )

# Step 4: Create a bar plot to show percent of students eligible for free/reduced lunch
free_reduced_county_plot <- ggplot(free_reduced_county_data, aes(
  x = reorder(county_name, free_reduced_perc), 
  y = free_reduced_perc,
  fill = factor(quartile)
)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("red", "blue", "green", "purple")) + 
  labs(
    title = "Percent of Students Eligible for Free/Reduced Lunch by County (2019)",
    x = "County",
    y = "Percent of Students Eligible for Free/Reduced Lunch",
    fill = "Income Quartile"
  )+
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 8),  # Rotate x-axis labels
    plot.title = element_text(hjust = 0.5),
    legend.position = "right"
  )   # Hide x-axis labels for clarity

# View the plot
print(free_reduced_county_plot)


# Step 1: Filter the data for 2019
school_data_2019 <- schoolData %>%mutate(asian_perc = asian / total_students ,
                                         black_perc = black / total_students ,
                                         hispanic_perc = hispanic / total_students ,
                                         white_perc = white / total_students ,
                                         free_reduced_perc = free_reduced / total_students ,) %>% 
  filter(year == 2019)

# Step 2: Create a function to generate scatter plots for each racial/ethnic group
create_scatter_plot <- function(race_column) {
  ggplot(school_data_2019, aes_string(x = race_column, y = "free_reduced_perc")) +
    geom_point(alpha = 0.6) +  # Scatter points with some transparency
    geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Fitted line with confidence interval
    labs(
      title = paste("Relationship between", race_column, "percentage and Free/Reduced Lunch eligibility"),
      x = paste(race_column, "percentage"),
      y = "Free/Reduced Lunch Eligibility Percentage"
    ) +theme_minimal() +
    theme(
      legend.position = "none",  # Remove the legend
      axis.title = element_text(size = 6),  # Make axis titles smaller
      axis.text = element_text(size = 6),    # Make axis tick labels smaller
      plot.title = element_text(size = 6),  # Make plot title smaller
      plot.margin = margin(5, 5, 5, 5)      # Adjust plot margins if necessary
    )
}


# Step 3: Create scatter plots for each racial/ethnic group
plot_asian <- create_scatter_plot("asian_perc")
plot_black <- create_scatter_plot("black_perc")
plot_hispanic <- create_scatter_plot("hispanic_perc")
plot_white <- create_scatter_plot("white_perc")

school_data_2019_with_total <- school_data_2019 %>%
  mutate(school_wide_title_i = factor(school_wide_title_i, levels = unique(school_wide_title_i))) %>%
  bind_rows(mutate(., school_wide_title_i = "Total"))

# Filter out NA for individual boxplots but keep them in "Total"
school_data_2019_filtered <- school_data_2019_with_total %>%
  filter(school_wide_title_i != "NA" | school_wide_title_i == "Total")

# Create the plot
ggplot(school_data_2019_filtered, aes(x = school_wide_title_i, y = free_reduced_perc, fill = school_wide_title_i)) +
  geom_boxplot() +
  scale_fill_brewer(palette = "Set3", name = "Title I Status") + # Add colors and legend
  labs(x = "School-Wide Title I Status", y = "Percentage of Free/Reduced Lunch Students", title = "Boxplots of Free/Reduced Lunch by Title I Status") +
  theme_minimal() +
  theme(legend.position = "right") # Position legend on the right
# Step 4: Combine all four plots into one figure
free_reduced_scatter_plot <- grid.arrange(plot_asian, plot_black, plot_hispanic, plot_white, ncol = 2)

# Display the plot
print(free_reduced_scatter_plot)

graddat=read_csv('graduationData.csv') %>% clean_names() %>% filter(!is.na(district_code)) %>% 
  filter(!is.na(school_code)) %>% mutate(state_school_id=paste0('CA-',county_code,district_code,'-',school_code)) %>% 
  mutate(year=as.numeric(substring(academic_year,1,4)))
skjfks=inner_join(schoolData ,graddat,by=c('year'='year','state_school_id'='state_school_id'))%>%
  mutate(across(all_of(c('regular_hs_diploma_graduates_rate','dropout_rate')), ~ na_if(., "*"))) %>% 
  mutate(regular_hs_diploma_graduates_rate=as.numeric(regular_hs_diploma_graduates_rate),dropout_rate=as.numeric(dropout_rate))



skjfks=skjfks %>% mutate(
  asian_perc = asian / total_students ,
  black_perc = black / total_students ,
  hispanic_perc = hispanic / total_students ,
  white_perc = white / total_students ,
  free_reduced_perc = free_reduced / total_students ,
  migrant_students_perc = migrant_students / total_students 
)
create_scatter_plotz <- function(race_column) {
  ggplot(skjfks %>% filter(!is.na(dropout_rate)), aes_string(x = race_column, y = "dropout_rate")) +
    geom_point(alpha = 0.6) +  # Scatter points with some transparency
    geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Fitted line with confidence interval
    labs(
      title = paste("Relationship between", race_column, "and Dropout rate"),
      x = paste(race_column,"percentage"),
      y = "Dropout rate"
    ) +theme_minimal() +
    theme(
      legend.position = "none",  # Remove the legend
      axis.title = element_text(size = 6),  # Make axis titles smaller
      axis.text = element_text(size = 6),    # Make axis tick labels smaller
      plot.title = element_text(size = 6),  # Make plot title smaller
      plot.margin = margin(5, 5, 5, 5)      # Adjust plot margins if necessary
    )
}
plot_asian <- create_scatter_plotz("asian_perc")
plot_black <- create_scatter_plotz("black_perc")
plot_hispanic <- create_scatter_plotz("hispanic_perc")
plot_white <- create_scatter_plotz("white_perc")
free_reduced_scatter_plot <- grid.arrange(plot_asian, plot_black, plot_hispanic, plot_white, ncol = 2)

# Display the plot
print(free_reduced_scatter_plot)

gradbytime <- skjfks %>% filter(year %in% c(2016,2018,2020, 2022)) %>%  # Filter for the specified years # Select relevant columns
  filter(!is.na(regular_hs_diploma_graduates_rate))   # Remove rows with NA values

# Create the histogram plot
grad_histogram <- ggplot(gradbytime, aes(x=as.numeric(regular_hs_diploma_graduates_rate)/100)) +
  geom_histogram(binwidth = .05, color = "black", fill = "red", alpha = 0.7) +
  facet_wrap(~year, ncol = 4) +  # Create side-by-side panels for each year
  labs(
    title = "Distribution of Free/Reduced Lunch Eligibility by Year",
    x = "Percentage of Students Eligible",
    y = "Number of Schools"
  ) + # Adjust x-axis
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 12, face = "bold"),
    plot.title = element_text(hjust = 0.5)
  )

ggplot(skjfks %>% filter(!is.na(dropout_rate)), aes_string(x = 'free_reduced_perc', y = "dropout_rate")) +
  geom_point(alpha = 0.6) +  # Scatter points with some transparency
  geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Fitted line with confidence interval
  labs(
    title = paste("Relationship between student eligible free/reduced lunch percentage and Dropout rate"),
    x = paste("percentage of free/reduced eligible"),
    y = "Dropout rate"
  ) +theme_minimal() +
  theme(
    legend.position = "none",  # Remove the legend
    axis.title = element_text(size = 6),  # Make axis titles smaller
    axis.text = element_text(size = 6),    # Make axis tick labels smaller
    plot.title = element_text(size = 6),  # Make plot title smaller
    plot.margin = margin(5, 5, 5, 5)      # Adjust plot margins if necessary
  )
