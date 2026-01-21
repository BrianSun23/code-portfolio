rm(list=ls()) 
PERMID <- "7183643" 
PERMID <- as.numeric(gsub("\\D", "", PERMID))  
set.seed(PERMID) 

library(tidyverse)
library(lubridate)
library(janitor)
library(dplyr)
library(gridExtra)

realEstateData = read_csv("realEstateData.csv") %>% mutate(year = year(as.Date(prev_sold_date, format = "%Y-%m-%d")))

zipData = read_csv("zipData.csv") %>% subset(state_id %in% state.abb) %>%
  select("zip", "city", "state_name", "state_fips", "county_fips", "county_name") 

incomeData = read_csv("incomeData.csv") %>%
  clean_names() %>%
  mutate(year = as.numeric(year)) %>%
  mutate(income = as.numeric(income)) %>%
  mutate(population = as.numeric(population))

realEstateZipData = realEstateData %>%
  left_join(zipData, by = c("zip_code" = "zip")) %>%
  select(-city.y, -state_name) %>%
  rename(city = city.x)

realEstateIncomeData = realEstateZipData %>%
  mutate(geo_fips = paste0(state_fips, county_fips)) %>%
  inner_join(incomeData, by = c("geo_fips" = "geo_fips", "year" = "year")) 

priceIncomeData = realEstateIncomeData %>%
  filter(status == "for_sale") %>%
  group_by(state) %>%
  summarise(
    price_by_income = median(price / income, na.rm = TRUE),
    price = median(price, na.rm = TRUE)
  ) %>%
  ungroup()

us_price = realEstateIncomeData %>%
  filter(status == "for_sale") %>%
  summarise(price_by_income = median(price / income, na.rm = TRUE),
    price = median(price, na.rm = TRUE)
  ) %>%
  mutate(
    state = "United States",
    above_below_us_price = "US Median",
    above_below_us_price_by_income = "US Median"
  )

us_price_value = us_price$price
us_price_by_income_value = us_price$price_by_income

priceIncomeData = priceIncomeData %>%
  mutate(
    above_below_us_price = if_else(price > us_price_value, "Above US Median", "Below US Median"),
    above_below_us_price_by_income = if_else(price_by_income > us_price_by_income_value, "Above US Median", "Below US Median")
  )

priceIncomeData = bind_rows(priceIncomeData, us_price) %>%
  select(state, price, price_by_income, above_below_us_price, above_below_us_price_by_income)

pricePlot=priceIncomeData %>% ggplot(aes(x=reorder(state,price),y=price,fill=above_below_us_price))+geom_bar(stat='identity')+geom_text(aes(label=state),just=0,vjust=0)+labs(title='Median Home Price',x='State',y='Price')+
  theme_minimal()
pricePlot
priceByIncomePlot=priceIncomeData %>% ggplot(aes(x=reorder(state,price_by_income),y=price_by_income,fill=above_below_us_price_by_income))+geom_bar(stat='identity')+geom_text(aes(label=state),just=0,vjust=0)+labs(title='Median Home Price To Average Income Ratio',x='State',y='Median Price to Average Income Ratio')+
  theme_minimal()
priceByIncomePlot
