# =============================================================================
# INSTALL AND LOAD PACKAGES FOR THE R TRAINING
# =============================================================================
# We will use p_load() from the pacman package.
# p_load() installs a package if it is not already installed,
# and loads it if it is already available.

# Ensure the pacman package is installed
if (!require("pacman")) install.packages("pacman")

# Install and load packages used during the training
pacman::p_load(
  here,       # helps manage file paths relative to the R project
  tidyverse,  # data manipulation, tidying, visualisation and reading .csv files
  janitor,    # cleaning variable names and simple tabulations
  readxl,     # importing Excel .xls and .xlsx files
  haven,      # importing Stata .dta files
  lubridate,  # working with dates and times
  sf,         # modern spatial data objects
  sp,         # older S4 spatial data objects
  S7,         # newer R object-oriented system
  shiny,       # building interactive dashboards
  here,
  tidyverse,
  janitor,
  readxl,
  haven,
  lubridate,
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer     # export formatted tables to Word
)



# Create Main Folders

if(!dir.exists("Data")) dir.create("Data")
if(!dir.exists("scripts")) dir.create("scripts")
if(!dir.exists("outputs")) dir.create("outputs")



#MAKING NEW VARIABLES


census_data <- read.csv("Data/01_census_data.csv")

#Explore the structure of the data

dim(census_data)
str(census_data)
class(census_data)
names(census_data)
head(census_data)
tail(census_data)
glimpse(census_data)
slice_head(census_data, n = 10)
slice_tail(census_data, n = 10)

#THE SLICE MIN BELOW HAS AN ERROR_ ASK THOMAS AT BREAK

slice_min(census_data,census_data$Census_Age)

census_data |> 
  slice_min(Census_Age)

#RENAMING CHEATSHEETS

census_data <- rename (date = Census_date, community = PIN_Community_code, zone= Census_zone_number, 
                       block= Census_block_number, age= Census_Age, sex= Census_Sex, 
                       consent= Census_Consent, assent= Census_Assent)

#Use janitor package instead

census_data3 <- census_data |> clean_names()


#Making a new varaible: dplyr MUTATE


#using the mutate function = case_when function

census_data3 <- census_data3 |> mutate(
  census_age_grp
                                       = case_when(census_age<15 ~ "<15",
                                                   census_age>=15 & census_age <=17 ~ "15 - 17",
                                                   census_age>=18 & census_age <=24 ~ "18 - 24",
                                                   census_age>=25 & census_age <=29 ~ "25 - 29",
                                                   census_age>=30 & census_age <=39 ~ "30 - 39",
                                                   census_age>=40 & census_age <=49 ~ "40 - 49",
                                                   census_age>=50 & census_age <=59 ~ "50 - 59",
                                                   census_age>=60 ~ "60+",
                                                   TRUE ~ ))




#Select

census_data |> select (pin, Census_Age, Census_Sex)

#THIS ONE WITH AGR GROUP IS GIVING AN ERROR [WILL ASK THE MODERATOR LATER]
census_data3 |> select (pin, census_age, census_age_grp, census_sex)

#select everything apart from the pin

census_data3 |> select(c(-pin, -pin_community_code))



#SUMMARIZE() This below also failed; will follow up.

census_data3 |> summarise(mean_age = mean(census_age), 
                          min_age = min(census_age), 
                          max_age = max(census_age))
                          

#group_by + summarize

census_data3 |> group_by(census_sex, pin_community_code) |> 
  summarise(mean_age = mean(census_age),
            min_age = min(census_age),
            max_age = max (census_age))


#count





#filter
#count the number of males and females amog those whi are 15 years+

census_data3 |> filter(census_age>=15) |> count (census_sex, pin_community_code)




