#PRACTICE SESSION DAY 2

library(tidyverse)
library(janitor)

census_data <- read_excel("data/01_census_data.xlsx") |>
  clean_names()


census_data <- census_data |>
  mutate(
    # Sex
    male = census_sex == 1,
    female = census_sex == 2,
    
    # Age
    age_15_17 = between(census_age, 15, 17),
    adult = census_age >= 18,
    
    # Consent / assent
    consented = census_consent == 1,
    assented = census_assent == 1
  )

glimpse(census_data)
