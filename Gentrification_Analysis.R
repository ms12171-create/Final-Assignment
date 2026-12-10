library(tidyverse)
library(janitor)
library(tidycensus)

#census_api_key("f73898964b82e39ce9d901591cf27126126ed377")

variables_2009_acs5 <- load_variables(year = 2009,
               dataset = "acs5")

#B02001 - Get ACS Race by NTA data for 2000
acs_09 <- get_acs(
  geography = "tract",
  year = 2009,
  variables = c(
    total_population = "B01003_001",
    total_race = "B02001_001",
    total_white = "B02001_002",
    total_black = "B02001_003",
    total_americanindian = "B02001_004",
    total_asian = "B02001_005",
    total_nativehawaiian = "B02001_006",
    some_other = "B02001_007",
    two_plus = "B02001_008",
    two_plus_including_other = "B02001_009",
    two_plus_excluding_other = "B02001_010",
    total_education = "B15002_001",
    total_male_bachelors = "B15002_015",
    male_masters = "B15002_016",
    male_professional = "B15002_017",
    male_doctorate = "B15002_018",
    total_female_bachelors = "B15002_032",
    female_masters = "B15002_033",
    female_professional = "B15002_034",
    female_doctorate = "B15002_035",
    total_occupants = "B25003_001",
    total_owners = "B25003_002",
    total_renters = "B25003_003",
    total_households = "B19001_001",
    income_under_10k = "B19001_002",
    income_10k_15k = "B19001_003",
    income_15k_20k = "B19001_004",
    income_20k_25k = "B19001_005",
    income_25k_30k = "B19001_006",
    income_30k_35k = "B19001_007",
    income_35k_40k = "B19001_008",
    income_40k_45k = "B19001_009",
    income_45k_50k = "B19001_010",
    income_50k_60k = "B19001_011",
    income_60k_75k = "B19001_012",
    income_75k_100k = "B19001_013",
    income_100k_125k = "B19001_014",
    income_125k_150k = "B19001_015",
    income_150k_200k = "B19001_016",
    income_200k_plus = "B19001_017",
    total_housing_units = "B25002_001",
    vacant_units = "B25002_003"),
  state = "New York",
  county = c("New York", "Kings", "Queens", "Richmond", "Bronx"),
  geometry = TRUE,
  )
  
#Load GEOID to NTA data
geoid_nta_09 <- read_csv("GEOID_NTA.csv") %>% 
  clean_names()

#Clean GEOID data (Select necessary columns, make GEOID a character)
geoid_nta_clean_09 <- geoid_nta_09 %>%
  select(geoid, nta_code, nta_name) %>%
  mutate(geoid = as.character(geoid))

#Join ACS Data with GEOID data
acs_nta_09 <- acs_09 %>%
  left_join(geoid_nta_clean_09, by = c("GEOID" = "geoid"))

#Select necessary columns from joined dataset    
acs_nta_2009 <- acs_nta_09 %>%
  select(variable, estimate, moe, nta_code, nta_name) 

#Pivot wider (for summing values later)
acs_nta_2009_clean <- acs_nta_2009 %>%
  pivot_wider(
   names_from = variable,
   values_from = estimate)

#Pull necessary median values from ACS data
medians_09 <- get_acs(
  geography = "tract",
  variables = c(
    median_gross_rent = "B25064_001",
    median_home_value = "B25077_001",
    median_household_income = "B19013A_001"
  ),
  state = "NY",
  county = c("New York", "Kings", "Queens", "Richmond", "Bronx"),
  year = 2009,
  survey = "acs5"
)

#Join GEOID to NTA dataset with Median dataset
medians_nta_09 <- medians_09 %>%
  left_join(geoid_nta_clean_09, by = c("GEOID" = "geoid")) %>%
  select(nta_code, GEOID, variable, estimate)

#Pivot wider 
medians_nta_wide_09 <- medians_nta_09 %>%
  pivot_wider(
    id_cols = c(GEOID, nta_code),
    names_from = variable,
    values_from = estimate
  )

#Join with existing 2009 dataset
acs_nta_medians_09 <- acs_nta_2009_clean %>%
  left_join(medians_nta_wide_09, by = "nta_code")
  
#Create an adjusted average median gross rent
median_rent_nta_estimated_09 <- acs_nta_medians_09 %>%
  filter(
    !is.na(median_gross_rent),
    !is.na(total_renters),
    total_renters > 0
  ) %>%
  group_by(nta_code) %>%
  summarize(
    median_rent_approx = weighted.mean(
      as.numeric(median_gross_rent),
      as.numeric(total_renters)
    ),
    .groups = "drop"
  )

#Create an adjusted average median home value
median_value_nta_estimated_09 <- acs_nta_medians_09 %>%
  filter(
    !is.na(median_home_value),
    !is.na(total_owners),
    total_owners > 0
  ) %>%
  group_by(nta_code) %>%
  summarize(
    median_home_value_approx = weighted.mean(
      as.numeric(median_home_value),
      as.numeric(total_owners)
    ),
    .groups = "drop"
  )

#Create an adjusted average median household income
median_household_income_nta_estimated_09 <- acs_nta_medians_09 %>%
  filter(
    !is.na(median_household_income),
    !is.na(total_households),
    total_households > 0
  ) %>%
  group_by(nta_code) %>%
  summarize(
    median_household_income_approx = weighted.mean(
      as.numeric(median_household_income),
      as.numeric(total_households),
      na.rm = TRUE
    ),
    .groups = "drop"
  )

#Drop geometry column for join
median_rent_nta_estimated_09 <- median_rent_nta_estimated_09 %>%
  sf::st_drop_geometry()

#Join median rent and median household value 
median_nta_estimated_09 <- median_rent_nta_estimated_09 %>%
  left_join(median_value_nta_estimated_09, by = "nta_code") %>%
  select(nta_code, median_rent_approx, median_home_value_approx)

#Join previous join with median household income
median_nta_estimated_09_complete <- median_nta_estimated_09 %>%
  left_join(median_household_income_nta_estimated_09, by = "nta_code") %>%
  select(nta_code, median_rent_approx, median_home_value_approx, median_household_income_approx)

#Sum values per nta code
acs_nta_2009_cleaner <- acs_nta_2009_clean %>%
  group_by(nta_code) %>%
  summarize(total_population = sum(total_population, na.rm = TRUE),
            total_race = sum(total_race, na.rm = TRUE),
            total_white = sum(total_white, na.rm = TRUE),
            total_black = sum(total_black, na.rm = TRUE),
            total_americanindian = sum(total_americanindian, na.rm = TRUE),
            total_asian = sum(total_asian, na.rm = TRUE),
            total_nativehawaiian = sum(total_nativehawaiian, na.rm = TRUE),
            some_other = sum(some_other, na.rm = TRUE),
            two_plus = sum(two_plus, na.rm = TRUE),
            two_plus_including_other = sum(two_plus_including_other, na.rm = TRUE),
            two_plus_excluding_other = sum(two_plus_excluding_other, na.rm = TRUE),
            total_education = sum(total_education, na.rm = TRUE),
            total_male_bachelors = sum(total_male_bachelors, na.rm = TRUE),
            male_masters = sum(male_masters, na.rm = TRUE),
            male_professional = sum(male_professional, na.rm = TRUE),
            male_doctorate = sum(male_doctorate, na.rm = TRUE),
            total_female_bachelors = sum(total_female_bachelors, na.rm = TRUE),
            female_masters = sum(female_masters, na.rm = TRUE),
            female_professional = sum(female_professional, na.rm = TRUE),,
            female_doctorate = sum(female_doctorate, na.rm = TRUE),
            total_occupants = sum(total_occupants, na.rm = TRUE),
            total_owners = sum(total_owners, na.rm = TRUE),
            total_renters = sum(total_renters, na.rm = TRUE),
            total_households = sum(total_households, na.rm = TRUE),
            income_under_10k = sum(income_under_10k, na.rm = TRUE),
            income_10k_15k = sum(income_10k_15k, na.rm = TRUE),
            income_15k_20k = sum(income_15k_20k, na.rm = TRUE),
            income_20k_25k = sum(income_20k_25k, na.rm = TRUE),
            income_25k_30k = sum(income_25k_30k, na.rm = TRUE),
            income_30k_35k = sum(income_30k_35k, na.rm = TRUE),
            income_35k_40k = sum(income_35k_40k, na.rm = TRUE),
            income_40k_45k = sum(income_40k_45k, na.rm = TRUE),
            income_45k_50k = sum(income_45k_50k, na.rm = TRUE),  
            income_60k_75k = sum(income_60k_75k, na.rm = TRUE),
            income_75k_100k = sum(income_75k_100k, na.rm = TRUE),
            income_100k_125k = sum(income_100k_125k, na.rm = TRUE),
            income_125k_150k = sum(income_125k_150k, na.rm = TRUE),
            income_150k_200k = sum(income_150k_200k, na.rm = TRUE),
            income_200k_plus = sum(income_200k_plus, na.rm = TRUE),
            total_housing_units = sum(total_housing_units, na.rm = TRUE),
            vacant_units = sum(vacant_units, na.rm = TRUE),
            .groups = "drop"
  ) %>%
  filter(total_population >= 500)

#Drop geomtery for cleanliness
acs_nta_2009_cleaner <- acs_nta_2009_cleaner %>%
  sf::st_drop_geometry()

#Sum values into more general categories for analysis, select necessary columns
acs_nta_2009_NYC_sums <- acs_nta_2009_cleaner %>%
  mutate(nonwhite = (total_black + total_asian + total_americanindian + total_nativehawaiian + some_other + two_plus + two_plus_excluding_other + two_plus_including_other)) %>%
  mutate(college_educated = (total_female_bachelors + total_male_bachelors + male_doctorate + female_doctorate + female_professional + male_professional + female_masters + male_masters)) %>%
  mutate(low_income_households = (income_under_10k + income_10k_15k + income_15k_20k + income_20k_25k + income_25k_30k + income_30k_35k + income_35k_40k + income_40k_45k + income_45k_50k)) %>%
  select(nta_code, total_population, total_race, nonwhite, total_education, college_educated, total_households, low_income_households, total_occupants, total_renters, total_housing_units, vacant_units)

#Create percentages for relevant variables
acs_nta_pct_09 <- acs_nta_2009_NYC_sums %>%
  mutate(
    #Education
    college_educated_pct =
      ((college_educated) /
         total_education) * 100,
    
    #Income
    low_income_pct =
      ((low_income_households) / total_households) * 100,
    
    #Housing tenure
    renters_pct =
      (total_renters / total_occupants) * 100,
    
    #Race
    nonwhite_pct = (nonwhite / total_race) * 100,
    
    #Vacancy
    vacant_pct = (vacant_units / total_housing_units) * 100,
    
  ) %>%
  select(
    nta_code, total_population,
    college_educated_pct,
    low_income_pct,
    renters_pct,
    nonwhite_pct,
    vacant_pct)

#Join medians dataset with the cleaned acs dataset
acs_nta_medians_final_09 <- acs_nta_pct_09 %>%
  left_join(median_nta_estimated_09_complete, by = "nta_code")

#Find medians of each variable in the acs dataset
acs_nta_medians_09_FINAL <- acs_nta_medians_final_09 %>%
  mutate(
    median_nonwhite = median(nonwhite_pct, na.rm = TRUE),
    median_college_educated = median(college_educated_pct, na.rm = TRUE),
    median_low_income_households = median(low_income_pct, na.rm = TRUE),
    median_renters = median(renters_pct, na.rm = TRUE),
    median_rent = median(median_rent_approx, na.rm = TRUE),
    median_home_value = median(median_home_value_approx, na.rm = TRUE),
    median_household_income = median(median_household_income_approx, na.rm = TRUE),
    median_vacant = median(vacant_pct, na.rm = TRUE)
  ) %>%
  select(nta_code, total_population,
         college_educated_pct,
         low_income_pct,
         renters_pct,
         nonwhite_pct, vacant_pct, median_rent_approx, median_home_value_approx, median_household_income_approx, median_nonwhite, median_college_educated, median_low_income_households, median_renters, median_rent, median_home_value, median_household_income, median_vacant)

#Write a csv for 2009 indicators
write_csv(acs_nta_pct_09, file = "ACS_Indicators_2009.csv")


variables_2024_acs5 <- load_variables(year = 2024,
                                      dataset = "acs5") 
  
#Get ACS Race data for 2024
acs_24 <- get_acs(
  geography = "tract",
  year = 2024,
  variables = c(
    total_population = "B01003_001",
    total_race = "B02001_001",
    total_white = "B02001_002",
    total_black = "B02001_003",
    total_americanindian = "B02001_004",
    total_asian = "B02001_005",
    total_nativehawaiian = "B02001_006",
    some_other = "B02001_007",
    two_plus = "B02001_008",
    two_plus_including_other = "B02001_009",
    two_plus_excluding_other = "B02001_010",
    total_education = "B15002_001",
    total_male_bachelors = "B15002_015",
    male_masters = "B15002_016",
    male_professional = "B15002_017",
    male_doctorate = "B15002_018",
    total_female_bachelors = "B15002_032",
    female_masters = "B15002_033",
    female_professional = "B15002_034",
    female_doctorate = "B15002_035",
    total_occupants = "B25003_001",
    total_owners = "B25003_002",
    total_renters = "B25003_003",
    total_households = "B19001_001",
    income_under_10k = "B19001_002",
    income_10k_15k = "B19001_003",
    income_15k_20k = "B19001_004",
    income_20k_25k = "B19001_005",
    income_25k_30k = "B19001_006",
    income_30k_35k = "B19001_007",
    income_35k_40k = "B19001_008",
    income_40k_45k = "B19001_009",
    income_45k_50k = "B19001_010",
    income_50k_60k = "B19001_011",
    income_60k_75k = "B19001_012",
    total_housing_units = "B25002_001",
    vacant_units = "B25002_003"),
  state = "New York",
  county = c("New York", "Kings", "Queens", "Richmond", "Bronx"),
  geometry = TRUE,
)

#Load GEOID to NTA dataset
geoid_nta_24 <- read_csv("GEOID_NTA.csv") %>% 
  clean_names()

#Clean GEOID data (Select necessary columns, make GEOID a character)
geoid_nta_clean_24 <- geoid_nta_24 %>%
  select(geoid, nta_code, nta_name) %>%
  mutate(geoid = as.character(geoid))

#Join ACS Data with GEOID data
acs_nta_24 <- acs_24 %>%
  left_join(geoid_nta_clean_24, by = c("GEOID" = "geoid"))

#Select necessary columns in acs dataset
acs_nta_2024 <- acs_nta_24 %>%
  select(variable, estimate, moe, nta_code, nta_name) 

#Pivot wider (for summing later)
acs_nta_2024_clean <- acs_nta_2024 %>%
  pivot_wider(
    names_from = variable,
    values_from = estimate)

#Pull medians from ACS for 2024
medians_24 <- get_acs(
  geography = "tract",
  variables = c(
    median_gross_rent = "B25064_001",
    median_home_value = "B25077_001",
    median_household_income = "B19013A_001"
  ),
  state = "NY",
  county = c("New York", "Kings", "Queens", "Richmond", "Bronx"),
  year = 2024,
  survey = "acs5"
)

#Join medians data with GEOID to NTA data
medians_nta_24 <- medians_24 %>%
  left_join(geoid_nta_clean_24, by = c("GEOID" = "geoid")) %>%
  select(nta_code, GEOID, variable, estimate)

#Pivot wider
medians_nta_wide_24 <- medians_nta_24 %>%
  pivot_wider(
    id_cols = c(GEOID, nta_code),
    names_from = variable,
    values_from = estimate
  )

#Make columns numeric
acs_nta_medians_24 <- acs_nta_2024_clean %>%
  left_join(medians_nta_wide_24, by = "nta_code") %>%
  mutate(
    median_gross_rent = as.numeric(median_gross_rent),
    median_home_value = as.numeric(median_home_value),
    total_renters = as.numeric(total_renters),
    total_owners = as.numeric(total_owners)
  )

#Create an adjusted average median gross rent 
median_rent_nta_estimated_24 <- acs_nta_medians_24 %>%
  filter(
    !is.na(median_gross_rent),
    !is.na(total_renters),
    total_renters > 0
  ) %>%
  group_by(nta_code) %>%
  summarize(
    median_rent_approx = weighted.mean(
      as.numeric(median_gross_rent),
      as.numeric(total_renters)
    ),
    .groups = "drop"
  )


#Create an adjusted average median home value 
median_value_nta_estimated_24 <- acs_nta_medians_24 %>%
  filter(
    !is.na(median_home_value),
    !is.na(total_owners),
    total_owners > 0
  ) %>%
  group_by(nta_code) %>%
  summarize(
    median_home_value_approx = weighted.mean(
      as.numeric(median_home_value),
      as.numeric(total_owners)
    ),
    .groups = "drop"
  )


#Create an adjusted average median household income
median_household_income_nta_estimated_24 <- acs_nta_medians_24 %>%
  filter(
    !is.na(median_household_income),
    !is.na(total_households),
    total_households > 0
  ) %>%
  group_by(nta_code) %>%
  summarize(
    median_household_income_approx = weighted.mean(
      as.numeric(median_household_income),
      as.numeric(total_households),
      na.rm = TRUE
    ),
    .groups = "drop"
  )


#Drop geometry for join
median_rent_nta_estimated_24 <- median_rent_nta_estimated_24 %>%
  sf::st_drop_geometry()

#Join median rent and median household value 
median_nta_estimated_24 <- median_rent_nta_estimated_24 %>%
  left_join(median_value_nta_estimated_24, by = "nta_code")%>%
  select(nta_code, median_rent_approx, median_home_value_approx)

#Join previous dataset with household income
median_nta_estimated_24_complete <- median_nta_estimated_24 %>%
  left_join(median_household_income_nta_estimated_24, by = "nta_code") %>%
  select(nta_code, median_rent_approx, median_home_value_approx, median_household_income_approx)

#Sum variables per nta code
acs_nta_2024_cleaner <- acs_nta_2024_clean %>%
  group_by(nta_code) %>%
  summarize(total_population = sum(total_population, na.rm = TRUE),
            total_race = sum(total_race, na.rm = TRUE),
            total_white = sum(total_white, na.rm = TRUE),
            total_black = sum(total_black, na.rm = TRUE),
            total_americanindian = sum(total_americanindian, na.rm = TRUE),
            total_asian = sum(total_asian, na.rm = TRUE),
            total_nativehawaiian = sum(total_nativehawaiian, na.rm = TRUE),
            some_other = sum(some_other, na.rm = TRUE),
            two_plus = sum(two_plus, na.rm = TRUE),
            two_plus_including_other = sum(two_plus_including_other, na.rm = TRUE),
            two_plus_excluding_other = sum(two_plus_excluding_other, na.rm = TRUE),
            total_education = sum(total_education, na.rm = TRUE),
            total_male_bachelors = sum(total_male_bachelors, na.rm = TRUE),
            male_masters = sum(male_masters, na.rm = TRUE),
            male_professional = sum(male_professional, na.rm = TRUE),
            male_doctorate = sum(male_doctorate, na.rm = TRUE),
            total_female_bachelors = sum(total_female_bachelors, na.rm = TRUE),
            female_masters = sum(female_masters, na.rm = TRUE),
            female_professional = sum(female_professional, na.rm = TRUE),,
            female_doctorate = sum(female_doctorate, na.rm = TRUE),
            total_occupants = sum(total_occupants, na.rm = TRUE),
            total_owners = sum(total_owners, na.rm = TRUE),
            total_renters = sum(total_renters, na.rm = TRUE),
            total_households = sum(total_households, na.rm = TRUE),
            income_under_10k = sum(income_under_10k, na.rm = TRUE),
            income_10k_15k = sum(income_10k_15k, na.rm = TRUE),
            income_15k_20k = sum(income_15k_20k, na.rm = TRUE),
            income_20k_25k = sum(income_20k_25k, na.rm = TRUE),
            income_25k_30k = sum(income_25k_30k, na.rm = TRUE),
            income_30k_35k = sum(income_30k_35k, na.rm = TRUE),
            income_35k_40k = sum(income_35k_40k, na.rm = TRUE),
            income_40k_45k = sum(income_40k_45k, na.rm = TRUE),
            income_45k_50k = sum(income_45k_50k, na.rm = TRUE),
            income_50k_60k = sum(income_50k_60k, na.rm = TRUE),
            income_60k_75k = sum(income_60k_75k, na.rm = TRUE),
            total_housing_units = sum(total_housing_units, na.rm = TRUE),
            vacant_units = sum(vacant_units, na.rm = TRUE),
            .groups = "drop"
  ) %>%
  filter(total_population >= 500)

#Drop geometry for cleanliness
acs_nta_2024_cleaner <- acs_nta_2024_cleaner %>%
  sf::st_drop_geometry()

#Sum values into more general categories for analysis, select necessary columns
acs_nta_2024_NYC_sums <- acs_nta_2024_cleaner %>%
  mutate(nonwhite = (total_black + total_asian + total_americanindian + total_nativehawaiian + some_other + two_plus + two_plus_excluding_other + two_plus_including_other)) %>%
  mutate(college_educated = (total_female_bachelors + total_male_bachelors + male_doctorate + female_doctorate + female_professional + male_professional + female_masters + male_masters)) %>%
  mutate(low_income_households = (income_under_10k + income_10k_15k + income_15k_20k + income_20k_25k + income_25k_30k + income_30k_35k + income_35k_40k + income_40k_45k + income_45k_50k + income_50k_60k + income_60k_75k)) %>%
  select(nta_code, total_population, total_race, nonwhite, total_education, college_educated, total_households, low_income_households, total_occupants, total_renters, total_housing_units, vacant_units)

#Create percentages for relevant variables
acs_nta_pct_24 <- acs_nta_2024_NYC_sums %>%
  mutate(
    # Education
    college_educated_pct =
      ((college_educated) /
         total_education) * 100,
    
    # Income
    low_income_pct =
      ((low_income_households) / total_households) * 100,
    
    # Housing tenure
    renters_pct =
      (total_renters / total_occupants) * 100,
    
    # Race
    nonwhite_pct = (nonwhite / total_race) * 100,
    
    # Vacancy
    vacant_pct = (vacant_units / total_housing_units) * 100,
  ) %>%
  select(
    nta_code, total_population,
    college_educated_pct,
    low_income_pct,
    renters_pct,
    nonwhite_pct, vacant_pct)

#Join medians dataset with the cleaned acs dataset
acs_nta_medians_final_24 <- acs_nta_pct_24 %>%
  left_join(median_nta_estimated_24_complete , by = "nta_code")

#Find medians of each variable in the acs dataset
acs_nta_medians_24_FINAL <- acs_nta_medians_final_24 %>%
  mutate(
    median_nonwhite = median(nonwhite_pct, na.rm = TRUE),
    median_college_educated = median(college_educated_pct, na.rm = TRUE),
    median_low_income_households = median(low_income_pct, na.rm = TRUE),
    median_renters = median(renters_pct, na.rm = TRUE),
    median_rent = median(median_rent_approx, na.rm = TRUE),
    median_home_value = median(median_home_value_approx, na.rm = TRUE),
    median_household_income = median(median_household_income_approx, na.rm = TRUE),
    median_vacant = median(vacant_pct, na.rm = TRUE)
  ) %>%
  select(nta_code, total_population,
         college_educated_pct,
         low_income_pct,
         renters_pct,
         nonwhite_pct, vacant_pct, median_rent_approx, median_home_value_approx, median_household_income_approx, median_nonwhite, median_college_educated, median_low_income_households, median_renters, median_rent, median_home_value, median_household_income, median_vacant)

#Write CSV of 2024 indicators
write_csv(acs_nta_pct_24, file = "ACS_Indicators_2024.csv")


#Join ACS 2009 with ACS 2024 data
acs_nta_medians_09_24_FINAL <- acs_nta_medians_09_FINAL %>%
  left_join(acs_nta_medians_24_FINAL, by = "nta_code") 


#1. Identify NTAs vulnerable to gentrification in 2009
Gentrification_Analysis_Vulnerability <- acs_nta_medians_09_24_FINAL %>%
  mutate(
    
    #Housing affordability
    Affordable_2009 = case_when(
      
      (!is.na(median_rent_approx.x) &
         median_rent_approx.x < median_rent.x * 0.80) |
        
        (!is.na(median_home_value_approx.x) &
           median_home_value_approx.x < median_home_value.x * 0.80) ~ TRUE,
      
      !is.na(median_rent_approx.x) &
        !is.na(median_home_value_approx.x) ~ FALSE,
      
      TRUE ~ NA
    ),
    
    #Four vulnerability indicators
    High_Low_Income_2009 =
      if_else(
        !is.na(low_income_pct.x),
        low_income_pct.x > median_low_income_households.x,
        NA
      ),
    
    Low_College_2009 =
      if_else(
        !is.na(college_educated_pct.x),
        college_educated_pct.x < median_college_educated.x,
        NA
      ),
    
    High_Renters_2009 =
      if_else(
        !is.na(renters_pct.x),
        renters_pct.x > median_renters.x,
        NA
      ),
    
    High_Nonwhite_2009 =
      if_else(
        !is.na(nonwhite_pct.x),
        nonwhite_pct.x > median_nonwhite.x,
        NA
      ),
    
    #Count indicators met
    Vulnerability_Count_2009 = rowSums(
      across(c(
        High_Low_Income_2009,
        Low_College_2009,
        High_Renters_2009,
        High_Nonwhite_2009
      )),
      na.rm = TRUE
    ),
    
    # Count available indicators
    Available_Factors_2009 = rowSums(
      !is.na(pick(
        High_Low_Income_2009,
        Low_College_2009,
        High_Renters_2009,
        High_Nonwhite_2009
      ))
    ),
    
    # Final vulnerability classification
    Vulnerable_2009 = case_when(
      
      is.na(Affordable_2009) |
        Available_Factors_2009 < 3 ~ NA,
      
      Affordable_2009 &
        Vulnerability_Count_2009 >= 3 ~ TRUE,
      
      TRUE ~ FALSE
    )
  )


#2. Calculate housing-market changes
Gentrification_Analysis_Housing_Market_Changes <-
  Gentrification_Analysis_Vulnerability %>%
  mutate(
    
    #Convert 2024 NTA values into 2009 dollars
    median_rent_approx.y =
      median_rent_approx.y * 214.537 / 315.605,
    
    median_home_value_approx.y =
      median_home_value_approx.y * 214.537 / 315.605,
    
    # NTA real percentage changes
    NTA_Rent_Change =
      ((median_rent_approx.y - median_rent_approx.x) /
         median_rent_approx.x) * 100,
    
    NTA_Home_Value_Change =
      ((median_home_value_approx.y - median_home_value_approx.x) /
         median_home_value_approx.x) * 100
  )


# 3. Calculate regional median housing-market changes
Regional_Market_Changes <-
  Gentrification_Analysis_Housing_Market_Changes %>%
  summarize(
    
    Regional_Rent_Change =
      median(NTA_Rent_Change, na.rm = TRUE),
    
    Regional_Home_Value_Change =
      median(NTA_Home_Value_Change, na.rm = TRUE)
  )


# 4. Identify housing-market pressure
Gentrification_Analysis_Market_Pressure <-
  Gentrification_Analysis_Housing_Market_Changes %>%
  cross_join(Regional_Market_Changes) %>%
  mutate(
    
    Housing_Pressure = case_when(
      
      (!is.na(NTA_Rent_Change) &
         NTA_Rent_Change > Regional_Rent_Change) |
        
        (!is.na(NTA_Home_Value_Change) &
           NTA_Home_Value_Change > Regional_Home_Value_Change) ~ TRUE,
      
      !is.na(NTA_Rent_Change) &
        !is.na(NTA_Home_Value_Change) ~ FALSE,
      
      TRUE ~ NA
    )
  )


#5. Calculate demographic changes
Gentrification_Analysis_Demographic_Changes <-
  Gentrification_Analysis_Market_Pressure %>%
  mutate(
    
    #Change in college-educated population
    College_Change =
      college_educated_pct.y - college_educated_pct.x
  )


#6. Calculate real household income changes

Gentrification_Analysis_Income_Change <-
  Gentrification_Analysis_Demographic_Changes %>%
  mutate(
    
    #Convert 2024 household income into 2009 dollars
    Real_Income_2024 =
      median_household_income_approx.y * 214.537 / 315.605,
    
    #Real percentage change in household income
    Income_Change =
      ((Real_Income_2024 - median_household_income_approx.x) /
         median_household_income_approx.x) * 100
  )


#7. Calculate regional median demographic and income changes

Regional_Demographic_Changes <-
  Gentrification_Analysis_Income_Change %>%
  summarize(
  
    Regional_College_Change =
      median(College_Change, na.rm = TRUE),
    
    Regional_Income_Change =
      median(Income_Change, na.rm = TRUE)
  )


#8. Identify demographic change

Gentrification_Analysis_Demographic_Change_Identifier <-
  Gentrification_Analysis_Income_Change %>%
  cross_join(Regional_Demographic_Changes) %>%
  mutate(
    
    Demographic_Change = case_when(
      
      !is.na(College_Change) &
        !is.na(Income_Change) &
        College_Change > Regional_College_Change &
        Income_Change > Regional_Income_Change ~ TRUE,
      
      !is.na(College_Change) &
        !is.na(Income_Change) ~ FALSE,
      
      TRUE ~ NA
    )
  )


#9. Calculate initial socioeconomic conditions and final classification

Gentrification_Analysis_Total <-
  Gentrification_Analysis_Demographic_Change_Identifier %>%
  mutate(
    
    # Initial socioeconomic conditions in 2009
    High_Income_2009 = if_else(
      !is.na(median_household_income_approx.x),
      median_household_income_approx.x >
        median(median_household_income_approx.x, na.rm = TRUE),
      NA
    ),
    
    High_College_Educated_2009 = if_else(
      !is.na(college_educated_pct.x),
      college_educated_pct.x >
        median(college_educated_pct.x, na.rm = TRUE),
      NA
    ),
    
    #Final classification
    
    Gentrification_Status = case_when(
      
      #Advanced Gentrification
      (High_Income_2009 == TRUE |
         High_College_Educated_2009 == TRUE) &
        Housing_Pressure == TRUE &
        Demographic_Change == TRUE ~ "Advanced Gentrification",
      
      #Insufficient data
      is.na(Housing_Pressure) |
        is.na(Demographic_Change) |
        is.na(Vulnerable_2009) ~ "Insufficient Data",
      
      #Gentrifying
      Vulnerable_2009 == TRUE &
        Housing_Pressure == TRUE &
        Demographic_Change == TRUE ~ "Gentrifying",
      
      #At Risk of Gentrification
      Vulnerable_2009 == TRUE &
        Housing_Pressure == TRUE &
        Demographic_Change == FALSE ~ "At Risk of Gentrification",
      
      #Experiencing Market Appreciation
      Vulnerable_2009 == FALSE &
        Housing_Pressure == TRUE |
        Demographic_Change == TRUE ~ "Experiencing Market Appreciation or Demographic Change",
      
      #Less Significant Gentrification
      TRUE ~ "Less Significant Change"
  
    )
  )

write_csv(Gentrification_Analysis_Total, "Gentrification_Status_with_Identifiers.csv")

Gentrification_Analysis_Simplified <- Gentrification_Analysis_Total %>%
  select(nta_code, Gentrification_Status)

write_csv(Gentrification_Analysis_Simplified, "GentrificationStatus_by_NTA.csv")
