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

geoid_nta_09 <- read_csv("GEOID_NTA.csv") %>% 
  clean_names()

geoid_nta_clean_09 <- geoid_nta_09 %>%
  select(geoid, nta_code, nta_name) %>%
  mutate(geoid = as.character(geoid))

acs_nta_09 <- acs_09 %>%
  left_join(geoid_nta_clean_09, by = c("GEOID" = "geoid"))

acs_nta_2009 <- acs_nta_09 %>%
  select(variable, estimate, moe, nta_code, nta_name) 

acs_nta_2009_clean <- acs_nta_2009 %>%
  pivot_wider(
    names_from = variable,
    values_from = estimate)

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

medians_nta_09 <- medians_09 %>%
  left_join(geoid_nta_clean_09, by = c("GEOID" = "geoid")) %>%
  select(nta_code, GEOID, variable, estimate)

medians_nta_wide_09 <- medians_nta_09 %>%
  pivot_wider(
    id_cols = c(GEOID, nta_code),
    names_from = variable,
    values_from = estimate
  )

acs_nta_medians_09 <- acs_nta_2009_clean %>%
  left_join(medians_nta_wide_09, by = "nta_code")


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

median_rent_nta_estimated_09 <- median_rent_nta_estimated_09 %>%
  sf::st_drop_geometry()

median_nta_estimated_09 <- median_rent_nta_estimated_09 %>%
  left_join(median_value_nta_estimated_09, by = "nta_code") %>%
  select(nta_code, median_rent_approx, median_home_value_approx)

median_nta_estimated_09_complete <- median_nta_estimated_09 %>%
  left_join(median_household_income_nta_estimated_09, by = "nta_code") %>%
  select(nta_code, median_rent_approx, median_home_value_approx, median_household_income_approx)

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

acs_nta_2009_cleaner <- acs_nta_2009_cleaner %>%
  sf::st_drop_geometry()

acs_nta_2009_NYC_sums <- acs_nta_2009_cleaner %>%
  mutate(nonwhite = (total_black + total_asian + total_americanindian + total_nativehawaiian + some_other + two_plus + two_plus_excluding_other + two_plus_including_other)) %>%
  mutate(college_educated = (total_female_bachelors + total_male_bachelors + male_doctorate + female_doctorate + female_professional + male_professional + female_masters + male_masters)) %>%
  mutate(low_income_households = (income_under_10k + income_10k_15k + income_15k_20k + income_20k_25k + income_25k_30k + income_30k_35k + income_35k_40k + income_40k_45k + income_45k_50k)) %>%
  select(nta_code, total_population, total_race, nonwhite, total_education, college_educated, total_households, low_income_households, total_occupants, total_renters, total_housing_units, vacant_units)

acs_nta_pct_09 <- acs_nta_2009_NYC_sums %>%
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

acs_nta_medians_final_09 <- acs_nta_pct_09 %>%
  left_join(median_nta_estimated_09_complete, by = "nta_code")

acs_nta_medians_09_FINAL <- acs_nta_medians_final_09 %>%
  mutate(
    median_nonwhite = median(nonwhite_pct, na.rm = TRUE),
    mean_college_educated = mean(college_educated_pct, na.rm = TRUE),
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
         nonwhite_pct, vacant_pct, median_rent_approx, median_home_value_approx, median_household_income_approx, median_nonwhite, mean_college_educated, median_low_income_households, median_renters, median_rent, median_home_value, median_household_income, median_vacant)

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

geoid_nta_24 <- read_csv("GEOID_NTA.csv") %>% 
  clean_names()

geoid_nta_clean_24 <- geoid_nta_24 %>%
  select(geoid, nta_code, nta_name) %>%
  mutate(geoid = as.character(geoid))

acs_nta_24 <- acs_24 %>%
  left_join(geoid_nta_clean_24, by = c("GEOID" = "geoid"))

acs_nta_2024 <- acs_nta_24 %>%
  select(variable, estimate, moe, nta_code, nta_name) 

acs_nta_2024_clean <- acs_nta_2024 %>%
  pivot_wider(
    names_from = variable,
    values_from = estimate)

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

medians_nta_24 <- medians_24 %>%
  left_join(geoid_nta_clean_24, by = c("GEOID" = "geoid")) %>%
  select(nta_code, GEOID, variable, estimate)

medians_nta_wide_24 <- medians_nta_24 %>%
  pivot_wider(
    id_cols = c(GEOID, nta_code),
    names_from = variable,
    values_from = estimate
  )

acs_nta_medians_24 <- acs_nta_2024_clean %>%
  left_join(medians_nta_wide_24, by = "nta_code") %>%
  mutate(
    median_gross_rent = as.numeric(median_gross_rent),
    median_home_value = as.numeric(median_home_value),
    total_renters = as.numeric(total_renters),
    total_owners = as.numeric(total_owners)
  )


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

median_rent_nta_estimated_24 <- median_rent_nta_estimated_24 %>%
  sf::st_drop_geometry()

median_nta_estimated_24 <- median_rent_nta_estimated_24 %>%
  left_join(median_value_nta_estimated_24, by = "nta_code")%>%
  select(nta_code, median_rent_approx, median_home_value_approx)

median_nta_estimated_24_complete <- median_nta_estimated_24 %>%
  left_join(median_household_income_nta_estimated_24, by = "nta_code") %>%
  select(nta_code, median_rent_approx, median_home_value_approx, median_household_income_approx)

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

acs_nta_2024_cleaner <- acs_nta_2024_cleaner %>%
  sf::st_drop_geometry()

acs_nta_2024_NYC_sums <- acs_nta_2024_cleaner %>%
  mutate(nonwhite = (total_black + total_asian + total_americanindian + total_nativehawaiian + some_other + two_plus + two_plus_excluding_other + two_plus_including_other)) %>%
  mutate(college_educated = (total_female_bachelors + total_male_bachelors + male_doctorate + female_doctorate + female_professional + male_professional + female_masters + male_masters)) %>%
  mutate(low_income_households = (income_under_10k + income_10k_15k + income_15k_20k + income_20k_25k + income_25k_30k + income_30k_35k + income_35k_40k + income_40k_45k + income_45k_50k + income_50k_60k + income_60k_75k)) %>%
  select(nta_code, total_population, total_race, nonwhite, total_education, college_educated, total_households, low_income_households, total_occupants, total_renters, total_housing_units, vacant_units)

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

acs_nta_medians_final_24 <- acs_nta_pct_24 %>%
  left_join(median_nta_estimated_24_complete , by = "nta_code")

acs_nta_medians_24_FINAL <- acs_nta_medians_final_24 %>%
  mutate(
    median_nonwhite = median(nonwhite_pct, na.rm = TRUE),
    mean_college_educated = mean(college_educated_pct, na.rm = TRUE),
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
         nonwhite_pct, vacant_pct, median_rent_approx, median_home_value_approx, median_household_income_approx, median_nonwhite, mean_college_educated, median_low_income_households, median_renters, median_rent, median_home_value, median_household_income, median_vacant)

write_csv(acs_nta_pct_24, file = "ACS_Indicators_2024.csv")



acs_nta_medians_09_24_FINAL <- acs_nta_medians_09_FINAL %>%
  left_join(acs_nta_medians_24_FINAL, by = "nta_code") 



Gentrification_anal <- acs_nta_medians_09_24_FINAL %>%
  mutate(Gentrification = case_when(
    median_household_income_approx.x > median_household_income.x ~ "Gentrifiable",
    median_household_income_approx.x < median_household_income.x ~ "Not Gentrifiable",
    TRUE ~ NA_character_
  )
  )


Gentrification_score <- Gentrification_anal %>%
  mutate(
    
    # 1. Median home value + education
    Median_home_value_score = case_when(
      Gentrification == "Gentrifiable" &
        ((median_home_value_approx.y - median_home_value_approx.x) /
           median_home_value_approx.x * 100) >
        ((median_home_value.y - median_home_value.x) /
           median_home_value.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 2. Rent + education
    Rent_value_score = case_when(
      Gentrification == "Gentrifiable" &
        ((median_rent_approx.y - median_rent_approx.x) /
           median_rent_approx.x * 100) >
        ((median_rent.y - median_rent.x) /
           median_rent.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 3. Rent + home value + education
    Rent_and_home_value_score = case_when(
      Gentrification == "Gentrifiable" &
        Median_home_value_score == 1 &
        Rent_value_score == 1 &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 4. Home value + vacancy + education
    Home_value_and_vacanct_score = case_when(
      Gentrification == "Gentrifiable" &
        Median_home_value_score == 1 &
        ((vacant_pct.y - vacant_pct.x) / vacant_pct.x * 100) >
        ((median_vacant.y - median_vacant.x) /
           median_vacant.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 5. Rent + vacancy + education
    Rent_and_vacancy_score = case_when(
      Gentrification == "Gentrifiable" &
        Rent_value_score == 1 &
        ((vacant_pct.y - vacant_pct.x) / vacant_pct.x * 100) >
        ((median_vacant.y - median_vacant.x) /
           median_vacant.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 6. Rent + home value + vacancy + education
    Rent_home_value_and_vacancy_score = case_when(
      Gentrification == "Gentrifiable" &
        Median_home_value_score == 1 &
        Rent_value_score == 1 &
        ((vacant_pct.y - vacant_pct.x) / vacant_pct.x * 100) >
        ((median_vacant.y - median_vacant.x) /
           median_vacant.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 7. Home value + income + education
    Home_value_and_income_score = case_when(
      Gentrification == "Gentrifiable" &
        Median_home_value_score == 1 &
        ((median_household_income_approx.y -
            median_household_income_approx.x) /
           median_household_income_approx.x * 100) >
        ((median_household_income.y - median_household_income.x) /
           median_household_income.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 8. Rent + income + education
    Rent_and_income = case_when(
      Gentrification == "Gentrifiable" &
        Rent_value_score == 1 &
        ((median_household_income_approx.y -
            median_household_income_approx.x) /
           median_household_income_approx.x * 100) >
        ((median_household_income.y - median_household_income.x) /
           median_household_income.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 9. Rent + home value + income + education
    Rent_home_value_and_income_score = case_when(
      Gentrification == "Gentrifiable" &
        Rent_value_score == 1 &
        Median_home_value_score == 1 &
        ((median_household_income_approx.y -
            median_household_income_approx.x) /
           median_household_income_approx.x * 100) >
        ((median_household_income.y - median_household_income.x) /
           median_household_income.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 10. Home value + vacancy + income + education
    Home_value_vacancy_and_income = case_when(
      Gentrification == "Gentrifiable" &
        Home_value_and_vacanct_score == 1 &
        ((median_household_income_approx.y -
            median_household_income_approx.x) /
           median_household_income_approx.x * 100) >
        ((median_household_income.y - median_household_income.x) /
           median_household_income.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 11. Rent + vacancy + income + education
    Rent_vacancy_and_income = case_when(
      Gentrification == "Gentrifiable" &
        Rent_and_vacancy_score == 1 &
        ((median_household_income_approx.y -
            median_household_income_approx.x) /
           median_household_income_approx.x * 100) >
        ((median_household_income.y - median_household_income.x) /
           median_household_income.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ),
    
    # 12. Rent + home value + vacancy + income + education
    Rent_home_value_vacancy_and_income = case_when(
      Gentrification == "Gentrifiable" &
        Rent_home_value_and_vacancy_score == 1 &
        ((median_household_income_approx.y -
            median_household_income_approx.x) /
           median_household_income_approx.x * 100) >
        ((median_household_income.y - median_household_income.x) /
           median_household_income.x * 100) &
        ((college_educated_pct.y - college_educated_pct.x) /
           college_educated_pct.x * 100) >
        ((mean_college_educated.y - mean_college_educated.x) /
           mean_college_educated.x * 100) ~ 1,
      TRUE ~ 0
    ))



Gentrification_score_sum <- Gentrification_score %>%
  mutate(
    Total_Gentrification_Score =
      Median_home_value_score +
      Rent_value_score +
      Rent_and_home_value_score +
      Home_value_and_vacanct_score +
      Rent_and_vacancy_score +
      Rent_home_value_and_vacancy_score +
      Home_value_and_income_score +
      Rent_and_income +
      Rent_home_value_and_income_score +
      Home_value_vacancy_and_income +
      Rent_vacancy_and_income +
      Rent_home_value_vacancy_and_income)


write_csv(Gentrification_score_sum, "Gentrification_Analysis_with_Identifiers.csv")

Gentrification_Analysis_Simplified <- Gentrification_score_sum %>%
  select(nta_code, Gentrification, Total_Gentrification_Score)

write_csv(Gentrification_Analysis_Simplified, "GentrificationScore_by_NTA.csv")
