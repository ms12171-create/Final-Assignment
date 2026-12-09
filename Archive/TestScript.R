Gentrification_Analysis_Vulnerability <- acs_nta_medians_09_24_FINAL %>%
  mutate(
    
    # Housing affordability
    Affordable_2009 = case_when(
      
      (!is.na(median_rent_approx.x) &
         median_rent_approx.x < median_rent.x * 0.80) |
        
        (!is.na(median_home_value_approx.x) &
           median_home_value_approx.x < median_home_value.x * 0.80) ~ TRUE,
      
      !is.na(median_rent_approx.x) &
        !is.na(median_home_value_approx.x) ~ FALSE,
      
      TRUE ~ NA
    ),
    
    # Four vulnerability indicators
    
    High_Low_Income_2009 =
      if_else(!is.na(low_income_pct.x),
              low_income_pct.x > median_low_income_households.x,
              NA),
    
    Low_College_2009 =
      if_else(!is.na(college_educated_pct.x),
              college_educated_pct.x < median_college_educated.x,
              NA),
    
    High_Renters_2009 =
      if_else(!is.na(renters_pct.x),
              renters_pct.x > median_renters.x,
              NA),
    
    High_Nonwhite_2009 =
      if_else(!is.na(nonwhite_pct.x),
              nonwhite_pct.x > median_nonwhite.x,
              NA),
    
    # Count indicators met
    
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

Gentrification_Analysis_Housing_Market_Changes <- Gentrification_Analysis_Vulnerability %>%
  mutate(
    
    # Convert 2024 values into 2009 dollars
    
    median_rent_approx.y =
      median_rent.y * 214.537/315.605, #CPI 2009/CPI 2024
    
    median_home_value_approx.y =
      median_home_value.y * 214.537/315.605,
    
    # NTA real percentage changes
    
    NTA_Rent_Change =
      ((median_rent_approx.y - median_rent_approx.x) /
         median_rent_approx.x) * 100,
    
    NTA_Home_Value_Change =
      ((median_home_value_approx.y - median_home_value_approx.x) /
         median_home_value_approx.x) * 100
  )

Regional_Market_Changes <- Gentrification_Analysis_Housing_Market_Changes %>%
  summarize(
    Regional_Rent_Change =
      median(NTA_Rent_Change, na.rm = TRUE),
    
    Regional_Home_Value_Change =
      median(NTA_Home_Value_Change, na.rm = TRUE)
  )

Gentrification_Analysis_Market_Pressure <- Gentrification_Analysis_Housing_Market_Changes %>%
  cross_join(Regional_Market_Changes) %>%
  mutate( Housing_Pressure = case_when(
    
    (!is.na(NTA_Rent_Change) &
       NTA_Rent_Change > Regional_Rent_Change) |
      (!is.na(NTA_Home_Value_Change) &
         NTA_Home_Value_Change > Regional_Home_Value_Change) ~ TRUE,
    
    !is.na(NTA_Rent_Change) &
      !is.na(NTA_Home_Value_Change) ~ FALSE,
    
    TRUE ~ NA
  )
  )

Gentrification_Analysis_Demographic_Changes <- Gentrification_Analysis_Market_Pressure %>%
  mutate(
    
    # Change in college-educated population
    # This is percentage-point change
    
    College_Change =
      college_educated_pct.y - college_educated_pct.x
  )

# Calculate real income change

Gentrification_Analysis_Income_Change <- Gentrification_Analysis_Demographic_Changes %>%
  mutate(
    
    Real_Income_2024 =
      median_household_income_approx.y * 214.537/315.605,
    
    Income_Change =
      ((Real_Income_2024 - median_household_income_approx.x) /
         median_household_income_approx.x) * 100
  )

Regional_Demographic_Changes <- Gentrification_Analysis_Income_Change %>%
  summarize(
    Regional_College_Change =
      median(College_Change, na.rm = TRUE),
    
    Regional_Income_Change =
      median(Income_Change, na.rm = TRUE)
  )

Gentrification_Analysis_Demographic_Change_Identifier <- Gentrification_Analysis_Income_Change %>%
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

Gentrification_Analysis_Total <- Gentrification_Analysis_Demographic_Change_Identifier %>%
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
    
    # Final classification
    
    Gentrification_Status = case_when(
      
      # Insufficient data
      is.na(Housing_Pressure) |
        is.na(Demographic_Change) ~ "Insufficient Data",
      
      # Advanced Gentrification
      (High_Income_2009 == TRUE |
         High_College_Educated_2009 == TRUE) &
        Housing_Pressure == TRUE &
        Demographic_Change == TRUE ~ "Advanced Gentrification",
      
      # Gentrifying
      Vulnerable_2009 == TRUE &
        Housing_Pressure == TRUE &
        Demographic_Change == TRUE ~ "Gentrifying",
      
      # At Risk of Gentrification
      Vulnerable_2009 == TRUE &
        Housing_Pressure == TRUE &
        Demographic_Change == FALSE ~ "At Risk of Gentrification",
      
      # Experiencing Market Appreciation
      Vulnerable_2009 == FALSE &
        Housing_Pressure == TRUE &
        Demographic_Change == FALSE ~ "Experiencing Market Appreciation",
      
      # No Significant Gentrification
      TRUE ~ "No Significant Gentrification"
    ))