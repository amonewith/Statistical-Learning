library(ggplot2) # For the visuals
library(tidyverse)


# Load the data
crime_data <- read.csv("train.csv")
 |>  
# Time_Occurred is in HHMM format (e.g., 2330 for 11:30 PM)
crime_enhanced <- crime_data |>
  mutate(
    # Handle Age
    Victim_Age = ifelse(Victim_Age <= 0, NA, Victim_Age),
    # Handle Weapon
    Weapon_Description = ifelse(is.na(Weapon_Description) | Weapon_Description == "", "NO WEAPON", Weapon_Description),
    # MO Count
    MO_Count = str_count(Modus_Operandi, "\\w+"),
    MO_Count = ifelse(is.na(MO_Count), 0, MO_Count),
    # Circular Time
    hours = (Time_Occurred %/% 100) + (Time_Occurred %% 100) / 60,
    Time_Sin = sin(2 * pi * hours / 24),
    Time_Cos = cos(2 * pi * hours / 24)
  ) |>
  select(
    Area_Name, Premise_Description, Victim_Age, Victim_Sex,
    Victim_Descent, Weapon_Description, Time_Sin, Time_Cos,
    MO_Count, Crime_Category
  ) |>
  mutate(across(where(is.character), as.factor))

# MICE-RF Imputation
imputed_data <- mice(crime_enhanced, m = 1, method = "rf", maxit = 5)

crime_final <- complete(imputed_data)

pca_result <- prcomp(scale(data.matrix(crime_final)))
summary(pca_result)

premise_freq <- crime_final %>%
  count(Premise_Description) %>%
  arrange(desc(n)) %>%
  mutate(
    prop = n / sum(n),
    cum_prop = cumsum(prop)
  )

# We take all categories up to the point where we cross 0.80
keep_premises <- premise_freq %>%
  filter(lag(cum_prop, default = 0) <= 0.80) %>%
  pull(Premise_Description)


# Convert to character explicitly
keep_premises <- as.character(keep_premises)

#  Run the mutation (this will now work)
crime_final <- crime_final %>%
  mutate(Premise_Recoded = fct_other(as.character(Premise_Description),
    keep = keep_premises,
    other_level = "OTHER_PREMISE"
  ))

library(randomForest)
library(caret)

# 1. Prepare for Modeling
# We remove the original messy columns and keep the recoded ones
crime_model_ready <- crime_final %>%
  select(-Premise_Description) %>%
  mutate(across(where(is.character), as.factor))
