library(tidyverse)
library(ggplot2)
library(scales)
library(lubridate)
# Load crime data
crime_data <- read_csv("train.csv")

# Factorize crime_catergory
crime_data <- crime_data |>
  mutate(Crime_Category = as.factor(Crime_Category))

# Check the category distribution
crime_data |>
  count(Crime_Category) |> # First, calculate counts
  mutate(share = n / sum(n)) |> # Calculate the share (proportion)
  ggplot(aes(x = fct_reorder(Crime_Category, share), y = share, fill = Crime_Category)) +
  geom_col() + # geom_col is used when we already have the y-values (share)
  coord_flip() + # Makes long category names readable
  scale_y_continuous(labels = percent) + # Formats axis as 0%, 25%, etc.
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Share of Total Crimes by Category",
    x = "Crime Category",
    y = "Percentage of Total Dataset"
  )

# Explore the time dimension

crime_data <- crime_data |>
  mutate(
    Date_Reported_DT = mdy_hms(Date_Reported),
    Date_Occurred_DT = mdy_hms(Date_Occurred),
    Hour = floor(Time_Occurred / 100)
  )

# Graph the crime category frequencies along the time of a day
ggplot(crime_data, aes(x = Hour, color = Crime_Category, fill = Crime_Category)) +
  geom_density(alpha = 0.1) +
  scale_x_continuous(breaks = seq(0, 23, by = 4)) +
  theme_minimal() +
  labs(
    title = "When do different crimes happen?",
    x = "Hour of Day (0-23)",
    y = "Density of Occurrences"
  )

#
crime_data <- crime_data |>
  mutate(Month_Occurred = floor_date(Date_Occurred_DT, "month"))

occured_trend <- crime_data |>
  count(Month_Occurred)

occured_trend |>
  ggplot(aes(x = Month_Occurred, y = n)) +
  geom_line(color = "darkred") +
  theme_minimal() +
  labs(
    title = "Monthly Trend of Crimes (Date Occurred)",
    x = "Year/Month", y = "Number of Crimes"
  )

crime_data |>
  mutate(Day = wday(Date_Occurred_DT, label = TRUE)) |>
  filter(Crime_Category != "Other Crimes") |>
  ggplot(aes(x = Day, fill = Crime_Category)) +
  geom_bar(position = "fill") + # Shows the 'share' of each crime per day
  theme_minimal() +
  labs(
    title = "Do Crime Shares Shift by Day of the Week?",
    y = "Proportion", x = "Day of Week"
  )


crime_data <- crime_data |>
  mutate(
    Reporting_Lag = as.numeric(difftime(Date_Reported_DT, Date_Occurred_DT, units = "days"))
  )



crime_data |>
  filter(Reporting_Lag >= 0) |> # Remove any data entry errors where lag is negative
  ggplot(aes(x = Reporting_Lag, color = Crime_Category)) +
  geom_density() +
  xlim(0, 7) + # Zooming in on the first two weeks
  theme_minimal() +
  labs(
    x = "Days Elapsed", y = "Density"
  )


# Time cycles
crime_data <- crime_data |>
  mutate(
    Hour_Sin = sin(2 * pi * Hour / 24),
    Hour_Cos = cos(2 * pi * Hour / 24)
  )

crime_data |>
  count(Hour) |>
  arrange(desc(n)) #|>

crime_data |>
  mutate(is_hour_12 = (Hour == 12)) |>
  group_by(is_hour_12) |>
  summarize(
    pct_missing_sex = mean(Victim_Sex == "" | Victim_Sex == "X" | is.na(Victim_Sex)) * 100
  )

crime_data |>
  mutate(is_hour_12 = (Hour == 12)) |>
  group_by(is_hour_12) |>
  summarize(
    avg_lag_days = mean(Reporting_Lag, na.rm = TRUE),
    median_lag_days = median(Reporting_Lag, na.rm = TRUE)
  )

# Calculating the 'High Lag' threshold (using Mean + 1 SD) for each category
crime_data |>
  group_by(Crime_Category) |>
  summarize(
    mean_lag = mean(Reporting_Lag, na.rm = TRUE),
    sd_lag = sd(Reporting_Lag, na.rm = TRUE),
    high_lag_threshold = mean_lag + sd_lag
  )

crime_data |>
  group_by(Crime_Category) |>
  summarize(
    q3_lag = quantile(Reporting_Lag, 0.75, na.rm = TRUE),
    max_lag = max(Reporting_Lag, na.rm = TRUE)
  )

# Flag for administrative time_occured
crime_data <- crime_data |>
  mutate(
    # Create the refined labels
    Hour_Final = case_when(
      Hour == 12 & Reporting_Lag > 7 ~ "12_Suspect",
      Hour == 12 & Reporting_Lag <= 7 ~ "12_Genuine",
      TRUE ~ as.character(Hour)
    ),
    Hour_Final = as.factor(Hour_Final)
  )

crime_data |>
  count(Victim_Sex, sort = TRUE)

crime_data |>
  count(Victim_Descent, sort = TRUE)

crime_data <- crime_data |>
  mutate(
    # Clean Victim_Sex: Keep M/F, everything else is NA
    Victim_Sex = if_else(Victim_Sex %in% c("M", "F"),
      Victim_Sex, NA_character_
    ),
    # Clean Victim_Descent: Keep valid codes, X and NA become NA
    Victim_Descent = if_else(Victim_Descent == "X",
      NA_character_, Victim_Descent
    ),
    # Clean Victim_Age: 0 or less becomes NA
    Victim_Age = if_else(Victim_Age <= 0, NA_real_, Victim_Age)
  )

both_missing <- sum(is.na(crime_data$Victim_Sex) & is.na(crime_data$Victim_Descent))

# Count total NAs for each
sex_missing <- sum(is.na(crime_data$Victim_Sex))
descent_missing <- sum(is.na(crime_data$Victim_Descent))

# Display the results
cat(
  "Both Missing:", both_missing,
  "\nSex Missing:", sex_missing,
  "\nDescent Missing:", descent_missing
)

crime_data |> count(Premise_Description)

cutoff_stats <- crime_data |>
  count(Premise_Description, sort = TRUE) |>
  mutate(
    pct = n / sum(n),
    cumulative_pct = cumsum(pct)
  )

# Find how many categories are needed to cross 0.8 treshold
top_n_count <- cutoff_stats |>
  filter(cumulative_pct <= 0.80) |>
  nrow() + 1

# Visualize

plot_data <- crime_data |>
  mutate(Premise_Reduced = fct_lump_n(Premise_Description, n = top_n_count)) |>
  count(Premise_Reduced) |>
  mutate(Premise_Reduced = fct_reorder(Premise_Reduced, n))

ggplot(plot_data, aes(x = n, y = Premise_Reduced, fill = n)) +
  geom_col(show.legend = FALSE) +
  scale_fill_viridis_c(direction = -1) +
  labs(
    title = paste("Top", top_n_count, "Crime Locations"),
    subtitle = "These premises account for ~80% of all reported incidents",
    x = "Number of Crimes",
    y = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major.y = element_blank(),
    plot.title.position = "plot"
  )
min(crime_data$Hour)
crime_data <- crime_data |>
  mutate(Premise_Reduced = fct_lump_n(Premise_Description, n = top_n_count))

# Create a subset for imputation
imp_data_ <- crime_data |>
  select(
    Victim_Age, Victim_Sex, Victim_Descent,
    Hour_Final, Area_Name, Premise_Reduced
  )

imp_data_ <- imp_data |>
  mutate(
    Area_Name = as.factor(Area_Name),
    Victim_Sex = as.factor(Victim_Sex),
    Victim_Descent = as.factor(Victim_Descent)
  )

library(VIM)

# Running the KNN Imputation
imp_data_final_ <- kNN(imp_data_,
  variable = c("Victim_Age", "Victim_Sex", "Victim_Descent"),
  dist_var = c("Hour_Final", "Area_Name", "Premise_Reduced"),
  k = 10
)

summary(imp_data_final$Victim_Age)

# Check imputation results
imp_data_final |>
  group_by(Victim_Age_imp) |>
  summarise(
    count = n(),
    mean_age = mean(Victim_Age),
    median_age = median(Victim_Age)
  )

imp_data_final |>
  group_by(Victim_Sex_imp) |>
  count(Victim_Sex) |>
  mutate(prop = n / sum(n))

imp_data_final |>
  group_by(Victim_Descent_imp) |>
  count(Victim_Descent) |>
  mutate(prop = n / sum(n)) |>
  print(n = 23)

missing_by_area <- imp_data_final |>
  filter(Victim_Age_imp == TRUE) |>
  count(Area_Name, sort = TRUE) |>
  rename(imputed_count = n)

# Replacing the original columns with the imputed ones
crime_data$Victim_Age <- imp_data_final$Victim_Age
crime_data$Victim_Sex <- imp_data_final$Victim_Sex
crime_data$Victim_Descent <- imp_data_final$Victim_Descent

crime_data$Victim_Age_imp <- imp_data_final$Victim_Age_imp

ggplot(crime_data, aes(x = Area_Name, fill = Crime_Category)) +
  geom_bar(position = "fill") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Crime Composition by LAPD Area",
    x = "Area Name",
    y = "Proportion of Crimes",
    fill = "Category"
  )

ggplot(crime_data, aes(x = Area_Name, fill = Crime_Category)) +
  geom_bar(show.legend = FALSE) +
  facet_wrap(~Crime_Category, scales = "free_x") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Crime Volume by Area and Category",
    x = "Area Name",
    y = "Number of Incidents"
  )

# View at the distcts
top_districts <- crime_data |>
  count(Reporting_District_no, sort = TRUE) |>
  head(20)

# See the crime breakdown for just those top 10
crime_data |>
  filter(Reporting_District_no %in% top_districts$Reporting_District_no) |>
  ggplot(aes(x = as.factor(Reporting_District_no), fill = Crime_Category)) +
  geom_bar(position = "fill") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Crime Composition in Top 10 Reporting Districts",
    x = "Reporting District No",
    y = "Proportion of Crimes"
  )

# Check the weapon variables
sum(is.na(crime_data$Weapon_Description))
sum(is.na(crime_data$Weapon_Used_Code))

crime_data$Weapon_Description[is.na(crime_data$Weapon_Description)] <- "No Weapon"

# M O
crime_data <- crime_data |>
  mutate(MO_Count = str_count(Modus_Operandi, " ") + 1)

# Let's replace NAs with 0 since no codes mean zero activities
crime_data$MO_Count[is.na(crime_data$MO_Count)] <- 0

crime_data |>
  group_by(Crime_Category) |>
  summarise(
    avg_mo_count = mean(MO_Count, na.rm = TRUE),
    max_mo_count = max(MO_Count, na.rm = TRUE),
    n = n()
  ) |>
  arrange(desc(avg_mo_count))

# Crime Severity: Part 1-2
ggplot(crime_data, aes(x = Crime_Category, fill = as.factor(`Part 1-2`))) +
  geom_bar(position = "fill") +
  coord_flip() +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title = "Severity Signal: Part 1 vs Part 2",
    subtitle = "Proportion of FBI Crime Classifications by Category",
    x = "Crime Category",
    y = "Proportion",
    fill = "Part 1-2"
  )

ggplot(crime_data, aes(x = Crime_Category, fill = Status_Description)) +
  geom_bar(position = "fill") +
  coord_flip() +
  theme_minimal() +
  theme(legend.position = "bottom") +
  labs(
    title = "Result Signal: Case Status by Category",
    x = "Crime Category",
    y = "Proportion",
    fill = "Status"
  )
