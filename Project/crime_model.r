library(tidyverse)
library(tm)
library(ggplot2)
library(scales)
library(lubridate)
library(VIM)

# Train_Data
train_crime_data <- read_csv("train.csv")

# Add a flag to tell them apart later 🚩
train_crime_data$Data_Source <- "Train"

# Stack them together 🖇️
full_data <- bind_rows(train_crime_data, test_crime_data)

# Get the top premises
top_premises <- train_crime_data |>
  count(Premise_Description, sort = TRUE) |>
  mutate(cumulative_pct = cumsum(n / sum(n))) |>
  filter(cumulative_pct <= 0.80) |>
  pull(Premise_Description)

preprocess_crime_data <- function(df, top_levels) {
  # 🕒 Time & Date
  df$Date_Reported_DT <- as.POSIXct(df$Date_Reported, format = "%m/%d/%Y %I:%M:%S %p")
  df$Date_Occurred_DT <- as.POSIXct(df$Date_Occurred, format = "%m/%d/%Y %I:%M:%S %p")
  df$Reporting_Lag <- as.numeric(difftime(df$Date_Reported_DT, df$Date_Occurred_DT, units = "days"))

  df$Hour <- floor(df$Time_Occurred / 100)
  df <- df |>
    mutate(
      Hour_Final = as.factor(case_when(
        Hour == 12 & Reporting_Lag > 7 ~ "12_Suspect",
        Hour == 12 & Reporting_Lag <= 7 ~ "12_Genuine",
        TRUE ~ as.character(Hour)
      ))
    )
  df <- df |>
    mutate(
      Victim_Sex = if_else(Victim_Sex %in% c("M", "F"), Victim_Sex, NA_character_),
      Victim_Descent = if_else(Victim_Descent == "X", NA_character_, Victim_Descent),
      Victim_Age = if_else(Victim_Age <= 0, NA_real_, Victim_Age),
      # Convert to factors for the model
      Victim_Sex = as.factor(Victim_Sex),
      Victim_Descent = as.factor(Victim_Descent)
    )

  #  Premise Lumping
  df <- df |>
    mutate(Premise_Reduced = as.factor(fct_other(Premise_Description, keep = top_levels)))

  # 🧼 Cleaning & Factors
  df$Weapon_Description[is.na(df$Weapon_Description)] <- "No Weapon"
  df$Victim_Sex <- as.factor(df$Victim_Sex)
  df$Area_Name <- as.factor(df$Area_Name)
  df$Victim_Descent <- as.factor(df$Victim_Descent)

  return(df)
}

prepared_data_full <- preprocess_crime_data(full_data, top_premises)

# Create a subset for imputation
imp_data <- prepared_data_full |>
  select(
    Victim_Age, Victim_Sex, Victim_Descent,
    Hour_Final, Area_Name, Premise_Reduced
  )


# Running the KNN Imputation
imp_data_final <- kNN(imp_data,
  variable = c("Victim_Age", "Victim_Sex", "Victim_Descent"),
  dist_var = c("Hour_Final", "Area_Name", "Premise_Reduced"),
  k = 10
)

summary(imp_data_final$Victim_Age)

prepared_data_full$Victim_Age <- imp_data_final$Victim_Age
prepared_data_full$Victim_Sex <- imp_data_final$Victim_Sex
prepared_data_full$Victim_Descent <- imp_data_final$Victim_Descent


# Create the corpus from MO codes
mo_corpus <- VCorpus(VectorSource(prepared_data_full$Modus_Operandi))

# Create the Document-Term Matrix
mo_dtm <- DocumentTermMatrix(mo_corpus)

# Convert to a matrix for clustering
mo_matrix <- as.matrix(mo_dtm)

wss <- sapply(1:15, function(k) {
  kmeans(mo_matrix, centers = k, nstart = 20, iter.max = 50)$tot.withinss
})

# Plotting the results
plot(1:15, wss,
  type = "b", pch = 19, frame = FALSE,
  xlab = "Number of clusters K",
  ylab = "Total within-clusters sum of squares"
)

set.seed(42)
mo_km <- kmeans(mo_matrix, centers = 7, nstart = 25, iter.max = 100)

# Add the cluster assignments to your main dataframe
prepared_data_full$MO_Cluster <- as.factor(mo_km$cluster)



train_final <- prepared_data_full

# Remove the temporary flag column as we don't need it for the model
train_final$Day_of_Week <- wday(train_final$Date_Occurred_DT, label = TRUE)
names(train_final)[names(train_final) == "Part 1-2"] <- "Part_1_2"
train_final$Crime_Category <- as.factor(train_final$Crime_Category)

# length(train_final$MO_Cluster)
set.seed(42)
train_index <- sample(1:nrow(train_final), 0.8 * nrow(train_final))

# Create the new subsets
train_set <- train_final[train_index, ]
val_set   <- train_final[-train_index, ]

library(ranger)

# Train using ranger
rf_ranger <- ranger::ranger(
  formula = Crime_Category ~ Area_Name + Victim_Age + Victim_Sex +
    Victim_Descent + Premise_Reduced + Weapon_Description +
    Hour_Final + Day_of_Week + Reporting_Lag +
    MO_Cluster + Part_1_2,
  data = train_final,
  num.trees = 500,
  importance = "impurity", # Allows us to see feature importance later
  classification = TRUE
)

# View the summary
print(rf_ranger)

# Extract and sort importance
importance_values <- sort(rf_ranger$variable.importance, decreasing = TRUE)
print(importance_values)

barplot(importance_values, las = 2, main = "Variable Importance", col = "steelblue")

# Predict on the test set 🔮
# We use 'predict' which works seamlessly with ranger objects
predictions <- predict(rf_ranger, data = test_final)

# Inspect the first few predictions
head(predictions$predictions)

# Add them to your test dataframe for safekeeping
test_final$Predicted_Category <- predictions$predictions

print("Training Data Proportions:")
prop.table(table(train_final$Crime_Category))

# Distribution in Your Predictions
print("Predicted Test Proportions:")
prop.table(table(test_final$Predicted_Category))


nb_model <- e1071::naiveBayes(
  Crime_Category ~ Area_Name + Victim_Age + Victim_Sex +
    Victim_Descent + Premise_Reduced + Weapon_Description +
    Hour_Final + Day_of_Week + Reporting_Lag + MO_Cluster + Part_1_2,
  data = train_final
)

# Check performance on the training set
nb_preds <- predict(nb_model, train_final)
nb_accuracy <- mean(nb_preds == train_final$Crime_Category)

print(paste0("Naive Bayes Accuracy: ", round(nb_accuracy * 100, 2), "%"))

# Logit
train_final$Is_Violent_Numeric <- ifelse(train_final$Crime_Category == "Violent Crimes", 1, 0)

logit_violent <- glm(
  Is_Violent_Numeric ~ Victim_Age + Victim_Sex + MO_Cluster + Hour_Final + Reporting_Lag,
  data = train_final,
  family = binomial
)

# See the statistical significance
summary(logit_violent)

OR_table <- exp(coef(logit_violent))
print(OR_table)
