# Header ------------------------------------------------------------------
# Matthew Moreno, Shriya Sadhu, Molly Halverson, Gina Chimerica, Alex Zhou
# MIS 545
# Group 8 Project
# Predicts if the client will subscribe to a term deposit based on if they
# defaulted using marketing data provided by a Portugues banking
# institution from May 2008 to November 2010.

# Set Working Directory ---------------------------------------------------
setwd("/Users/mollyhalverson/Desktop/Masters/MIS 545/Final")

# Install Packages --------------------------------------------------------
#install.packages("tidyverse")
#install.packages("smotefamily")
#install.packages("dummies", repos = NULL, type = "source")
#install.packages("corrplot")

# Load Libraries ----------------------------------------------------------
library(tidyverse)
library(smotefamily)
library(dummies)
library(corrplot)

# Read CSV into tibble ----------------------------------------------------
bankData <- read_delim(file = "bank-full.csv",
                       delim = ";",
                       col_types = cols(
                         age = col_integer(),
                         job = col_factor(),
                         marital = col_factor(),
                         education = col_factor(),
                         default = col_factor(),
                         balance = col_integer(),
                         housing = col_factor(),
                         loan = col_factor(),
                         contact = col_factor(),
                         day = col_integer(),
                         month = col_factor(),
                         duration = col_integer(),
                         campaign = col_integer(),
                         pdays = col_integer(),
                         previous = col_integer(),
                         poutcome = col_factor(),
                         y = col_factor()
                       ),
                       col_names = TRUE)


# View dataset ------------------------------------------------------------
print(bankData)
str(bankData)
summary(bankData)

# Pairwise Correlation Check ----------------------------------------------
# Select numeric variables from original dataset
numericVars <- bankData %>%
  select(age, balance, day, duration, campaign, pdays, previous)

# Compute correlation matrix
corMatrix <- cor(numericVars, use = "complete.obs")

# Print correlation matrix
#print(corMatrix)

# Visualize correlation matrix
corrplot(corMatrix, method = "color", type = "upper", 
         tl.col = "black", tl.srt = 45, addCoef.col = "black")


# Histogram for continuous variables
# Pivot longer to create one column for variable names and one for values
numericLong <- numericVars %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value")

# Plot histograms using facets
ggplot(numericLong, aes(x = Value)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  facet_wrap(~ Variable, scales = "free") +
  theme_minimal() +
  labs(title = "Histograms of Continuous Variables",
       x = "Value",
       y = "Count")

# Boxplot of Age and Housing
ggplot(bankData, aes(x = housing, y = age)) +
  geom_boxplot(fill = "skyblue") +
  labs(title = "Age Distribution by Housing Loan Status",
       x = "Has Housing Loan",
       y = "Age")

# Data Preprocessing ------------------------------------------------------
# Rename y column to be "subscribed"
bankData <- bankData %>%
  rename(subscribed = y)

# Convert "yes"/"no" to logical
bankData <- bankData %>%
  mutate(
    default = default == "yes",
    housing = housing == "yes",
    loan = loan == "yes",
    subscribed = subscribed == "yes"
  )

# Remove unnecessary columns 
# Figure out story as to why we're removing columns
# Contact method isn't very predictive
# Day of month isn't meaningful
# Duration is highly correlated with target
# Campagin...
# pdays
# previous
# poutcome

bankData <- bankData %>%
  select(-contact, -day, -duration, -month, -campaign, -pdays, -previous,
         -poutcome)

print(bankData)


# Determine the outliers in the bank balance feature
# Calculate the outlier min and max 
# Store into variables outlierMin and outlierMax
outlierMin <- quantile(bankData$balance, .25) - 
  (IQR(bankData$balance) * 1.5)
outlierMax <- quantile(bankData$balance, .75) + 
  (IQR(bankData$balance) * 1.5)

# Filter out the outliers to normalize the data
# Figure out a story as to why we did this
bankOutliers <- bankData %>%
  filter(balance < outlierMin | balance > outlierMax)

# Bar Plot for Categorical Features
ggplot(bankData, aes(x = job, fill = subscribed)) +
  geom_bar(position = "fill") +  # proportion stacked
  labs(title = "Subscription Rate by Job Type", x = "Job", y = "Proportion") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Split the data ----------------------------------------------------------
set.seed(1120)

sampleSet <- sample(nrow(bankData),
                    round(nrow(bankData) * 0.75),
                    replace = FALSE)

# 3 Queries ---------------------------------------------------------------
# Subscription rate by type of job
bankData %>%
  group_by(job) %>%
  summarise(subscribeRate = mean(subscribed),
            total = n()) %>%
  arrange(desc(subscribeRate))

# How age relates to balance
bankData %>%
  group_by(age) %>%
  summarise(
    averageBalance = mean(balance, na.rm = TRUE),
    medianBalance = median(balance, na.rm = TRUE),
    count = n()
  ) %>%
  arrange(age)

# Number of combinations of having a loan and default
bankData %>%
  group_by(loan, default) %>%
  summarise(
    count = n()
  ) %>%
  mutate(percentage = count / sum(count) * 100)

# Pairwise Correlation Check ----------------------------------------------
numericVariables <- bankData %>%
  select(age, balance, default, housing, loan, subscribed)

# Compute correlation matrix
correlationMatrix <- cor(numericVariables)

# Visualize correlation
corrplot(correlationMatrix, method = "color", type = "upper")

# Histogram of Continuous Variables
numericVariablesLong <- numericVariables %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value")

ggplot(numericVariablesLong, aes(x = value)) + 
  geom_histogram(bins = 30, fill = "skyblue", color = "black") + 
  facet_wrap(~variable, scales = "free") + 
  theme_minimal()

# Boxplot of Age and Housing
ggplot(bankData, aes(x = housing, y = age)) +
  geom_boxplot(fill = "skyblue") +
  labs(title = "Age Distribution by Housing Loan Status",
       x = "Has Housing Loan",
       y = "Age")

# Training
bankDataTraining <- bankData[sampleSet, ]

# Testing
bankDataTesting <- bankData[-sampleSet, ]

# Logistic Regression -----------------------------------------------------
# Molly Halverson

# Dummy code categorical variables in training set
# Convert into data frame
bankDataTrainingDf <- data.frame(bankDataTraining)

# Create dummies
bankDataTrainingDummies <- dummy.data.frame(data = bankDataTrainingDf,
                                            names = c("job", "marital", "education"))

str(bankDataTrainingDummies)

# Dummy code categorical variables in testing set
# Convert into data frame
bankDataTestingDf <- data.frame(bankDataTesting)

# Create dummies
bankDataTestingDummies <- dummy.data.frame(data = bankDataTestingDf,
                                           names = c("job", "marital", "education"))

# Rename columns to match training set
names(bankDataTrainingDummies) <- gsub("-", ".", 
                                          names(bankDataTrainingDummies))
names(bankDataTestingDummies) <- gsub("-", ".", 
                                      names(bankDataTestingDummies))

# Check for class imbalance
summary(bankDataTrainingDummies$subscribed)

# Store magnitude of class imbalance into a variable
classImbalanceMagnitude <- 29958 / 3950

# Fix class imbalance in training dataset using SMOTE
bankDataTrainingDummiesSmoted <-
  tibble(SMOTE(X = data.frame(bankDataTrainingDummies),
               target = bankDataTrainingDummies$subscribed,
               dup_size = 6)$data)

summary(bankDataTrainingDummiesSmoted)

# Convert "default", "housing", "loan", and "subscribed"  back to logical
bankDataTrainingDummiesSmoted <- bankDataTrainingDummiesSmoted %>%
  mutate(default = as.logical(default),
         housing = as.logical(housing),
         loan = as.logical(loan),
         subscribed = as.logical(subscribed))

# Remove "class" column in tibble
bankDataTrainingDummiesSmoted <- bankDataTrainingDummiesSmoted %>%
  select(-class)

# Create Logistic Model
bankLogisticModel <- glm(data = bankDataTrainingDummiesSmoted,
                          family = binomial,
                          formula = subscribed ~.)

# Display output of Logistic Model
summary(bankLogisticModel)

# Calculate odds ratio for each coefficient
# Get coefficients from model
coefficients <- coef(bankLogisticModel)

# Loop through each coefficient and calculate odds ratio
for (name in names(coefficients)) {
  oddsRatio <- exp(coefficients[name])
  print(paste(name, ":", oddsRatio))
}

# Predict outcomes in testing dataset
bankPrediction <- predict(bankLogisticModel,
                          bankDataTestingDummies,
                          type = "response")
print(bankPrediction)

# Convert probability predictions into binary classes
summary(bankPrediction)

# Treat anything below or equal to 0.45 as a 0, anything above 0.45 as 1
# Cutoff of 0.45 reflects the median predicted probability of approximately
# 0.4522
bankPredictedClass <- ifelse(bankPrediction > 0.45, TRUE, FALSE)

# Create confusion matrix
bankConfusionMatrix <- table(bankDataTestingDummies$subscribed,
                             bankPredictedClass)
print(bankConfusionMatrix)

# Calculate False Positive Rate
FPRate <- bankConfusionMatrix[1, 2] /
  (bankConfusionMatrix[1, 2] +
     bankConfusionMatrix[1, 1])

# Calculate False Negative Rate
FNRate <- bankConfusionMatrix[2, 1] /
  (bankConfusionMatrix[2, 1] +
     bankConfusionMatrix[2, 2])

# Calculate True Positives, True Negatives, False Positives, False Negatives
TP <- bankConfusionMatrix[2, 2]
TN <- bankConfusionMatrix[1, 1]
FP <- bankConfusionMatrix[1, 2]
FN <- bankConfusionMatrix[2, 1]

# Calculate Accuracy
accuracy <- (TP + TN) / sum(bankConfusionMatrix)

# Calculate Precision
precision <- TP / (TP + FP)

# Calculate Recall
recall <- TP / (TN + FP)

# Calculate F1 score
f1 <- (2 * precision * recall) / (precision + recall)

# k-Nearest Neighbors (KNN) -----------------------------------------------
# Matt Moreno


# Naive Bays --------------------------------------------------------------
# 


# Decision Tree -----------------------------------------------------------
# Shriya Sadhu









