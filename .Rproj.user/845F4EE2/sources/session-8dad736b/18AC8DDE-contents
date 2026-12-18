
############################################################
# ONLINE SHOPPERS CLASSIFICATION PROJECT
# Main analysis script
#
# IMPORTANT:
# Run this script from Section 1 onwards after restarting R.
# This recreates all objects required for the analysis.
############################################################




############################################################
# UNIVERSITY MACHINE LEARNING PROJECT
# Online Shoppers Purchasing Intention
#
# Research question:
# How accurately can different classification models
# predict whether an online shopping session results
# in a purchase?
#
# Dataset source:
# UCI Machine Learning Repository
#
# R version and package versions:
# To be recorded after checking the environment.
############################################################


# SECTION 1: IMPORTING THE DATA

# Read the CSV file from the data folder.
# This imports the observations into R.

shopping_data <- read.csv("data/online_shoppers_intention.csv")


# SECTION 2: INITIAL DATA CHECKS

# Display the first six observations.
head(shopping_data)

# Find the number of rows and columns.
dim(shopping_data)

# Display the variable names.
names(shopping_data)

# Check the type of each variable.
str(shopping_data)

# Count missing values in each column.
colSums(is.na(shopping_data))

# Count the number of purchase and non-purchase sessions.
table(shopping_data$Revenue)

# Calculate the percentage of each outcome.
prop.table(table(shopping_data$Revenue)) * 100


shopping_data <- read.csv("data/online_shoppers_intention.csv")
dim(shopping_data)



############################################################
# SECTION 3: EXPLORATORY DATA ANALYSIS
#
# EDA is used to understand the structure and characteristics
# of the dataset before fitting classification models.
############################################################

# Display the structure and variable types
str(shopping_data)

# Produce summary statistics for all variables
summary(shopping_data)

# Check how many sessions resulted in a purchase
table(shopping_data$Revenue)

# Calculate the percentage of sessions resulting in a purchase
prop.table(table(shopping_data$Revenue)) * 100





############################################################
# SECTION 4: DATA VISUALISATION
############################################################

# Graph 1: Number of purchases versus non-purchases

barplot(table(shopping_data$Revenue),
        main = "Online Shopping Purchase Outcomes",
        xlab = "Purchase outcome",
        ylab = "Number of sessions",
        col = c("lightblue", "lightgreen"))

# Graph 2: Distribution of visitor types

barplot(table(shopping_data$VisitorType),
        main = "Distribution of Visitor Types",
        xlab = "Visitor type",
        ylab = "Number of sessions",
        col = "lightblue",
        las = 2)


# Graph 3: Distribution of page values

hist(shopping_data$PageValues,
     main = "Distribution of Page Values",
     xlab = "Page value",
     ylab = "Frequency",
     col = "lightblue",
     breaks = 30)




############################################################
# SECTION 5: DATA QUALITY CHECKS
#
# This section checks for missing values and duplicate rows.
# These checks help establish whether the dataset needs
# cleaning before the classification models are fitted.
############################################################

# Count missing values in each variable
colSums(is.na(shopping_data))

# Calculate the total number of missing values
sum(is.na(shopping_data))

# Count duplicated observations
sum(duplicated(shopping_data))

# Check the number of unique observations
nrow(unique(shopping_data))




############################################################
# SECTION 6: REMOVING DUPLICATE OBSERVATIONS
#
# Exact duplicate rows are removed to avoid counting
# identical records multiple times in the analysis.
############################################################

# Create a cleaned dataset without duplicate rows
shopping_clean <- shopping_data[!duplicated(shopping_data), ]

# Check the dimensions of the cleaned dataset
dim(shopping_clean)

# Check the purchase outcomes after removing duplicates
table(shopping_clean$Revenue)

# Calculate the purchase percentages after removing duplicates
prop.table(table(shopping_clean$Revenue)) * 100






############################################################
# SECTION 7: EXPLORING PURCHASING BEHAVIOUR
############################################################

# Create tables showing purchase outcomes by visitor type

visitor_purchase <- table(
  shopping_clean$VisitorType,
  shopping_clean$Revenue
)

# Create tables showing purchase outcomes by month

month_purchase <- table(
  shopping_clean$Month,
  shopping_clean$Revenue
)

# Graph 1: Purchase outcomes by visitor type

barplot(t(visitor_purchase),
        beside = TRUE,
        main = "Purchase Outcomes by Visitor Type",
        xlab = "Visitor Type",
        ylab = "Number of Sessions",
        col = c("lightblue", "lightgreen"),
        legend.text = c("No Purchase", "Purchase"),
        args.legend = list(x = "topright"),
        las = 2)

# Graph 2: Purchase outcomes by month

# Arrange months in calendar order
month_order <- c("Feb", "Mar", "May", "June", "Jul",
                 "Aug", "Sep", "Oct", "Nov", "Dec")

month_purchase <- table(
  factor(shopping_clean$Month, levels = month_order),
  shopping_clean$Revenue
)

barplot(t(month_purchase),
        beside = TRUE,
        main = "Purchase Outcomes by Month",
        xlab = "Month",
        ylab = "Number of Sessions",
        col = c("lightblue", "lightgreen"),
        legend.text = c("No Purchase", "Purchase"),
        args.legend = list(x = "topright"),
        las = 2)

# Purchase percentages by visitor type
prop.table(visitor_purchase, margin = 1) * 100

# Purchase percentages by month
prop.table(month_purchase, margin = 1) * 100

# Number of shopping sessions recorded in each month

table(shopping_clean$Month)


visitor_purchase
month_purchase

############################################################
# SECTION 8: INVESTIGATING NUMERICAL VARIABLES
#
# This section explores the relationship between
# numerical browsing behaviour and purchase outcomes.
#
# Particular attention is given to PageValues because
# it may introduce target leakage.
############################################################

# Compare PageValues for purchase and non-purchase sessions

boxplot(PageValues ~ Revenue,
        data = shopping_clean,
        names = c("No Purchase", "Purchase"),
        main = "Page Values by Purchase Outcome",
        xlab = "Purchase outcome",
        ylab = "Page Values",
        col = c("lightblue", "lightgreen"))

# Summary statistics for PageValues by purchase outcome

tapply(shopping_clean$PageValues,
       shopping_clean$Revenue,
       summary)

# Count how many sessions have a PageValue greater than zero

table(shopping_clean$Revenue, shopping_clean$PageValues > 0)

# Calculate percentages of zero and non-zero PageValues
# within each purchase outcome

prop.table(
  table(shopping_clean$Revenue, shopping_clean$PageValues > 0),
  margin = 1
) * 100


############################################################
# SECTION 9: PREPARING THE DATA FOR CLASSIFICATION
#
# This section prepares the cleaned dataset for modelling.
#
# PageValues is excluded from the main models because
# of the potential target leakage concern discussed above.
#
# Categorical variables are converted into factors.
############################################################

# Create a copy of the cleaned dataset

shopping_model <- shopping_clean

# Remove PageValues from the main modelling dataset

shopping_model$PageValues <- NULL

# Convert categorical variables into factors

shopping_model$Month <- as.factor(shopping_model$Month)

shopping_model$OperatingSystems <-
  as.factor(shopping_model$OperatingSystems)

shopping_model$Browser <-
  as.factor(shopping_model$Browser)

shopping_model$Region <-
  as.factor(shopping_model$Region)

shopping_model$TrafficType <-
  as.factor(shopping_model$TrafficType)

shopping_model$VisitorType <-
  as.factor(shopping_model$VisitorType)

shopping_model$Weekend <-
  as.factor(shopping_model$Weekend)

# Convert the outcome variable into a factor
# No = no purchase
# Yes = purchase

shopping_model$Revenue <- factor(
  shopping_model$Revenue,
  levels = c(FALSE, TRUE),
  labels = c("No", "Yes")
)

# Check the structure of the prepared dataset

str(shopping_model)

# Check the number of observations and variables

dim(shopping_model)

# Check the outcome variable distribution

table(shopping_model$Revenue)

# Check the outcome percentages

prop.table(table(shopping_model$Revenue)) * 100


install.packages("caret")



install.packages("recipes")




############################################################
# SECTION 10: SPLITTING THE DATA
#
# 80% of observations will be used for training.
# 20% will be kept for testing.
#
# Stratified sampling is used to preserve approximately
# the same purchase proportions in both datasets.
#
# This uses built-in R functions, so caret is not required.
############################################################

# Set a random seed so the split can be reproduced

set.seed(123)

# Randomly select 80% of each Revenue category

train_rows <- unlist(
  lapply(
    split(seq_len(nrow(shopping_model)), shopping_model$Revenue),
    function(x) sample(x, size = floor(0.80 * length(x)))
  )
)

# Create the training dataset

training_data <- shopping_model[train_rows, ]

# Create the testing dataset

testing_data <- shopping_model[-train_rows, ]

# Check the dimensions of both datasets

dim(training_data)
dim(testing_data)

# Check the purchase distribution in the training data

prop.table(table(training_data$Revenue)) * 100

# Check the purchase distribution in the testing data

prop.table(table(testing_data$Revenue)) * 100

############################################################
# SECTION 11: LOGISTIC REGRESSION (GLM)
############################################################

# Fit the logistic regression model using the training data

logistic_model <- glm(
  Revenue ~ .,
  data = training_data,
  family = binomial(link = "logit")
)

# Display the model summary
summary(logistic_model)

# Calculate odds ratios
exp(coef(logistic_model))

# Predict purchase probabilities using the testing data
logistic_probabilities <- predict(
  logistic_model,
  newdata = testing_data,
  type = "response"
)

# Convert probabilities into predicted classes
logistic_predictions <- ifelse(
  logistic_probabilities >= 0.5,
  "Yes",
  "No"
)

# Convert predictions into factors
logistic_predictions <- factor(
  logistic_predictions,
  levels = c("No", "Yes")
)

# Create confusion matrix
logistic_confusion <- table(
  Actual = testing_data$Revenue,
  Predicted = logistic_predictions
)

logistic_confusion

TN <- logistic_confusion["No", "No"]
FP <- logistic_confusion["No", "Yes"]
FN <- logistic_confusion["Yes", "No"]
TP <- logistic_confusion["Yes", "Yes"]

logistic_accuracy <- (TP + TN) / sum(logistic_confusion)
logistic_sensitivity <- TP / (TP + FN)
logistic_specificity <- TN / (TN + FP)

logistic_precision <- ifelse(
  TP + FP == 0, 0, TP / (TP + FP)
)

logistic_f1 <- ifelse(
  logistic_precision + logistic_sensitivity == 0,
  0,
  2 * logistic_precision * logistic_sensitivity /
    (logistic_precision + logistic_sensitivity)
)

logistic_balanced_accuracy <- (
  logistic_sensitivity + logistic_specificity
) / 2

logistic_results <- data.frame(
  Accuracy = logistic_accuracy,
  Sensitivity = logistic_sensitivity,
  Specificity = logistic_specificity,
  Precision = logistic_precision,
  F1_Score = logistic_f1,
  Balanced_Accuracy = logistic_balanced_accuracy
)

logistic_results

saveRDS(
  logistic_model,
  "logistic_model.rds"
)

############################################################
# SECTION 11: LOGISTIC REGRESSION (GLM)
#
# This is our first classification model.
#
# The aim is to predict whether an online shopping session
# results in a purchase using logistic regression.
#
# Revenue is the response variable:
# No  = no purchase
# Yes = purchase
#
# PageValues has been excluded because of the potential
# target leakage concern discussed in Section 8.
#
# Logistic regression is fitted using the glm() function
# with a binomial error distribution and logit link.


exp(coef(logistic_model))
############################################################


# STEP 1: Fit the logistic regression model

logistic_model <- glm(
  Revenue ~ .,
  data = training_data,
  family = binomial(link = "logit")
)


# STEP 2: Display the model results

summary(logistic_model)


# STEP 3: Calculate odds ratios for the coefficients

# Exponentiating the coefficients converts them into
# odds ratios, which are easier to interpret.

exp(coef(logistic_model))


# STEP 4: Predict probabilities using the testing data

# type = "response" gives probabilities between 0 and 1.

logistic_probabilities <- predict(
  logistic_model,
  newdata = testing_data,
  type = "response"
)


# STEP 5: Convert probabilities into predicted classes

# We initially use 0.5 as the classification threshold.
# A probability of 0.5 or above predicts a purchase.

logistic_predictions <- ifelse(
  logistic_probabilities >= 0.5,
  "Yes",
  "No"
)

logistic_predictions <- factor(
  logistic_predictions,
  levels = c("No", "Yes")
)


# STEP 6: Create a confusion matrix

# This compares actual outcomes with predicted outcomes.

logistic_confusion <- table(
  Actual = testing_data$Revenue,
  Predicted = logistic_predictions
)

logistic_confusion


# STEP 7: Calculate classification performance measures

# Extract the four values from the confusion matrix.

TN <- logistic_confusion["No", "No"]
FP <- logistic_confusion["No", "Yes"]
FN <- logistic_confusion["Yes", "No"]
TP <- logistic_confusion["Yes", "Yes"]


# Accuracy: proportion of all predictions that are correct

accuracy <- (TP + TN) / (TP + TN + FP + FN)


# Sensitivity: proportion of actual purchases correctly identified

sensitivity <- TP / (TP + FN)


# Specificity: proportion of non-purchases correctly identified

specificity <- TN / (TN + FP)


# Precision: proportion of predicted purchases that are actual purchases

precision <- if ((TP + FP) == 0) {
  NA
} else {
  TP / (TP + FP)
}


# F1 score: combines precision and sensitivity

f1_score <- if (is.na(precision) || (precision + sensitivity) == 0) {
  NA
} else {
  2 * precision * sensitivity / (precision + sensitivity)
}


# Balanced accuracy: average of sensitivity and specificity

balanced_accuracy <- (sensitivity + specificity) / 2


# STEP 8: Display the performance measures

logistic_results <- data.frame(
  Accuracy = accuracy,
  Sensitivity = sensitivity,
  Specificity = specificity,
  Precision = precision,
  F1_Score = f1_score,
  Balanced_Accuracy = balanced_accuracy
)

print(round(logistic_results, 4))


# STEP 9: Display the number of predicted purchases

table(logistic_predictions)


logistic_model <- glm(
  Revenue ~ .,
  data = training_data,
  family = binomial(link = "logit")
)


############################################################
# SECTION 12: CHECKING THE LOGISTIC REGRESSION MODEL
#
# Investigate the Browser11 singularity and save the
# logistic regression results for later comparison.
############################################################

# Check the number of observations in each browser category

table(training_data$Browser)

# Check whether Browser11 occurs in the testing data

table(testing_data$Browser)

# Check the reference categories for categorical variables

levels(training_data$Month)
levels(training_data$VisitorType)

# Save the results from logistic regression

logistic_results



############################################################
# EXTRA CHECK: BROWSER CATEGORY AND PURCHASE OUTCOME
############################################################

# Count purchases and non-purchases for each browser
table(training_data$Browser, training_data$Revenue)



############################################################
# SECTION 13: SUPPORT VECTOR MACHINE
############################################################

# Install e1071 if it is not already installed
install.packages("e1071")

# Load the package
library(e1071)




############################################################
# STEP 2: PREPARE DATA FOR SVM
############################################################

# Convert training predictors into numerical indicator variables
svm_train_matrix <- model.matrix(
  Revenue ~ ., data = training_data
)[, -1]

# Convert testing predictors in the same way
svm_test_matrix <- model.matrix(
  Revenue ~ ., data = testing_data
)[, -1]

# Store the actual training and testing outcomes
svm_train_outcome <- training_data$Revenue
svm_test_outcome <- testing_data$Revenue

# Check the dimensions
dim(svm_train_matrix)
dim(svm_test_matrix)



############################################################
# STEP 3: STANDARDISE THE PREDICTORS
############################################################

# Calculate means using the training data
svm_means <- colMeans(svm_train_matrix)

# Calculate standard deviations using the training data
svm_sds <- apply(svm_train_matrix, 2, sd)

# Remove columns with zero standard deviation
# These columns contain no variation in the training data
keep_columns <- svm_sds > 0

svm_train_matrix <- svm_train_matrix[, keep_columns, drop = FALSE]
svm_test_matrix <- svm_test_matrix[, keep_columns, drop = FALSE]

svm_means <- svm_means[keep_columns]
svm_sds <- svm_sds[keep_columns]

# Standardise the training predictors
svm_train_scaled <- scale(
  svm_train_matrix,
  center = svm_means,
  scale = svm_sds
)

# Standardise the testing predictors using training values
svm_test_scaled <- scale(
  svm_test_matrix,
  center = svm_means,
  scale = svm_sds
)

# Check the dimensions after standardisation
dim(svm_train_scaled)
dim(svm_test_scaled)



############################################################
# STEP 4: FIT THE SUPPORT VECTOR MACHINE
############################################################

# Fit an SVM classification model using the training data
svm_model <- svm(
  x = svm_train_scaled,
  y = svm_train_outcome,
  type = "C-classification",
  kernel = "radial",
  cost = 1,
  gamma = 1 / ncol(svm_train_scaled),
  scale = FALSE
)

# Display the fitted model
print(svm_model)


# Load the e1071 package into the current R session
library(e1071)

# Check that the package is loaded
packageVersion("e1071")


############################################################
# STEP 4: FIT THE SUPPORT VECTOR MACHINE
############################################################

# Fit an SVM classification model using the training data
svm_model <- e1071::svm(
  x = svm_train_scaled,
  y = svm_train_outcome,
  type = "C-classification",
  kernel = "radial",
  cost = 1,
  gamma = 1 / ncol(svm_train_scaled),
  scale = FALSE
)

# Display the fitted model
print(svm_model)



############################################################
# STEP 5: PREDICT PURCHASE OUTCOMES
############################################################

# Predict the outcomes for the testing data
svm_predictions <- predict(
  svm_model,
  newdata = svm_test_scaled
)

# Ensure the predictions have the correct factor levels
svm_predictions <- factor(
  svm_predictions,
  levels = c("No", "Yes")
)

# Create a confusion matrix
svm_confusion <- table(
  Actual = svm_test_outcome,
  Predicted = svm_predictions
)

# Display the confusion matrix
svm_confusion


############################################################
# STEP 6: EVALUATE SVM PERFORMANCE
############################################################

TN <- svm_confusion["No", "No"]
FP <- svm_confusion["No", "Yes"]
FN <- svm_confusion["Yes", "No"]
TP <- svm_confusion["Yes", "Yes"]

svm_accuracy <- (TP + TN) / sum(svm_confusion)

svm_sensitivity <- TP / (TP + FN)

svm_specificity <- TN / (TN + FP)

svm_precision <- ifelse(
  TP + FP == 0, 0, TP / (TP + FP)
)

svm_f1 <- ifelse(
  svm_precision + svm_sensitivity == 0,
  0,
  2 * svm_precision * svm_sensitivity /
    (svm_precision + svm_sensitivity)
)

svm_balanced_accuracy <- (
  svm_sensitivity + svm_specificity
) / 2

svm_results <- data.frame(
  Accuracy = svm_accuracy,
  Sensitivity = svm_sensitivity,
  Specificity = svm_specificity,
  Precision = svm_precision,
  F1_Score = svm_f1,
  Balanced_Accuracy = svm_balanced_accuracy
)

svm_results





############################################################
# SECTION 13: SUPPORT VECTOR MACHINE (SVM)
#
# The Support Vector Machine is our second classification
# model.
#
# Unlike logistic regression, an SVM attempts to find an
# optimal boundary separating the two purchase outcomes.
#
# We use a radial basis function (RBF) kernel, allowing
# the model to identify non-linear relationships.
############################################################

# Load the e1071 package
library(e1071)

# Convert the predictors into numerical matrices.
# This is necessary because SVM requires numerical inputs.
# Categorical variables are represented using dummy variables.

svm_train_matrix <- model.matrix(
  Revenue ~ .,
  data = training_data
)[, -1]

svm_test_matrix <- model.matrix(
  Revenue ~ .,
  data = testing_data
)[, -1]

# Store the actual purchase outcomes
svm_train_outcome <- training_data$Revenue
svm_test_outcome <- testing_data$Revenue

# Check the dimensions of the matrices
dim(svm_train_matrix)
dim(svm_test_matrix)





# Calculate means and standard deviations from training data

svm_means <- colMeans(svm_train_matrix)

svm_sds <- apply(svm_train_matrix, 2, sd)

# Remove any columns with zero or invalid standard deviation

keep_columns <- is.finite(svm_sds) & svm_sds > 0

svm_train_matrix <- svm_train_matrix[, keep_columns, drop = FALSE]
svm_test_matrix <- svm_test_matrix[, keep_columns, drop = FALSE]

svm_means <- svm_means[keep_columns]
svm_sds <- svm_sds[keep_columns]

# Standardise training and testing data

svm_train_scaled <- scale(
  svm_train_matrix,
  center = svm_means,
  scale = svm_sds
)

svm_test_scaled <- scale(
  svm_test_matrix,
  center = svm_means,
  scale = svm_sds
)

# Check the dimensions again

dim(svm_train_scaled)
dim(svm_test_scaled)


# Fit the Support Vector Machine model

svm_model <- e1071::svm(
  x = svm_train_scaled,
  y = svm_train_outcome,
  type = "C-classification",
  kernel = "radial",
  cost = 1,
  gamma = 1 / ncol(svm_train_scaled),
  scale = FALSE
)

# Save the fitted model and preprocessing information

svm_bundle <- list(
  model = svm_model,
  means = svm_means,
  sds = svm_sds,
  keep_columns = keep_columns
)

saveRDS(svm_bundle, "svm_model.rds")

# Display the model information

print(svm_model)



# Predict purchase outcomes using the testing data

svm_predictions <- predict(
  svm_model,
  newdata = svm_test_scaled
)

# Ensure predictions use the same factor levels

svm_predictions <- factor(
  svm_predictions,
  levels = c("No", "Yes")
)

# Create the confusion matrix

svm_confusion <- table(
  Actual = svm_test_outcome,
  Predicted = svm_predictions
)

# Display the confusion matrix

svm_confusion



# Extract values from the confusion matrix

TN <- svm_confusion["No", "No"]
FP <- svm_confusion["No", "Yes"]
FN <- svm_confusion["Yes", "No"]
TP <- svm_confusion["Yes", "Yes"]

# Calculate performance metrics

svm_accuracy <- (TP + TN) / sum(svm_confusion)

svm_sensitivity <- TP / (TP + FN)

svm_specificity <- TN / (TN + FP)

svm_precision <- ifelse(
  TP + FP == 0, 0, TP / (TP + FP)
)

svm_f1 <- ifelse(
  svm_precision + svm_sensitivity == 0,
  0,
  2 * svm_precision * svm_sensitivity /
    (svm_precision + svm_sensitivity)
)

svm_balanced_accuracy <- (
  svm_sensitivity + svm_specificity
) / 2

# Store the results in a data frame

svm_results <- data.frame(
  Accuracy = svm_accuracy,
  Sensitivity = svm_sensitivity,
  Specificity = svm_specificity,
  Precision = svm_precision,
  F1_Score = svm_f1,
  Balanced_Accuracy = svm_balanced_accuracy
)

# Display the results

svm_results

# Save the results

write.csv(
  svm_results,
  "svm_results.csv",
  row.names = FALSE
)


svm_bundle <- readRDS("svm_model.rds")
svm_model <- svm_bundle$model




############################################################
# SECTION 14: K-NEAREST NEIGHBOURS (KNN)
#
# KNN is our third classification model.
#
# It classifies observations based on the outcomes of their
# nearest neighbours in the training dataset.
#
# We use k = 15, meaning that the 15 nearest observations
# are used to determine the predicted purchase outcome.
#
# The standardised predictor matrices from Section 13
# are reused.
############################################################

# Fit the KNN model and predict the test observations

knn_predictions <- class::knn(
  train = svm_train_scaled,
  test = svm_test_scaled,
  cl = svm_train_outcome,
  k = 15
)

# Ensure predictions use the correct factor levels

knn_predictions <- factor(
  knn_predictions,
  levels = c("No", "Yes")
)

# Create the confusion matrix

knn_confusion <- table(
  Actual = svm_test_outcome,
  Predicted = knn_predictions
)

# Display the confusion matrix

knn_confusion


# Extract values from the confusion matrix

TN <- knn_confusion["No", "No"]
FP <- knn_confusion["No", "Yes"]
FN <- knn_confusion["Yes", "No"]
TP <- knn_confusion["Yes", "Yes"]

# Calculate performance metrics

knn_accuracy <- (TP + TN) / sum(knn_confusion)

knn_sensitivity <- TP / (TP + FN)

knn_specificity <- TN / (TN + FP)

knn_precision <- ifelse(
  TP + FP == 0, 0, TP / (TP + FP)
)

knn_f1 <- ifelse(
  knn_precision + knn_sensitivity == 0,
  0,
  2 * knn_precision * knn_sensitivity /
    (knn_precision + knn_sensitivity)
)

knn_balanced_accuracy <- (
  knn_sensitivity + knn_specificity
) / 2

# Store results in a data frame

knn_results <- data.frame(
  Accuracy = knn_accuracy,
  Sensitivity = knn_sensitivity,
  Specificity = knn_specificity,
  Precision = knn_precision,
  F1_Score = knn_f1,
  Balanced_Accuracy = knn_balanced_accuracy
)

# Display the results

knn_results

# Save the results

write.csv(
  knn_results,
  "knn_results.csv",
  row.names = FALSE
)

# Save the predictions and chosen k value

knn_bundle <- list(
  predictions = knn_predictions,
  k = 15,
  results = knn_results
)

saveRDS(knn_bundle, "knn_model.rds")




############################################################
# SECTION 15: DEEP LEARNING NEURAL NETWORK
#
# This is our fourth classification model.
#
# We use a feedforward neural network with two hidden layers.
# The first hidden layer contains 16 neurons.
# The second hidden layer contains 8 neurons.
#
# This architecture allows the model to learn complex
# non-linear relationships between the predictors and
# online shopping purchase outcomes.
############################################################

# Install neuralnet if it is not already installed

if (!requireNamespace("neuralnet", quietly = TRUE)) {
  install.packages("neuralnet")
}

# Load the package

library(neuralnet)

# Check the installed package version

packageVersion("neuralnet")



# Convert the training predictors into a data frame

nn_training_data <- as.data.frame(svm_train_scaled)

# Convert the testing predictors into a data frame

nn_testing_data <- as.data.frame(svm_test_scaled)

# Convert the outcome variable into numerical values

nn_training_data$Revenue <- ifelse(
  svm_train_outcome == "Yes", 1, 0
)

nn_testing_data$Revenue <- ifelse(
  svm_test_outcome == "Yes", 1, 0
)

# Check the dimensions

dim(nn_training_data)
dim(nn_testing_data)

# Check the outcome distribution

table(nn_training_data$Revenue)

# Fit a neural network with two hidden layers

nn_model <- neuralnet::neuralnet(
  Revenue ~ .,
  data = nn_training_data,
  hidden = c(16, 8),
  act.fct = "logistic",
  linear.output = FALSE,
  lifesign = "minimal",
  stepmax = 1000000,
  threshold = 0.01
)

# Display the fitted neural network

print(nn_model)

# Save the fitted model

saveRDS(nn_model, "neural_network_model.rds")

# Generate predicted probabilities using the testing data

nn_probabilities <- neuralnet::compute(
  nn_model,
  nn_testing_data[, setdiff(
    names(nn_testing_data), "Revenue"
  )]
)$net.result

# Convert probabilities into predicted classes

nn_predictions <- ifelse(
  nn_probabilities >= 0.5,
  "Yes",
  "No"
)

# Convert predictions into factors

nn_predictions <- factor(
  as.vector(nn_predictions),
  levels = c("No", "Yes")
)

# Create the confusion matrix

nn_confusion <- table(
  Actual = svm_test_outcome,
  Predicted = nn_predictions
)

# Display the confusion matrix

nn_confusion

# Extract values from the confusion matrix

TN <- nn_confusion["No", "No"]
FP <- nn_confusion["No", "Yes"]
FN <- nn_confusion["Yes", "No"]
TP <- nn_confusion["Yes", "Yes"]

# Calculate performance metrics

nn_accuracy <- (TP + TN) / sum(nn_confusion)

nn_sensitivity <- TP / (TP + FN)

nn_specificity <- TN / (TN + FP)

nn_precision <- ifelse(
  TP + FP == 0, 0, TP / (TP + FP)
)

nn_f1 <- ifelse(
  nn_precision + nn_sensitivity == 0,
  0,
  2 * nn_precision * nn_sensitivity /
    (nn_precision + nn_sensitivity)
)

nn_balanced_accuracy <- (
  nn_sensitivity + nn_specificity
) / 2

# Store results in a data frame

nn_results <- data.frame(
  Accuracy = nn_accuracy,
  Sensitivity = nn_sensitivity,
  Specificity = nn_specificity,
  Precision = nn_precision,
  F1_Score = nn_f1,
  Balanced_Accuracy = nn_balanced_accuracy
)

# Display the results

nn_results

# Save the results

write.csv(
  nn_results,
  "neural_network_results.csv",
  row.names = FALSE
)

# Save predictions and results

nn_bundle <- list(
  model = nn_model,
  probabilities = nn_probabilities,
  predictions = nn_predictions,
  results = nn_results
)

saveRDS(nn_bundle, "neural_network_model.rds")


# Fit a smaller deep learning neural network

nn_model <- neuralnet::neuralnet(
  Revenue ~ .,
  data = nn_training_data,
  hidden = c(8, 4),
  act.fct = "logistic",
  linear.output = FALSE,
  lifesign = "minimal",
  stepmax = 100000,
  threshold = 0.05,
  algorithm = "rprop+"
)

# Save the fitted model

saveRDS(nn_model, "neural_network_model.rds")

# Display model information

print(nn_model)



# Fit a smaller deep learning neural network

nn_model <- neuralnet::neuralnet(
  Revenue ~ .,
  data = nn_training_data,
  hidden = c(8, 4),
  act.fct = "logistic",
  linear.output = FALSE,
  lifesign = "minimal",
  stepmax = 100000,
  threshold = 0.05,
  algorithm = "rprop+"
)

# Save the fitted model

saveRDS(nn_model, "neural_network_model.rds")

# Display model information

print(nn_model)

# Check that the first completed model is still available
nn_model$result.matrix

# Save the completed neural network
saveRDS(nn_model, "neural_network_model.rds")


############################################################
# SECTION 15: NEURAL NETWORK TESTING
############################################################

# Calculate predicted probabilities for the test dataset
nn_probabilities <- neuralnet::compute(
  nn_model,
  nn_testing_data[, setdiff(names(nn_testing_data), "Revenue")]
)$net.result

# Convert probabilities into predicted classes
# A probability of 0.5 or above is classified as a purchase
nn_predictions <- ifelse(
  nn_probabilities >= 0.5,
  "Yes",
  "No"
)

nn_predictions <- factor(
  as.vector(nn_predictions),
  levels = c("No", "Yes")
)

# Compare predictions with the actual test outcomes
nn_confusion <- table(
  Actual = svm_test_outcome,
  Predicted = nn_predictions
)

print(nn_confusion)

############################################################
# NEURAL NETWORK PERFORMANCE MEASURES
############################################################

nn_TN <- nn_confusion["No", "No"]
nn_FP <- nn_confusion["No", "Yes"]
nn_FN <- nn_confusion["Yes", "No"]
nn_TP <- nn_confusion["Yes", "Yes"]

nn_accuracy <- (nn_TP + nn_TN) / sum(nn_confusion)

nn_sensitivity <- nn_TP / (nn_TP + nn_FN)

nn_specificity <- nn_TN / (nn_TN + nn_FP)

nn_precision <- ifelse(
  nn_TP + nn_FP == 0,
  0,
  nn_TP / (nn_TP + nn_FP)
)

nn_f1 <- ifelse(
  nn_precision + nn_sensitivity == 0,
  0,
  2 * nn_precision * nn_sensitivity /
    (nn_precision + nn_sensitivity)
)

nn_balanced_accuracy <- (
  nn_sensitivity + nn_specificity
) / 2

nn_results <- data.frame(
  Accuracy = nn_accuracy,
  Sensitivity = nn_sensitivity,
  Specificity = nn_specificity,
  Precision = nn_precision,
  F1_Score = nn_f1,
  Balanced_Accuracy = nn_balanced_accuracy
)

print(nn_results)

write.csv(
  nn_results,
  "neural_network_results.csv",
  row.names = FALSE
)

saveRDS(
  list(
    model = nn_model,
    predictions = nn_predictions,
    probabilities = nn_probabilities,
    results = nn_results
  ),
  "neural_network_results.rds"
)


############################################################
# SECTION 16: COMPARISON OF ALL FOUR CLASSIFICATION MODELS
############################################################

# Combine the performance measures from all four models

model_comparison <- data.frame(
  
  Model = c(
    "Logistic Regression",
    "Support Vector Machine",
    "K-Nearest Neighbours",
    "Neural Network"
  ),
  
  Accuracy = c(
    0.8431613,
    0.8435708,
    0.8435708,
    nn_accuracy
  ),
  
  Sensitivity = c(
    0.04188482,
    0,
    0.04973822,
    nn_sensitivity
  ),
  
  Specificity = c(
    0.9917476,
    1,
    0.9907767,
    nn_specificity
  ),
  
  Precision = c(
    0.4848485,
    0,
    0.5,
    nn_precision
  ),
  
  F1_Score = c(
    0.07710843,
    0,
    0.09047619,
    nn_f1
  ),
  
  Balanced_Accuracy = c(
    0.5168162,
    0.5,
    0.5202575,
    nn_balanced_accuracy
  )
)

# Display the comparison table

print(model_comparison)

# Save the comparison table

write.csv(
  model_comparison,
  "model_comparison.csv",
  row.names = FALSE
)
