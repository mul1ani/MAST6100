# LOAD FIXED DATASE

# load the completed data preparation script
source("data_prep.R")

# IDENTIFY UNIQUE PARTICIPANTS

# identify all unique participant IDs
participant_ids <- unique(sleep_data_prepared$user_id)

# count the number of unique participants
length(participant_ids)


# SPLIT PARTICIPANTS INTO TRAINING AND TESTING SETS

# set a random seed to make the split reproducible
set.seed(123)

# randomly select 80% of participants for training
train_participant_ids <- sample(
  participant_ids,
  size = floor(0.8 * length(participant_ids))
)

# assign the remaining participants to testing
test_participant_ids <- setdiff(
  participant_ids,
  train_participant_ids
)

# check the number of participants in each group
length(train_participant_ids)
length(test_participant_ids)



# CREATE TRAINING AND TESTING DATASETS

# create the training dataset using selected participant IDs
training_data <- sleep_data_prepared[
  sleep_data_prepared$user_id %in% train_participant_ids,
]

# create the testing dataset using remaining participant IDs
testing_data <- sleep_data_prepared[
  sleep_data_prepared$user_id %in% test_participant_ids,
]

# check the dimensions of the training dataset
dim(training_data)

# check the dimensions of the testing dataset
dim(testing_data)

# CHECK FOR PARTICIPANT OVERLAP

# identify participants appearing in both datasets
participant_overlap <- intersect(
  training_data$user_id,
  testing_data$user_id
)

# count the number of overlapping participants
length(participant_overlap)


# CHECK TARGET CLASS DISTRIBUTION

# count sleep quality classes in the training dataset
table(training_data$sleep_quality_binary)

# calculate training class percentages
prop.table(
  table(training_data$sleep_quality_binary)
) * 100

# count sleep quality classes in the testing dataset
table(testing_data$sleep_quality_binary)

# calculate testing class percentages
prop.table(
  table(testing_data$sleep_quality_binary)
) * 100


# INSPECT TRAINING DATA STRUCTURE

# examine the structure of the training dataset
str(training_data)

# examine the summary of the training dataset
summary(training_data)


# CONVERT BINARY PREDICTORS

# convert weekday into a categorical variable
training_data$weekday <- factor(training_data$weekday)

# convert working_day into a categorical variable
training_data$working_day <- factor(training_data$working_day)

# check the updated variable types
str(training_data[c("weekday", "working_day")])

# convert weekday using the training factor levels
testing_data$weekday <- factor(
  testing_data$weekday,
  levels = levels(training_data$weekday)
)

# convert working_day using the training factor levels
testing_data$working_day <- factor(
  testing_data$working_day,
  levels = levels(training_data$working_day)
)

# check the updated testing variable types
str(testing_data[c("weekday", "working_day")])

# check for missing values in training binary predictors
colSums(is.na(training_data[c("weekday", "working_day")]))

# check for missing values in testing binary predictors
colSums(is.na(testing_data[c("weekday", "working_day")]))


# SEPARATE PREDICTORS AND TARGET

# store participant IDs separately
train_user_id <- training_data$user_id
test_user_id <- testing_data$user_id

# extract the target variable
train_target <- training_data$sleep_quality_binary
test_target <- testing_data$sleep_quality_binary

# select the ten predictor variables
train_predictors <- training_data[c(
  "weekday",
  "working_day",
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

test_predictors <- testing_data[c(
  "weekday",
  "working_day",
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

# check training predictor dimensions
dim(train_predictors)

# check testing predictor dimensions
dim(test_predictors)

# check training target length
length(train_target)

# check testing target length
length(test_target)


# NUMERICAL PREDICTORS

# select continuous numerical predictors
numeric_predictors <- c(
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)

# check the selected numerical predictor names
numeric_predictors

# CALCULATE SCALING PARAMETERS

# calculate the mean of each numerical predictor
train_means <- sapply(
  train_predictors[numeric_predictors],
  mean
)

# calculate the standard deviation of each numerical predictor
train_sds <- sapply(
  train_predictors[numeric_predictors],
  sd
)

# display the training means
train_means

# display the training standard deviations
train_sds

# STANDARDISE TRAINING PREDICTORS

# create a copy of the training predictors
train_predictors_scaled <- train_predictors

# standardise continuous numerical predictors
train_predictors_scaled[numeric_predictors] <- scale(
  train_predictors[numeric_predictors],
  center = train_means,
  scale = train_sds
)

# display the first six rows of the scaled predictors
head(train_predictors_scaled)

# STANDARDISE TESTING PREDICTORS

# create a copy of the testing predictors
test_predictors_scaled <- test_predictors

# standardise testing predictors using training parameters
test_predictors_scaled[numeric_predictors] <- scale(
  test_predictors[numeric_predictors],
  center = train_means,
  scale = train_sds
)

# display the first six rows of the scaled testing predictors
head(test_predictors_scaled)


# VERIFYING TRAINING  SCALING

# calculate the means of the scaled training predictors
colMeans(train_predictors_scaled[numeric_predictors])

# calculate the standard deviations of the scaled training predictors
sapply(
  train_predictors_scaled[numeric_predictors],
  sd
)

# calculate the means of the scaled training predictors
colMeans(train_predictors_scaled[numeric_predictors])

# check for missing values in scaled testing predictors
colSums(is.na(test_predictors_scaled))

# check the dimensions of the scaled testing predictors
dim(test_predictors_scaled)

# CHECK TARGET VARIABLE LEVELS

# check the training target levels
levels(train_target)

# check the testing target levels
levels(test_target)

# check the training target structure
str(train_target)

# count observations in each training class
table(train_target)

# calculate training class percentages
prop.table(table(train_target)) * 100

# count observations in each testing class
table(test_target)

# calculate testing class percentages
prop.table(table(test_target)) * 100


# PREPARE LOGISTIC REGRESSION DATA

# combine scaled training predictors and target
logistic_train_data <- data.frame(
  train_predictors_scaled,
  sleep_quality_binary = train_target
)

# inspect the dimensions
dim(logistic_train_data)

# inspect the dataset structure
str(logistic_train_data)

# PREPARE LOGISTIC REGRESSION TEST DATA

# combine scaled testing predictors and target
logistic_test_data <- data.frame(
  test_predictors_scaled,
  sleep_quality_binary = test_target
)

# inspect the dimensions
dim(logistic_test_data)

# inspect the dataset structure
str(logistic_test_data)


# CHECK LOGISTIC REGRESSION DATA

# check missing values in training data
colSums(is.na(logistic_train_data))

# check missing values in testing data
colSums(is.na(logistic_test_data))

# TRAIN LOGISTIC REGRESSION MODEL

# fit a logistic regression model using all ten predictors
logistic_model <- glm(
  sleep_quality_binary ~ .,
  data = logistic_train_data,
  family = binomial
)

# display the fitted model
summary(logistic_model)

# 27. GENERATE LOGISTIC REGRESSION PREDICTIONS

# predict probabilities of better sleep quality
logistic_probabilities <- predict(
  logistic_model,
  newdata = logistic_test_data,
  type = "response"
)

# display the first six predicted probabilities
head(logistic_probabilities)


# GENERATE CLASS PREDICTIONS

# convert predicted probabilities into class predictions
logistic_predictions <- ifelse(
  logistic_probabilities >= 0.5,
  1,
  0
)

# convert predictions into a factor
logistic_predictions <- factor(
  logistic_predictions,
  levels = c(0, 1)
)

# inspect the first six predictions
head(logistic_predictions)

# count predicted observations in each class
table(logistic_predictions)

# CONFUSION MATRIX

# compare predicted and actual sleep quality classes
logistic_confusion_matrix <- table(
  Actual = test_target,
  Predicted = logistic_predictions
)

# display the confusion matrix
logistic_confusion_matrix


# CALCULATE MODEL ACCURACY

# calculate the proportion of correct predictions
logistic_accuracy <- sum(
  diag(logistic_confusion_matrix)
) / sum(logistic_confusion_matrix)

# display model accuracy as a percentage
logistic_accuracy * 100

# CALCULATE SENSITIVITY AND SPECIFICITY

# calculate sensitivity for poorer sleep quality
logistic_sensitivity <- logistic_confusion_matrix[1, 1] /
  sum(logistic_confusion_matrix[1, ])

# calculate specificity for poorer sleep quality
logistic_specificity <- logistic_confusion_matrix[2, 2] /
  sum(logistic_confusion_matrix[2, ])

# display sensitivity as a percentage
logistic_sensitivity * 100

# display specificity as a percentage
logistic_specificity * 100

# CALCULATE BALANCE ACCURACY

# calculate balanced accuracy using sensitivity and specificity
logistic_balanced_accuracy <- (
  logistic_sensitivity + logistic_specificity
) / 2

# display balanced accuracy as a percentage
logistic_balanced_accuracy * 100

# check whether the pROC package is installed
requireNamespace("pROC", quietly = TRUE)

# CALCULATE ROC-AUC

# generate the ROC curve using actual classes and predicted probabilities
logistic_roc <- pROC::roc(
  response = test_target,
  predictor = logistic_probabilities,
  levels = c("0", "1"),
  direction = "<"
)

# calculate the area under the ROC curve
logistic_auc <- pROC::auc(logistic_roc)

# display the AUC value
logistic_auc


# PLOTTING ROC CURVE

# plot the receiver operating characteristic curve
plot(
  logistic_roc,
  main = "ROC Curve - Logistic Regression",
  col = "blue",
  lwd = 2
)

# add a diagonal reference line representing random classification
abline(
  a = 0,
  b = 1,
  lty = 2,
  col = "red"
)