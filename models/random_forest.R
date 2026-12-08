
#########################
#  Random Forest Model  #
#########################


# PREPARE RANDOM FOREST TRAINIG DATA

rf_train_data <- data.frame(
  train_predictors,
  sleep_quality_binary = train_target
)

# check the dimensions of the training data
dim(rf_train_data)

# inspect the training data structure
str(rf_train_data)

# PREPARE RANDOM FOREST TESTING DATA

# combine testing predictors and target
rf_test_data <- data.frame(
  test_predictors,
  sleep_quality_binary = test_target
)

# check the dimensions of the testing data
dim(rf_test_data)

# inspect the testing data structure
str(rf_test_data)

# TRAIN RANDOM FOREST MODEL

# set seed to make the model results reproducible
set.seed(123)

# train a random forest with 500 decision trees
rf_model <- randomForest::randomForest(
  sleep_quality_binary ~ .,
  data = rf_train_data,
  ntree = 500,
  importance = TRUE
)

# display the fitted random forest model
print(rf_model)


# GENERATE RANDOM FOREST PREDICTIONS

# predict sleep quality probabilities using the testing predictors
rf_probabilities <- predict(
  rf_model,
  newdata = test_predictors,
  type = "prob"
)

# display the first six predicted probabilities
head(rf_probabilities)

# GENERATE RANDOM FOREST CLASS PREDICTIONS

# classify observations using a probability threshold of 0.5
rf_predictions <- ifelse(
  rf_probabilities[, "1"] >= 0.5,
  "1",
  "0"
)

# convert predictions into a factor with consistent class levels
rf_predictions <- factor(
  rf_predictions,
  levels = c("0", "1")
)

# display the first six predicted classes
head(rf_predictions)

# EVALUATE RANDOM FOREST MODEL

# compare actual and predicted sleep quality classes
rf_confusion_matrix <- table(
  Actual = test_target,
  Predicted = rf_predictions
)

# display the confusion matrix
rf_confusion_matrix