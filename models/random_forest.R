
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

# CALCULATE RANDOM FOREST PERFORMANCE METRICS

# calculate overall classification accuracy
rf_accuracy <- sum(diag(rf_confusion_matrix)) /
  sum(rf_confusion_matrix)

# calculate sensitivity for poorer sleep quality
rf_sensitivity <- rf_confusion_matrix["0", "0"] /
  sum(rf_confusion_matrix["0", ])

# calculate specificity for better sleep quality
rf_specificity <- rf_confusion_matrix["1", "1"] /
  sum(rf_confusion_matrix["1", ])

# calculate balanced accuracy
rf_balanced_accuracy <- (
  rf_sensitivity + rf_specificity
) / 2

# display performance metrics as percentages
rf_accuracy * 100
rf_sensitivity * 100
rf_specificity * 100
rf_balanced_accuracy * 100

# CALCULATE RANDOM FOREST ROC-AUC

# calculate the ROC curve using predicted probabilities
rf_roc <- pROC::roc(
  response = test_target,
  predictor = rf_probabilities[, "1"],
  levels = c("0", "1"),
  direction = "<"
)

# calculate the area under the ROC curve
rf_auc <- pROC::auc(rf_roc)

# display the AUC
rf_auc

# PLOT RANDOM FOREST ROC CURVE

# plot the ROC curve
plot(
  rf_roc,
  main = "Random Forest ROC Curve",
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

# EXAMINE RANDOM FOREST VARIABLE IMPORTANCE

# calculate variable importance measures
rf_importance <- randomForest::importance(rf_model)

# display variable importance values
rf_importance

# PLOT RANDOM FOREST VARIABLE IMPORTANCE

# display variable importance using mean decrease accuracy and gini
randomForest::varImpPlot(
  rf_model,
  main = "Random Forest Variable Importance"
)

# PLOT RANDOM FOREST OOB ERROR

# display the OOB error rate as the number of trees increases
plot(
  rf_model,
  main = "Random Forest OOB Error"
)

# TUNE RANDOM FOREST HYPERPARAMETERS

# set seed to make hyperparameter tuning reproducible
set.seed(123)

# tune mtry using the training data and OOB error
rf_tuning <- randomForest::tuneRF(
  x = rf_train_data[, setdiff(names(rf_train_data), "sleep_quality_binary")],
  y = rf_train_data$sleep_quality_binary,
  mtryStart = 3,
  ntreeTry = 500,
  stepFactor = 1.5,
  improve = 0.01,
  trace = TRUE,
  plot = TRUE,
  doBest = FALSE
)

# display the tuning results
rf_tuning

# TRAIN TUNED RANDOM FOREST MODEL

# set seed to make the tuned model reproducible
set.seed(123)

# train the tuned random forest using two predictors at each split
rf_tuned_model <- randomForest::randomForest(
  sleep_quality_binary ~ .,
  data = rf_train_data,
  ntree = 500,
  mtry = 2,
  importance = TRUE
)

# display the tuned random forest model
print(rf_tuned_model)

# GENERATE TUNED RANDOM FOREST PREDICTIONS

# predict sleep quality probabilities using the tuned model
rf_tuned_probabilities <- predict(
  rf_tuned_model,
  newdata = test_predictors,
  type = "prob"
)

# display the first six predicted probabilities
head(rf_tuned_probabilities)

# GENERATE TUNED RANDOM FOREST CLASS PREDICTIONS

# classify observations using a probability threshold of 0.5
rf_tuned_predictions <- ifelse(
  rf_tuned_probabilities[, "1"] >= 0.5,
  "1",
  "0"
)

# convert predictions into a factor with consistent class levels
rf_tuned_predictions <- factor(
  rf_tuned_predictions,
  levels = c("0", "1")
)

# display the first six predicted classes
head(rf_tuned_predictions)

# EVALUATE TUNED RANDOM FOREST MODEL

# compare actual and predicted sleep quality classes
rf_tuned_confusion_matrix <- table(
  Actual = test_target,
  Predicted = rf_tuned_predictions
)

# display the confusion matrix
rf_tuned_confusion_matrix

# CALCULATE TUNED RANDOM FOREST PERFORMANCE METRICS

# calculate overall classification accuracy
rf_tuned_accuracy <- sum(diag(rf_tuned_confusion_matrix)) /
  sum(rf_tuned_confusion_matrix)

# calculate sensitivity for poorer sleep quality
rf_tuned_sensitivity <- rf_tuned_confusion_matrix["0", "0"] /
  sum(rf_tuned_confusion_matrix["0", ])

# calculate specificity for better sleep quality
rf_tuned_specificity <- rf_tuned_confusion_matrix["1", "1"] /
  sum(rf_tuned_confusion_matrix["1", ])

# calculate balanced accuracy
rf_tuned_balanced_accuracy <- (
  rf_tuned_sensitivity + rf_tuned_specificity
) / 2

# display performance metrics as percentages
rf_tuned_accuracy * 100
rf_tuned_sensitivity * 100
rf_tuned_specificity * 100
rf_tuned_balanced_accuracy * 100

# CALCULATE TUNED RANDOM FOREST ROC-AUC

# calculate the ROC curve using tuned predicted probabilities
rf_tuned_roc <- pROC::roc(
  response = test_target,
  predictor = rf_tuned_probabilities[, "1"],
  levels = c("0", "1"),
  direction = "<"
)

# calculate the area under the ROC curve
rf_tuned_auc <- pROC::auc(rf_tuned_roc)

# display the AUC
rf_tuned_auc