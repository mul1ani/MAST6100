 
 ##################################
 #  SUPPORT VECTOR MACHINE MODEL  #
 ##################################

# load the shared training and testing data
source("model_training.R")

install.packages("e1071")

# PREPARE SVM TRAINING DATA

# combine scaled training predictors and target
svm_train_data <- data.frame(
  train_predictors_scaled,
  sleep_quality_binary = train_target
)

# check the dimensions of the training data
dim(svm_train_data)

# inspect the training data structure
str(svm_train_data)

# PREPARE SVM TESTING DATA

# combine scaled testing predictors and target
svm_test_data <- data.frame(
  test_predictors_scaled,
  sleep_quality_binary = test_target
)

# check the dimensions of the testing data
dim(svm_test_data)

# inspect the testing data structure
str(svm_test_data)

# TRAIN SUPPORT VECTOR MACHINE MODEL

# set seed to make model results reproducible
set.seed(123)

# train an SVM using a radial basis function kernel
svm_model <- e1071::svm(
  sleep_quality_binary ~ .,
  data = svm_train_data,
  kernel = "radial",
  cost = 1,
  gamma = 1 / 10,
  scale = FALSE,
  probability = TRUE
)

# display the fitted SVM model
print(svm_model)

# GENERATE SVM PREDICTIONS

# predict sleep quality for the testing observations
svm_predictions <- predict(
  svm_model,
  newdata = svm_test_data
)

# display the first six predictions
head(svm_predictions)

# check the number of predictions generated
length(svm_predictions)

# EVALUATE SVM CLASSIFICATIONS

# compare predicted classes with actual sleep quality
svm_confusion_matrix <- table(
  Actual = svm_test_data$sleep_quality_binary,
  Predicted = svm_predictions
)

# display the confusion matrix
svm_confusion_matrix

# CALCULATE SVM PERFORMANCE METRICS

# calculate overall classification accuracy
svm_accuracy <- sum(diag(svm_confusion_matrix)) /
  sum(svm_confusion_matrix)

# calculate sensitivity for poorer sleep quality (class 0)
svm_sensitivity <- svm_confusion_matrix["0", "0"] /
  sum(svm_confusion_matrix["0", ])

# calculate specificity for better sleep quality (class 1)
svm_specificity <- svm_confusion_matrix["1", "1"] /
  sum(svm_confusion_matrix["1", ])

# calculate balanced accuracy
svm_balanced_accuracy <- (
  svm_sensitivity + svm_specificity
) / 2

# display the evaluation metrics
svm_accuracy
svm_sensitivity
svm_specificity
svm_balanced_accuracy