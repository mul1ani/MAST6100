 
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