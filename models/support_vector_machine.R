 
 ##################################
 #  SUPPORT VECTOR MACHINE MODEL  #
 ##################################

# load the shared training and testing data
source("model_training.R")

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

# EXTRACT SVM PREDICTED PROBABILITIES

# extract predicted class probabilities
svm_probabilities <- attr(
  predict(
    svm_model,
    newdata = svm_test_data,
    probability = TRUE
  ),
  "probabilities"
)

# extract probabilities for better sleep quality (class 1)
svm_probability_class1 <- svm_probabilities[, "1"]

# display the first six probabilities
head(svm_probability_class1)

# CALCULATE SVM ROC-AUC

# generate the ROC curve using class 1 as the positive class
svm_roc <- pROC::roc(
  response = svm_test_data$sleep_quality_binary,
  predictor = svm_probability_class1,
  levels = c("0", "1"),
  direction = "<"
)

# calculate the area under the ROC curve
svm_auc <- pROC::auc(svm_roc)

# display the AUC value
svm_auc

# plot the ROC curve
plot(
  svm_roc,
  main = "Support Vector Machine ROC Curve",
  col = "blue"
)

# CHECK TRAINING PARTICIPANT IDS

# check the number of training participant IDs
length(train_user_id)

# check the number of training observations
nrow(svm_train_data)

# check the number of unique training participants
length(unique(train_user_id))

# CREATE PARTICIPANT-LEVEL CROSS-VALIDATION FOLDS

# set seed to make fold allocation reproducible
set.seed(123)

# create a dataset containing unique participant IDs
participant_fold_map <- data.frame(
  user_id = unique(train_user_id)
)

# randomly allocate participants across five folds
participant_fold_map$fold <- sample(
  rep(1:5, length.out = nrow(participant_fold_map))
)

# assign each training observation to its participant's fold
svm_folds <- participant_fold_map$fold[
  match(train_user_id, participant_fold_map$user_id)
]

# display the number of participants in each fold
table(participant_fold_map$fold)

# display the number of observations in each fold
table(svm_folds)

# PREPARE PARTICIPANT-LEVEL SVM TUNING

# create the candidate hyperparameter combinations
svm_parameter_grid <- expand.grid(
  cost = c(0.1, 1, 10, 100),
  gamma = c(0.001, 0.01, 0.1, 1)
)

# display the parameter combinations
svm_parameter_grid

# check the number of combinations
nrow(svm_parameter_grid)

# PERFORM PARTICIPANT-LEVEL SVM CROSS-VALIDATION

# identify numeric predictors for fold-specific scaling
svm_numeric_predictors <- names(train_predictors)[
  sapply(train_predictors, is.numeric)
]

# create a results data frame
svm_cv_results <- data.frame(
  cost = svm_parameter_grid$cost,
  gamma = svm_parameter_grid$gamma,
  balanced_accuracy = NA_real_
)

# evaluate every hyperparameter combination
for (i in seq_len(nrow(svm_parameter_grid))) {
  
  # store balanced accuracy for each fold
  fold_balanced_accuracy <- numeric(5)
  
  # perform five-fold cross-validation
  for (fold in 1:5) {
    
    # identify training and validation observations
    fold_train_indices <- which(svm_folds != fold)
    fold_valid_indices <- which(svm_folds == fold)
    
    # separate training and validation predictors
    fold_train_predictors <- train_predictors[fold_train_indices, ]
    fold_valid_predictors <- train_predictors[fold_valid_indices, ]
    
    # calculate scaling parameters using fold training data only
    fold_means <- sapply(
      fold_train_predictors[, svm_numeric_predictors, drop = FALSE],
      mean
    )
    
    fold_sds <- sapply(
      fold_train_predictors[, svm_numeric_predictors, drop = FALSE],
      sd
    )
    
    # scale training predictors
    fold_train_predictors[, svm_numeric_predictors] <- scale(
      fold_train_predictors[, svm_numeric_predictors, drop = FALSE],
      center = fold_means,
      scale = fold_sds
    )
    
    # apply the same scaling parameters to validation predictors
    fold_valid_predictors[, svm_numeric_predictors] <- scale(
      fold_valid_predictors[, svm_numeric_predictors, drop = FALSE],
      center = fold_means,
      scale = fold_sds
    )
    
    # combine predictors with their respective target values
    fold_train_data <- data.frame(
      fold_train_predictors,
      sleep_quality_binary = train_target[fold_train_indices]
    )
    
    fold_valid_data <- data.frame(
      fold_valid_predictors,
      sleep_quality_binary = train_target[fold_valid_indices]
    )
    
    # train the SVM using the current parameter combination
    fold_svm_model <- e1071::svm(
      sleep_quality_binary ~ .,
      data = fold_train_data,
      kernel = "radial",
      cost = svm_parameter_grid$cost[i],
      gamma = svm_parameter_grid$gamma[i],
      scale = FALSE
    )
    
    # predict sleep quality for validation observations
    fold_predictions <- predict(
      fold_svm_model,
      newdata = fold_valid_data
    )
    
    # calculate the confusion matrix
    fold_confusion_matrix <- table(
      Actual = factor(
        fold_valid_data$sleep_quality_binary,
        levels = c("0", "1")
      ),
      Predicted = factor(
        fold_predictions,
        levels = c("0", "1")
      )
    )
    
    # calculate sensitivity for poorer sleep quality
    fold_sensitivity <- fold_confusion_matrix["0", "0"] /
      sum(fold_confusion_matrix["0", ])
    
    # calculate specificity for better sleep quality
    fold_specificity <- fold_confusion_matrix["1", "1"] /
      sum(fold_confusion_matrix["1", ])
    
    # calculate balanced accuracy
    fold_balanced_accuracy[fold] <- (
      fold_sensitivity + fold_specificity
    ) / 2
  }
  
  # calculate mean balanced accuracy across five folds
  svm_cv_results$balanced_accuracy[i] <- mean(
    fold_balanced_accuracy
  )
}

# display the cross-validation results
svm_cv_results

# TRAIN TUNED SUPPORT VECTOR MACHINE MODEL

# set seed to make model results reproducible
set.seed(123)

# train the SVM using the best cross-validation parameters
svm_tuned_model <- e1071::svm(
  sleep_quality_binary ~ .,
  data = svm_train_data,
  kernel = "radial",
  cost = 10,
  gamma = 0.1,
  scale = FALSE,
  probability = TRUE
)

# display the fitted tuned SVM model
print(svm_tuned_model)

# GENERATE TUNED SVM PREDICTIONS

# predict sleep quality for the testing observations
svm_tuned_predictions <- predict(
  svm_tuned_model,
  newdata = svm_test_data
)

# display the first six predictions
head(svm_tuned_predictions)

# check the number of predictions generated
length(svm_tuned_predictions)

# EVALUATE TUNED SVM CLASSIFICATIONS

# compare predicted classes with actual sleep quality
svm_tuned_confusion_matrix <- table(
  Actual = svm_test_data$sleep_quality_binary,
  Predicted = svm_tuned_predictions
)

# display the confusion matrix
svm_tuned_confusion_matrix

# CALCULATE TUNED SVM PERFORMANCE METRICS

# calculate overall classification accuracy
svm_tuned_accuracy <- sum(diag(svm_tuned_confusion_matrix)) /
  sum(svm_tuned_confusion_matrix)

# calculate sensitivity for poorer sleep quality (class 0)
svm_tuned_sensitivity <- svm_tuned_confusion_matrix["0", "0"] /
  sum(svm_tuned_confusion_matrix["0", ])

# calculate specificity for better sleep quality (class 1)
svm_tuned_specificity <- svm_tuned_confusion_matrix["1", "1"] /
  sum(svm_tuned_confusion_matrix["1", ])

# calculate balanced accuracy
svm_tuned_balanced_accuracy <- (
  svm_tuned_sensitivity + svm_tuned_specificity
) / 2

# display the evaluation metrics
svm_tuned_accuracy
svm_tuned_sensitivity
svm_tuned_specificity
svm_tuned_balanced_accuracy

# EXTRACT TUNED SVM PREDICTED PROBABILITIES

# extract predicted class probabilities
svm_tuned_probabilities <- attr(
  predict(
    svm_tuned_model,
    newdata = svm_test_data,
    probability = TRUE
  ),
  "probabilities"
)

# extract probabilities for better sleep quality (class 1)
svm_tuned_probability_class1 <- svm_tuned_probabilities[, "1"]

# display the first six probabilities
head(svm_tuned_probability_class1)

# CALCULATE TUNED SVM ROC-AUC

# generate the ROC curve using class 1 as the positive class
svm_tuned_roc <- pROC::roc(
  response = svm_test_data$sleep_quality_binary,
  predictor = svm_tuned_probability_class1,
  levels = c("0", "1"),
  direction = "<"
)

# calculate the area under the ROC curve
svm_tuned_auc <- pROC::auc(svm_tuned_roc)

# display the AUC value
svm_tuned_auc

# plot the ROC curve
plot(
  svm_tuned_roc,
  main = "Tuned Support Vector Machine ROC Curve",
  col = "blue"
)