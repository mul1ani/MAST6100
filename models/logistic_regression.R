
 #############################
 # Logistic Regression Model #
 #############################

 
# load the shared training and testing data
source("model_training.R")

# PREPARE LOGICITSIC REGRESSION TRAINIG DATA
 
 # combine scaled training predictors and target
 logistic_train_data <- data.frame(
   train_predictors_scaled,
   sleep_quality_binary = train_target
 )
 
# PREPARE LOGICITSIC TESTING DATA
 
# combine scaled testing predictors and target
 logistic_test_data <- data.frame(
   test_predictors_scaled,
   sleep_quality_binary = test_target
 )
 
# inspect training and testing dimensions
 dim(logistic_train_data)
 dim(logistic_test_data)
 
# inspect training and testing structures
 str(logistic_train_data)
 str(logistic_test_data)
 
# check for missing values in training data
 colSums(is.na(logistic_train_data))
 
# check for missing values in testing data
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

# GENERATE LOGISTIC REGRESSION PREDICTIONS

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



