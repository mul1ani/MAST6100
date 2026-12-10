
####################
#  Neural Network  #
####################


# GRAPH COLOURS
light_blue <- "#87CEFA"


# LOAD SHARED TRAINING AND TESTING DATA

source("model_training.R")


# PREPARE NEURAL NETWORK TRAINING DATA

# combine scaled training predictors and target
nn_train_data <- data.frame(
  train_predictors_scaled,
  sleep_quality_binary = train_target
)

# check the dimensions of the training data
dim(nn_train_data)

# inspect the training data structure
str(nn_train_data)


# CONVERT TRAINING DATA TO NUMERIC

# convert binary factor predictors to numeric values
nn_train_data$weekday <- as.numeric(
  as.character(nn_train_data$weekday)
)

nn_train_data$working_day <- as.numeric(
  as.character(nn_train_data$working_day)
)

# convert the target variable to numeric values
nn_train_data$sleep_quality_binary <- as.numeric(
  as.character(nn_train_data$sleep_quality_binary)
)

# check the updated data structure
str(nn_train_data)


# PREPARE NEURAL NETWORK TESTING DATA

# combine scaled testing predictors and target
nn_test_data <- data.frame(
  test_predictors_scaled,
  sleep_quality_binary = test_target
)

# check the dimensions of the testing data
dim(nn_test_data)

# inspect the testing data structure
str(nn_test_data)


# CONVERT TESTING DATA TO NUMERIC

# convert binary factor predictors to numeric values
nn_test_data$weekday <- as.numeric(
  as.character(nn_test_data$weekday)
)

nn_test_data$working_day <- as.numeric(
  as.character(nn_test_data$working_day)
)

# convert the target variable to numeric values
nn_test_data$sleep_quality_binary <- as.numeric(
  as.character(nn_test_data$sleep_quality_binary)
)

# check the updated data structure
str(nn_test_data)


# TRAIN NEURAL NETWORK MODEL

# set seed for reproducibility
set.seed(123)

# train the neural network with two hidden layers
nn_model <- neuralnet::neuralnet(
  sleep_quality_binary ~ .,
  data = nn_train_data,
  hidden = c(5, 3),
  act.fct = "logistic",
  linear.output = FALSE,
  err.fct = "ce",
  stepmax = 1e+06
)

# inspect the trained neural network
print(nn_model)


# GENERATE NEURAL NETWORK PREDICTIONS

# generate predicted probabilities for the test observations
nn_probabilities <- neuralnet::compute(
  nn_model,
  nn_test_data[, setdiff(names(nn_test_data), "sleep_quality_binary")]
)$net.result

# inspect the predicted probabilities
head(nn_probabilities)

# convert predicted probabilities into class predictions
nn_predictions <- ifelse(nn_probabilities >= 0.5, 1, 0)

# convert predictions to a factor with consistent class levels
nn_predictions <- factor(
  nn_predictions,
  levels = c(0, 1)
)

# inspect the predicted classes
head(nn_predictions)


# EVALUATE NEURAL NETWORK MODEL

# generate the confusion matrix
nn_confusion_matrix <- table(
  Actual = factor(
    nn_test_data$sleep_quality_binary,
    levels = c(0, 1)
  ),
  Predicted = nn_predictions
)

# display the confusion matrix
nn_confusion_matrix

# calculate overall accuracy
nn_accuracy <- sum(diag(nn_confusion_matrix)) /
  sum(nn_confusion_matrix)

# calculate sensitivity for poorer sleep quality (class 0)
nn_sensitivity <- nn_confusion_matrix["0", "0"] /
  sum(nn_confusion_matrix["0", ])

# calculate specificity for better sleep quality (class 1)
nn_specificity <- nn_confusion_matrix["1", "1"] /
  sum(nn_confusion_matrix["1", ])

# calculate balanced accuracy
nn_balanced_accuracy <- (
  nn_sensitivity + nn_specificity
) / 2

# display evaluation metrics
nn_accuracy
nn_sensitivity
nn_specificity
nn_balanced_accuracy


# CALCULATE NEURAL NETWORK ROC-AUC

# calculate the ROC curve
nn_roc <- pROC::roc(
  response = nn_test_data$sleep_quality_binary,
  predictor = as.vector(nn_probabilities),
  levels = c(0, 1),
  direction = "<"
)

# calculate the area under the ROC curve
nn_auc <- pROC::auc(nn_roc)

# display the AUC
nn_auc


# PLOT NEURAL NETWORK ROC CURVE

# plot the neural network ROC curve
plot(
  nn_roc,
  main = "Neural Network ROC Curve",
  col = light_blue,
  lwd = 2
)

# add a diagonal reference line representing random classification
abline(
  a = 0,
  b = 1,
  lty = 2,
  col = "grey60"
)
