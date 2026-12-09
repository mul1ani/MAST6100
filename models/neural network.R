
 ####################
 #  Neural Network  #
 ####################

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

#  GENERATE NEURAL NETWORK PREDICTIONS

# generate predicted probabilities for the test observations
nn_probabilities <- neuralnet::compute(
  nn_model,
  nn_test_data[, setdiff(names(nn_test_data), "sleep_quality_binary")]
)$net.result

# inspect the predicted probabilities
head(nn_probabilities)
