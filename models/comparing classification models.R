######################################
#  COMPARING CLASSIFICATION MODELS  #
######################################

# load the shared training and testing data
source("model_training.R")
# load the four trained classification models
source("models/logistic regression.R")
source("models/random forest.R")
source("models/support vector machine.R")
source("models/neural network.R")


# MODEL COMPARISON TABLE 

# combine the test-set performance metrics from all four models
model_comparison <- data.frame(
  Model = c(
    "Logistic Regression",
    "Random Forest",
    "Support Vector Machine",
    "Neural Network"
  ),
  Accuracy = c(80.53, 81.35, 80.02, 78.80),
  Sensitivity = c(20.52, 32.75, 17.47, 27.95),
  Specificity = c(98.80, 96.14, 99.07, 94.28),
  Balanced_Accuracy = c(59.66, 64.45, 58.27, 61.11),
  AUC = c(0.7021, 0.7009, 0.7021, 0.6823)
)

# display the comparison table
print(model_comparison)