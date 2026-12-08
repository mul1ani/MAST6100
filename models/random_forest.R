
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