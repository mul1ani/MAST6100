# import data 
sleep_data <- read.csv2("dataset/Dataset.csv")

# examine variable names and data types
str(sleep_data)

# check the number of observations and variables
dim(sleep_data)

# count the number of unique participants
length(unique(sleep_data$user_id))

# display the first few observations
head(sleep_data)

# now we assess MISSING DATA  
# counts missing values in each variable
colSums(is.na(sleep_data))

# calculate the percentage of missing values
# in each variable
round(colMeans(is.na(sleep_data)) * 100, 2)

# counts the total number of incomplete observations
sum(!complete.cases(sleep_data))

# calculates the percentage of incomplete observations
round(mean(!complete.cases(sleep_data)) * 100, 2)




# INITIAL DATA CLEANING

# create a cleaned dataset by removing observations
# with missing sleep quality ratings
sleep_data_clean <- sleep_data[
  !is.na(sleep_data$sleep_quality),
]

# check the dimensions of the cleaned dataset
dim(sleep_data_clean)

sleep_data <- read.csv2("dataset/Dataset.csv")

# crreate a cleaned dataset by removing observations
# with missing sleep quality ratings

sleep_data_clean <- sleep_data[
  !is.na(sleep_data$sleep_quality),
]
ls()

dim(sleep_data_clean)

sum(is.na(sleep_data_clean$sleep_quality))

length(unique(sleep_data_clean$user_id))

# check for missing values in sleep quality
sum(is.na(sleep_data_clean$sleep_quality))

# check the number of unique participants
length(unique(sleep_data_clean$user_id))
