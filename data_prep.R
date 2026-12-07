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
