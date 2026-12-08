# LOAD FIXED DATASE

# load the completed data preparation script
source("data_prep.R")

# IDENTIFY UNIQUE PARTICIPANTS

# identify all unique participant IDs
participant_ids <- unique(sleep_data_prepared$user_id)

# count the number of unique participants
length(participant_ids)


# SPLIT PARTICIPANTS INTO TRAINING AND TESTING SETS

# set a random seed to make the split reproducible
set.seed(123)

# randomly select 80% of participants for training
train_participant_ids <- sample(
  participant_ids,
  size = floor(0.8 * length(participant_ids))
)

# assign the remaining participants to testing
test_participant_ids <- setdiff(
  participant_ids,
  train_participant_ids
)

# check the number of participants in each group
length(train_participant_ids)
length(test_participant_ids)



# CREATE TRAINING AND TESTING DATASETS

# create the training dataset using selected participant IDs
training_data <- sleep_data_prepared[
  sleep_data_prepared$user_id %in% train_participant_ids,
]

# create the testing dataset using remaining participant IDs
testing_data <- sleep_data_prepared[
  sleep_data_prepared$user_id %in% test_participant_ids,
]

# check the dimensions of the training dataset
dim(training_data)

# check the dimensions of the testing dataset
dim(testing_data)

# CHECK FOR PARTICIPANT OVERLAP

# identify participants appearing in both datasets
participant_overlap <- intersect(
  training_data$user_id,
  testing_data$user_id
)

# count the number of overlapping participants
length(participant_overlap)


# CHECK TARGET CLASS DISTRIBUTION

# count sleep quality classes in the training dataset
table(training_data$sleep_quality_binary)

# calculate training class percentages
prop.table(
  table(training_data$sleep_quality_binary)
) * 100

# count sleep quality classes in the testing dataset
table(testing_data$sleep_quality_binary)

# calculate testing class percentages
prop.table(
  table(testing_data$sleep_quality_binary)
) * 100


# INSPECT TRAINING DATA STRUCTURE

# examine the structure of the training dataset
str(training_data)

# examine the summary of the training dataset
summary(training_data)


# CONVERT BINARY PREDICTORS

# convert weekday into a categorical variable
training_data$weekday <- factor(training_data$weekday)

# convert working_day into a categorical variable
training_data$working_day <- factor(training_data$working_day)

# check the updated variable types
str(training_data[c("weekday", "working_day")])

# convert weekday using the training factor levels
testing_data$weekday <- factor(
  testing_data$weekday,
  levels = levels(training_data$weekday)
)

# convert working_day using the training factor levels
testing_data$working_day <- factor(
  testing_data$working_day,
  levels = levels(training_data$working_day)
)

# check the updated testing variable types
str(testing_data[c("weekday", "working_day")])

# check for missing values in training binary predictors
colSums(is.na(training_data[c("weekday", "working_day")]))

# check for missing values in testing binary predictors
colSums(is.na(testing_data[c("weekday", "working_day")]))


# SEPARATE PREDICTORS AND TARGET

# store participant IDs separately
train_user_id <- training_data$user_id
test_user_id <- testing_data$user_id

# extract the target variable
train_target <- training_data$sleep_quality_binary
test_target <- testing_data$sleep_quality_binary

# select the ten predictor variables
train_predictors <- training_data[c(
  "weekday",
  "working_day",
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

test_predictors <- testing_data[c(
  "weekday",
  "working_day",
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

# check training predictor dimensions
dim(train_predictors)

# check testing predictor dimensions
dim(test_predictors)

# check training target length
length(train_target)

# check testing target length
length(test_target)