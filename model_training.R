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
