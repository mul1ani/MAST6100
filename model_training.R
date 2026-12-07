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