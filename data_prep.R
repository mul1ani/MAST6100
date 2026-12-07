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


# ASSESING PREDICTORS

# identify the initial candidate predictors
candidate_predictors <- c(
  "prebed_30_Usage_sum_duration",
  "prebed_60_Usage_sum_duration",
  "prebed_120_Usage_sum_duration",
  "prebed_180_Usage_sum_duration",
  "weekday",
  "working_day",
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6"
)

candidate_predictors
candidate_predictors <- c("weekday", "working_day", "sleep_time")
ls()

candidate_predictors

candidate_predictors <- c(
  "prebed_30_Usage_sum_duration",
  "prebed_60_Usage_sum_duration",
  "prebed_120_Usage_sum_duration",
  "prebed_180_Usage_sum_duration",
  "weekday",
  "working_day",
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6"
)

ls()

candidate_predictors

str(sleep_data_clean[candidate_predictors])

# display summary statistics for candidate predictors
summary(sleep_data_clean[candidate_predictors])



# CORRELATION ALAYSIS

# select the four smartphone usage variables
phone_usage <- sleep_data_clean[c(
  "prebed_30_Usage_sum_duration",
  "prebed_60_Usage_sum_duration",
  "prebed_120_Usage_sum_duration",
  "prebed_180_Usage_sum_duration"
)]

# calculate the correlation matrix
phone_correlations <- cor(phone_usage)

# display the correlation matrix
round(phone_correlations, 3)

# is transformstion appropriate 
all(
  sleep_data_clean$prebed_60_Usage_sum_duration >=
    sleep_data_clean$prebed_30_Usage_sum_duration
)

all(
  sleep_data_clean$prebed_120_Usage_sum_duration >=
    sleep_data_clean$prebed_60_Usage_sum_duration
)

all(
  sleep_data_clean$prebed_180_Usage_sum_duration >=
    sleep_data_clean$prebed_120_Usage_sum_duration
)

# CREATE NON-OVERLAPPING USAGE INTERVALS

# create a copy of the cleaned dataset
sleep_data_intervals <- sleep_data_clean


# calculate smartphone usage in separate time intervals
sleep_data_intervals$usage_0_30 <-
  sleep_data_clean$prebed_30_Usage_sum_duration

sleep_data_intervals$usage_30_60 <-
  sleep_data_clean$prebed_60_Usage_sum_duration -
  sleep_data_clean$prebed_30_Usage_sum_duration

sleep_data_intervals$usage_60_120 <-
  sleep_data_clean$prebed_120_Usage_sum_duration -
  sleep_data_clean$prebed_60_Usage_sum_duration

sleep_data_intervals$usage_120_180 <-
  sleep_data_clean$prebed_180_Usage_sum_duration -
  sleep_data_clean$prebed_120_Usage_sum_duration

sleep_data_intervals <- sleep_data_clean

dim(sleep_data_intervals)

# calculate smartphone usage in separate time intervals
sleep_data_intervals$usage_0_30 <-
  sleep_data_clean$prebed_30_Usage_sum_duration

sleep_data_intervals$usage_30_60 <-
  sleep_data_clean$prebed_60_Usage_sum_duration -
  sleep_data_clean$prebed_30_Usage_sum_duration

sleep_data_intervals$usage_60_120 <-
  sleep_data_clean$prebed_120_Usage_sum_duration -
  sleep_data_clean$prebed_60_Usage_sum_duration

sleep_data_intervals$usage_120_180 <-
  sleep_data_clean$prebed_180_Usage_sum_duration -
  sleep_data_clean$prebed_120_Usage_sum_duration


# calculate usage in the final 30 minutes before bed
sleep_data_intervals$usage_0_30 <-
  sleep_data_clean$prebed_30_Usage_sum_duration


# calculate usage between 60 and 120 minutes before bed
sleep_data_intervals$usage_60_120 <-
  sleep_data_clean$prebed_120_Usage_sum_duration -
  sleep_data_clean$prebed_60_Usage_sum_duration


# calculate usage between 120 and 180 minutes before bed
sleep_data_intervals$usage_120_180 <-
  sleep_data_clean$prebed_180_Usage_sum_duration -
  sleep_data_clean$prebed_120_Usage_sum_duration

# select the four new usage interval variables
usage_intervals <- sleep_data_intervals[c(
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]
# inspect summary statistics
summary(usage_intervals)

usage_intervals <- sleep_data_intervals[c(
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]


# create the four separate smartphone usage intervals

sleep_data_intervals$usage_0_30 <-
  sleep_data_clean$prebed_30_Usage_sum_duration

sleep_data_intervals$usage_30_60 <-
  sleep_data_clean$prebed_60_Usage_sum_duration -
  sleep_data_clean$prebed_30_Usage_sum_duration

sleep_data_intervals$usage_60_120 <-
  sleep_data_clean$prebed_120_Usage_sum_duration -
  sleep_data_clean$prebed_60_Usage_sum_duration

sleep_data_intervals$usage_120_180 <-
  sleep_data_clean$prebed_180_Usage_sum_duration -
  sleep_data_clean$prebed_120_Usage_sum_duration

names(sleep_data_intervals)

usage_intervals <- sleep_data_intervals[c(
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]


sleep_data_intervals$usage_60_120 <-
  sleep_data_clean$prebed_120_Usage_sum_duration -
  sleep_data_clean$prebed_60_Usage_sum_duration

names(sleep_data_intervals)[
  names(sleep_data_intervals) %in% c(
    "usage_0_30",
    "usage_30_60",
    "usage_60_120",
    "usage_120_180"
  )
]

usage_intervals <- sleep_data_intervals[c(
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

summary(usage_intervals)


# check for negative usage values in each interval
colSums(usage_intervals < 0)

# check whether any interval values are missing
colSums(is.na(usage_intervals))

# check whether all intervals stay within their expected duration
c(
  usage_0_30 = max(usage_intervals$usage_0_30),
  usage_30_60 = max(usage_intervals$usage_30_60),
  usage_60_120 = max(usage_intervals$usage_60_120),
  usage_120_180 = max(usage_intervals$usage_120_180)
)

# calculate correlations between non-overlapping intervals
interval_correlations <- cor(usage_intervals)

# display the correlation matrix
round(interval_correlations, 3)



# NON-OVERLAPPING PHONE USAGE INTERVALS

# calculate correlations between non-overlapping intervals
interval_correlations <- cor(usage_intervals)

# display the correlation matrix
round(interval_correlations, 3)


# 6. NON-OVERLAPPING PHONE USAGE INTERVALS

# create a separate dataset for the derived intervals
sleep_data_intervals <- sleep_data_clean


# calculate smartphone usage during the first 30 minutes
sleep_data_intervals$usage_0_30 <-
  sleep_data_clean$prebed_30_Usage_sum_duration

# calculate smartphone usage between 30 and 60 minutes
sleep_data_intervals$usage_30_60 <-
  sleep_data_clean$prebed_60_Usage_sum_duration -
  sleep_data_clean$prebed_30_Usage_sum_duration

# calculate smartphone usage between 60 and 120 minutes
sleep_data_intervals$usage_60_120 <-
  sleep_data_clean$prebed_120_Usage_sum_duration -
  sleep_data_clean$prebed_60_Usage_sum_duration

# calculate smartphone usage between 120 and 180 minutes
sleep_data_intervals$usage_120_180 <-
  sleep_data_clean$prebed_180_Usage_sum_duration -
  sleep_data_clean$prebed_120_Usage_sum_duration


# create a dataset containing only the derived intervals
usage_intervals <- sleep_data_intervals[c(
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]


# display the names of the derived interval variables
names(sleep_data_intervals)[
  names(sleep_data_intervals) %in% c(
    "usage_0_30",
    "usage_30_60",
    "usage_60_120",
    "usage_120_180"
  )
]


# create a dataset containing only the derived intervals
usage_intervals <- sleep_data_intervals[c(
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

# check the dimensions of the interval dataset
dim(usage_intervals)

# inspect the interval variables
summary(usage_intervals)


# check for negative usage values
colSums(usage_intervals < 0)

# check for missing values
colSums(is.na(usage_intervals))

# calculate correlations between non-overlapping intervals
interval_correlations <- cor(usage_intervals)

# display the correlation matrix
round(interval_correlations, 3)



# BINARY TARGET CONSTRUCTION


# examine the frequency of each sleep quality rating
table(sleep_data_clean$sleep_quality)

# calculate the percentage of each rating
round(
  prop.table(table(sleep_data_clean$sleep_quality)) * 100,
  2
)

# create a binary sleep quality target
sleep_data_intervals$sleep_quality_binary <-
  ifelse(sleep_data_intervals$sleep_quality <= 3, 0, 1)

# examine the binary target distribution
table(sleep_data_intervals$sleep_quality_binary)

# calculate the percentage of each class
round(
  prop.table(table(sleep_data_intervals$sleep_quality_binary)) * 100,
  2
)

# check for missing values in the binary target
sum(is.na(sleep_data_intervals$sleep_quality_binary))

# check that only two classes exist
unique(sleep_data_intervals$sleep_quality_binary)

# check the number of observations
nrow(sleep_data_intervals)

# check the dimensions of the updated dataset
dim(sleep_data_intervals)

# compare original sleep quality ratings with binary classes
table(
  sleep_data_intervals$sleep_quality,
  sleep_data_intervals$sleep_quality_binary
)

# compare original sleep quality ratings with binary classes
table(
  sleep_data_intervals$sleep_quality,
  sleep_data_intervals$sleep_quality_binary
)

# display all variable names in the prepared dataset
names(sleep_data_intervals)

# FINAL DATASET PREPARATION

# select the candidate predictors, participant identifier
# and binary classification target
sleep_data_prepared <- sleep_data_intervals[c(
  "user_id",
  "weekday",
  "working_day",
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180",
  "sleep_quality_binary"
)]

# check the dimensions of the prepared dataset
dim(sleep_data_prepared)

# display the variable names
names(sleep_data_prepared)

# inspect the variable types
str(sleep_data_prepared)

# convert the binary target into a factor
sleep_data_prepared$sleep_quality_binary <-
  factor(sleep_data_prepared$sleep_quality_binary,
         levels = c(0, 1))

# check the target variable type
str(sleep_data_prepared$sleep_quality_binary)

# check the class distribution
table(sleep_data_prepared$sleep_quality_binary)


# check missing values in each variable
colSums(is.na(sleep_data_prepared))

# calculate the percentage of missing values
round(colMeans(is.na(sleep_data_prepared)) * 100, 2)

# count unique participants
length(unique(sleep_data_prepared$user_id))

# check the number of observations per participant
summary(table(sleep_data_prepared$user_id))

# check the final dataset dimensions
dim(sleep_data_prepared)

# check the final dataset structure
str(sleep_data_prepared)

# check missing values in each variable
colSums(is.na(sleep_data_prepared))

# check the binary target distribution
table(sleep_data_prepared$sleep_quality_binary)

# count unique participants
length(unique(sleep_data_prepared$user_id))

# calculate observations per participant
participant_counts <- table(sleep_data_prepared$user_id)

# summarise observations per participant
summary(as.numeric(participant_counts))
