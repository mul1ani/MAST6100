
 ########################################
 # EXPLORATORY DATA ANALYSIS (EDA)      #
 ########################################

# LOAD PREPARED DATASET

# load the completed data preparation script
source("data_prep.R")

# check the prepared dataset dimensions
dim(sleep_data_prepared)

# check the prepared dataset structure
str(sleep_data_prepared)


# STATISTICS

# select the ten candidate predictors
eda_predictors <- sleep_data_prepared[c(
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

# calculate descriptive statistics
summary(eda_predictors)


# DEFINE PASTEL COLOUR PALETTE

# set the pastel colours used throughout the visualisations
pastel_green <- "#B9DDB5"
pastel_violet <- "#C9B6E4"
pastel_pink <- "#F2B8C6"
pastel_blue <- "#B7D4F2"

# assign colours to the sleep quality categories
sleep_quality_colours <- c(
  "0" = pastel_pink,
  "1" = pastel_green
)


# DETECTING OUTLIERS

# select continuous predictor variables
continuous_predictors <- eda_predictors[c(
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

# calculate the interquartile range for each variable
predictor_iqr <- sapply(
  continuous_predictors,
  IQR
)

# calculate the upper outlier thresholds
upper_limits <- sapply(
  continuous_predictors,
  function(x) {
    unname(quantile(x, 0.75)) + 1.5 * IQR(x)
  }
)

# count observations above the upper thresholds
upper_outlier_counts <- sapply(
  names(continuous_predictors),
  function(variable) {
    sum(
      continuous_predictors[[variable]] >
        upper_limits[variable]
    )
  }
)

# combine results into a summary table
outlier_summary <- data.frame(
  Variable = names(continuous_predictors),
  IQR = as.numeric(predictor_iqr),
  Upper_Limit = as.numeric(upper_limits),
  Upper_Outliers = as.numeric(upper_outlier_counts)
)

# display the outlier summary
outlier_summary


# CHECK FOR EXTREME VALUES

# display the ten largest sleep latency values
head(
  sort(continuous_predictors$sleep_latency, decreasing = TRUE),
  10
)

# display the ten largest smartphone usage values
head(
  sort(continuous_predictors$usage_0_30, decreasing = TRUE),
  10
)

# display the ten largest sleep time values
head(
  sort(continuous_predictors$sleep_time, decreasing = TRUE),
  10
)


# SLEEP LATENCY IDENTIFICATION

# count observations recorded at 120 minutes
sum(continuous_predictors$sleep_latency == 120)

# calculate the percentage of observations recorded at 120 minutes
mean(continuous_predictors$sleep_latency == 120) * 100

# examine the frequency of the largest sleep latency values
sort(
  table(continuous_predictors$sleep_latency),
  decreasing = TRUE
)[1:10]


# ANALYSE SMARTPHONE USAGE

# count observations with 30 minutes of smartphone usage
sum(continuous_predictors$usage_0_30 == 30)

# calculate the percentage of observations with 30 minutes of usage
mean(continuous_predictors$usage_0_30 == 30) * 100

# examine the frequency of the largest usage values
sort(
  table(continuous_predictors$usage_0_30),
  decreasing = TRUE
)[1:10]

# display the ten largest usage values between 60 and 120 minutes
head(
  sort(continuous_predictors$usage_60_120, decreasing = TRUE),
  10
)

# count observations exceeding 60 minutes
sum(continuous_predictors$usage_60_120 > 60)

# calculate the percentage exceeding 60 minutes
mean(continuous_predictors$usage_60_120 > 60) * 100


# HANDLE REMAINING EXTREME VALUES

# display the ten largest Sleep_CSD6 values
head(
  sort(continuous_predictors$Sleep_CSD6, decreasing = TRUE),
  10
)

# display the ten largest Sleep_CSD2 values
head(
  sort(continuous_predictors$Sleep_CSD2, decreasing = TRUE),
  10
)

# display the ten largest usage values between 120 and 180 minutes
head(
  sort(continuous_predictors$usage_120_180, decreasing = TRUE),
  10
)


# LOAD VISUALISATION PACKAGES

# load ggplot2
library(ggplot2)

# load corrplot
library(corrplot)


# VISUALISING CONTINUOUS PREDICTORS

# create a histogram of sleep time
ggplot(sleep_data_prepared, aes(x = sleep_time)) +
  geom_histogram(
    bins = 30,
    fill = pastel_violet,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Sleep Time",
    x = "Sleep time (hours)",
    y = "Frequency"
  ) +
  theme_minimal()

# create a histogram of sleep latency
ggplot(sleep_data_prepared, aes(x = sleep_latency)) +
  geom_histogram(
    bins = 30,
    fill = pastel_pink,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Sleep Latency",
    x = "Sleep latency (minutes)",
    y = "Frequency"
  ) +
  theme_minimal()

# create a histogram of Sleep_CSD2
ggplot(sleep_data_prepared, aes(x = Sleep_CSD2)) +
  geom_histogram(
    bins = 30,
    fill = pastel_violet,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Sleep CSD2",
    x = "Sleep CSD2",
    y = "Frequency"
  ) +
  theme_minimal()

# create a histogram of Sleep_CSD6
ggplot(sleep_data_prepared, aes(x = Sleep_CSD6)) +
  geom_histogram(
    bins = 30,
    fill = pastel_blue,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Sleep CSD6",
    x = "Sleep CSD6",
    y = "Frequency"
  ) +
  theme_minimal()

# create a histogram of smartphone usage in the final 30 minutes
ggplot(sleep_data_prepared, aes(x = usage_0_30)) +
  geom_histogram(
    bins = 30,
    fill = pastel_blue,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Smartphone Usage (0–30 Minutes Before Bedtime)",
    x = "Smartphone usage (minutes)",
    y = "Frequency"
  ) +
  theme_minimal()

# create a histogram of smartphone usage 30–60 minutes before bedtime
ggplot(sleep_data_prepared, aes(x = usage_30_60)) +
  geom_histogram(
    bins = 30,
    fill = pastel_blue,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Smartphone Usage (30–60 Minutes Before Bedtime)",
    x = "Smartphone usage (minutes)",
    y = "Frequency"
  ) +
  theme_minimal()

# create a histogram of smartphone usage 60–120 minutes before bedtime
ggplot(sleep_data_prepared, aes(x = usage_60_120)) +
  geom_histogram(
    bins = 30,
    fill = pastel_blue,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Smartphone Usage (60–120 Minutes Before Bedtime)",
    x = "Smartphone usage (minutes)",
    y = "Frequency"
  ) +
  theme_minimal()

# create a histogram of smartphone usage 120–180 minutes before bedtime
ggplot(sleep_data_prepared, aes(x = usage_120_180)) +
  geom_histogram(
    bins = 30,
    fill = pastel_blue,
    colour = "white"
  ) +
  labs(
    title = "Distribution of Smartphone Usage (120–180 Minutes Before Bedtime)",
    x = "Smartphone usage (minutes)",
    y = "Frequency"
  ) +
  theme_minimal()


# VISUALISING CATEGORICAL PREDICTORS

# create a bar chart of weekday
ggplot(sleep_data_prepared, aes(x = factor(weekday))) +
  geom_bar(fill = pastel_violet, colour = "white") +
  labs(
    title = "Distribution of Weekday",
    x = "Weekday category",
    y = "Frequency"
  ) +
  theme_minimal()

# create a bar chart of working day
ggplot(sleep_data_prepared, aes(x = factor(working_day))) +
  geom_bar(fill = pastel_green, colour = "white") +
  labs(
    title = "Distribution of Working Day",
    x = "Working day category",
    y = "Frequency"
  ) +
  theme_minimal()


# EXPLORING PREDICTORS AGAINST TARGET

# compare sleep quality across working day categories
ggplot(
  sleep_data_prepared,
  aes(x = factor(working_day), fill = factor(sleep_quality_binary))
) +
  geom_bar(position = "fill", colour = "white") +
  scale_fill_manual(
    values = sleep_quality_colours,
    labels = c("0" = "Poorer sleep", "1" = "Better sleep")
  ) +
  labs(
    title = "Sleep Quality by Working Day",
    x = "Working day category",
    y = "Proportion",
    fill = "Sleep quality"
  ) +
  theme_minimal()

# compare sleep quality across weekday categories
ggplot(
  sleep_data_prepared,
  aes(x = factor(weekday), fill = factor(sleep_quality_binary))
) +
  geom_bar(position = "fill", colour = "white") +
  scale_fill_manual(
    values = sleep_quality_colours,
    labels = c("0" = "Poorer sleep", "1" = "Better sleep")
  ) +
  labs(
    title = "Sleep Quality by Weekday",
    x = "Weekday category",
    y = "Proportion",
    fill = "Sleep quality"
  ) +
  theme_minimal()


# compare sleep time across sleep quality groups
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = sleep_time,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Sleep Time by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Sleep time (hours)"
  ) +
  theme_minimal() +
  guides(fill = "none")

# compare sleep latency across sleep quality groups
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = sleep_latency,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Sleep Latency by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Sleep latency (minutes)"
  ) +
  theme_minimal() +
  guides(fill = "none")

# compare Sleep_CSD2 across sleep quality groups
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = Sleep_CSD2,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Sleep_CSD2 by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Sleep_CSD2"
  ) +
  theme_minimal() +
  guides(fill = "none")

# compare Sleep_CSD6 across sleep quality groups
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = Sleep_CSD6,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Sleep_CSD6 by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Sleep_CSD6"
  ) +
  theme_minimal() +
  guides(fill = "none")

# compare smartphone usage in the final 30 minutes before bedtime
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = usage_0_30,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Smartphone Usage (0–30 Minutes) by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Smartphone usage (minutes)"
  ) +
  theme_minimal() +
  guides(fill = "none")

# compare smartphone usage 30–60 minutes before bedtime
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = usage_30_60,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Smartphone Usage (30–60 Minutes) by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Smartphone usage (minutes)"
  ) +
  theme_minimal() +
  guides(fill = "none")

# compare smartphone usage 60–120 minutes before bedtime
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = usage_60_120,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Smartphone Usage (60–120 Minutes) by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Smartphone usage (minutes)"
  ) +
  theme_minimal() +
  guides(fill = "none")

# compare smartphone usage 120–180 minutes before bedtime
ggplot(
  sleep_data_prepared,
  aes(
    x = factor(sleep_quality_binary),
    y = usage_120_180,
    fill = factor(sleep_quality_binary)
  )
) +
  geom_boxplot() +
  scale_fill_manual(values = sleep_quality_colours) +
  labs(
    title = "Smartphone Usage (120–180 Minutes) by Sleep Quality",
    x = "Sleep quality (0 = poorer, 1 = better)",
    y = "Smartphone usage (minutes)"
  ) +
  theme_minimal() +
  guides(fill = "none")


# CALCULATING GROUP SUMMARIES

# calculate median values for each sleep quality group
aggregate(
  sleep_time ~ sleep_quality_binary,
  data = sleep_data_prepared,
  FUN = median
)

# calculate median sleep latency for each sleep quality group
aggregate(
  sleep_latency ~ sleep_quality_binary,
  data = sleep_data_prepared,
  FUN = median
)

# calculate median smartphone usage for each sleep quality group
aggregate(
  usage_0_30 ~ sleep_quality_binary,
  data = sleep_data_prepared,
  FUN = median
)

# calculate median smartphone usage across all remaining intervals
aggregate(
  cbind(
    usage_30_60,
    usage_60_120,
    usage_120_180
  ) ~ sleep_quality_binary,
  data = sleep_data_prepared,
  FUN = median
)


# CORRELATION ANALYSIS

# select continuous predictors for correlation analysis
correlation_data <- sleep_data_prepared[c(
  "sleep_time",
  "sleep_latency",
  "Sleep_CSD2",
  "Sleep_CSD6",
  "usage_0_30",
  "usage_30_60",
  "usage_60_120",
  "usage_120_180"
)]

# calculate pairwise Pearson correlations
correlation_matrix <- cor(
  correlation_data,
  method = "pearson"
)

# display the correlation matrix
round(correlation_matrix, 2)

# visualise the correlation matrix using pastel colours
corrplot(
  correlation_matrix,
  method = "color",
  type = "upper",
  col = colorRampPalette(c(
    pastel_blue,
    "white",
    pastel_pink
  ))(200),
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7
)


# SUMMARY OF EXPLORATORY DATA ANALYSIS

# the main findings from exploratory data analysis

# record the number of observations and predictors
dim(sleep_data_prepared)

# record the distribution of the target variable
table(sleep_data_prepared$sleep_quality_binary)

# calculate the percentage of each target class
prop.table(
  table(sleep_data_prepared$sleep_quality_binary)
) * 100

# calculate the majority class baseline accuracy
majority_class_accuracy <- max(
  prop.table(table(sleep_data_prepared$sleep_quality_binary))
) * 100

# display the majority class baseline accuracy
majority_class_accuracy

# identify the strongest absolute pairwise predictor correlation
correlation_values <- correlation_matrix[
  upper.tri(correlation_matrix)
]

# find the largest absolute correlation
max_correlation <- max(abs(correlation_values))

# display the strongest absolute correlation
max_correlation

# identify the predictor pair with the strongest absolute correlation
which(
  abs(correlation_matrix) == max_correlation,
  arr.ind = TRUE
)

# compare median predictor values across sleep quality groups
median_comparisons <- aggregate(
  sleep_data_prepared[c(
    "sleep_time",
    "sleep_latency",
    "Sleep_CSD2",
    "Sleep_CSD6",
    "usage_0_30",
    "usage_30_60",
    "usage_60_120",
    "usage_120_180"
  )],
  by = list(
    sleep_quality = sleep_data_prepared$sleep_quality_binary
  ),
  FUN = median
)

# display the median comparison table
median_comparisons

# better sleep quality was associated with longer median sleep time
# and shorter median sleep latency
# Sleep_CSD2 and Sleep_CSD6 had similar medians across both groups
# smartphone usage medians were similar across both sleep quality groups
