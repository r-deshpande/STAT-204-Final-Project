
#Import libraries
library(dplyr)
library(ggplot2)
library(lubridate)

# Analysis configuration 
start_date <- as.Date("2021-01-01")
end_date <- as.Date("2025-12-31")
ref_time_block <- "Evening"
ref_weekend <- "Weekend"
ref_season <- "Winter"
ref_year <- "2021"
random_seed <- 204
explore_proportion <- 0.80

# Load the dataset
data_path <- "data/raw/Crash_Locations_Last_Five_Years.csv"

# Verify the dataset exists at the relative path
if (!file.exists(data_path)) {
  stop("Data file not found. Check the working directory.")
}
df <- read.csv(data_path)
dim(df)


# Descriptive, and temporal analysis of crash frequency
# objective: Investigate whether recorded crash frequency varies across time of day, weekday/weekends, season, and time of year
# First we construct the variables needed for EDA

# add in the columns needed to group categories in future
df3 <- df %>%
  mutate(
    Date = as.Date(substr(CRASHDATETIME, 1, 10), format = "%Y/%m/%d"),
    KSI_binary = as.integer(KSIINJURIES >= 1),
    weekend = ifelse(DAYOFWEEKNAME %in% c("Saturday", "Sunday"), "Weekend", "Weekday"),
    time_block = cut(HOUR, breaks = c(-1, 5, 9, 14, 18, 23), labels = c("Overnight", "Morning", "Midday", "Evening", "Night")),
    season = case_when(
      MONTHNAME %in% month.name[c(12, 1, 2)] ~ "Winter",
      MONTHNAME %in% month.name[3:5] ~ "Spring",
      MONTHNAME %in% month.name[6:8] ~ "Summer",
      MONTHNAME %in% month.name[9:11] ~ "Fall"))
# Note, overnight crashes span from midnight to a minute before 6 am, morning is from 6am to a minute before 10, 
# midday is from 10 am to a minute before 3pm, evening is from 3pm to a minute before 7pm, and evening is from 7pm to a minute before midnight
# we shave off a minute at each interval to avoid overlap of future grouping
# Also note, that we are using the local time in San Jose not the UTC which adds 8 hours
# Also note, that as we are not adjusting for daylight savings at any time. It is not assumed, but it is a considered 
# understanding that most likeley people are using adjusted clocks and it would be bold to adjust our analysis, or not adjust our analysis. Overall it is 
# a exectutive decision we have made. 
# Also note that these time blocks are made for general ease of separation, and may yeild different results 
# if one were to change them. We chose this as one typically says "good afternoon around 2" and tends to say good evening "around 4 -5"

# Verify the variables have no missing values
stopifnot(
  !anyNA(df3$Date),
  !anyNA(df3$KSI_binary),
  !anyNA(df3$weekend),
  !anyNA(df3$time_block),
  !anyNA(df3$season),
  nrow(df3) == nrow(df))

# Initial EDA
# Analysis of patterns to help us determine where variability lies, such that we can test then test the statistical significance of such predictors
# with our prior domain knowledge

# Examine the crash frequency by hour, and KSI proportions by hour
hour_sum <- df3 %>%
  group_by(HOUR) %>%
  summarise(crashes = n(), 
  KSI_crashes = sum(KSI_binary),
  KSI_pct = mean(KSI_binary) * 100)
hour_sum
ggplot(data = hour_sum, aes(x = HOUR, y = crashes)) + geom_col(fill = "steelblue") +
  labs(
    title = "Crash Frequency by hour of the day",
    x = "Hour of day",
    y = "Number of Crashes"
  ) + theme(axis.text.x = element_text(angle = 0, hjust = 1)) + theme(
    axis.text.x = element_text(size = 12, angle = 0, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16)
  )
# Crash counts appear to rise throughout the day, reaching a zenith in the evening / night and then tapering off towards the very end of the day
# while still maintaining a fairly high crash count

#Examine the crash frequency by week
week_sum <- df3 %>%
  mutate(DAYOFWEEKNAME = factor(DAYOFWEEKNAME, levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"))) %>%
  group_by(DAYOFWEEKNAME) %>%
  summarise(crashes = n(), 
    KSI_crashes = sum(KSI_binary),
  KSI_pct = mean(KSI_binary) * 100)
week_sum
ggplot(data = week_sum, aes(x = DAYOFWEEKNAME, y = crashes)) +  geom_col(fill = "steelblue") +
  labs(
    title = "Crash Frequency by Day of Week",
    x = "Day of Week",
    y = "Number of Crashes"
  ) + theme(axis.text.x = element_text(angle = 0, hjust = 1)) + theme(
    axis.text.x = element_text(size = 12, angle = 0, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16)
  )
# Crash counts vary slightly across weekdays, with friday and saturday appearing to have somewhat higher observed totals

# Examine the crash frequency by month
month_sum <- df3 %>%
  mutate(MONTHNAME = factor(MONTHNAME, levels = month.name)) %>%
  group_by(MONTHNAME) %>%
  summarise(
    crashes = n(), 
    KSI_crashes = sum(KSI_binary),
  KSI_pct = mean(KSI_binary) * 100
  )
month_sum
ggplot(data = month_sum, aes(x = MONTHNAME, y = crashes)) + geom_col(fill = "steelblue") +
  labs(
    title = "Crash Frequency by Month",
    x = "Month of Year",
    y = "Number of Crashes"
  ) + theme(axis.text.x = element_text(angle = 0, hjust = 1)) + theme(
    axis.text.x = element_text(size = 12, angle = 0, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16)
  )
# Monthly crash counts show visible variation throughout the year, though note these are only descriptive totals

# Examine the crash frequency per year
year_sum <- df3 %>%
  group_by(YEAR) %>%
  summarise(
    crashes = n(), 
    KSI_crashes = sum(KSI_binary),
  KSI_pct = mean(KSI_binary) * 100
  )
year_sum
ggplot(data = year_sum, aes(x = YEAR, y = crashes)) + geom_col(fill = "steelblue") +
  labs(
    title = "Crash Frequency by Year",
    x = "Year of Data",
    y = "Number of Crashes"
  ) + theme(axis.text.x = element_text(angle = 0, hjust = 1)) + theme(
    axis.text.x = element_text(size = 12, angle = 0, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16)
  )
# It would appear that 2024, and 2022 contained the greatest number of crashes total.
# though no particular trend is assumed from these observations

# Examine crash frequency across seasons
season_sum <- df3 %>%
  mutate(season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall"))) %>%
  group_by(season) %>%
  summarise(
    crashes = n(),
    KSI_crashes = sum(KSI_binary),
    KSI_pct = mean(KSI_binary) * 100
  )
season_sum
ggplot(data = season_sum, aes(x = season, y = crashes)) + geom_col(fill = "steelblue") +
  labs(
    title = "Crash Frequency by Season",
    x = "Season",
    y = "Number of Crashes"
  ) + theme(axis.text.x = element_text(angle = 0, hjust = 1)) + theme(
    axis.text.x = element_text(size = 12, angle = 0, hjust = 1),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 16)
  )
# Season crash counts display some varition, with summer having some relatively high totals


# Create a Crash frequency table that contains the following
# The original dataset contains an observation per crash. 
# To best attempt at modeling the frequency using our desired regression method, we will aggregate the observations 
# into counts for each date and their subsequent time blockks
# each row in freq_df represents a date/timeblock combo
# with the response variable being the number of recorded crashes
# all possible date time block combinations are included, even if no crashes occurred. this prevents zero crash periods from being excluded 

# Count crashes by date and time block
freq_df <- df3 %>% count(Date, time_block, name = "crashes")
freq_df

# Create a column so to speak of all the days from new years day 2021 - new years eve of 2025
all_days <- seq(as.Date(start_date), as.Date(end_date), by = "day")
all_days

# Since we will need to record the nunber of crashes in every single one of the time blocks specified, for every date, we will create a set of rows for each day specifying each time block so we can 
# assign counts
all_periods <- expand.grid(Date = all_days, time_block = levels(df3$time_block))

# Now we will merge the days and periods, this way each day will have the ability to count the number of crashes for each time block, regardless if there are crashes or not
freq_df <- merge(all_periods,freq_df, by = c("Date", "time_block"), all.x = TRUE)

# handle na's, replace the missing crash counts from the merge with 0
freq_df$crashes[is.na(freq_df$crashes)] <- 0

# Add in remaining explanatory variables
freq_df <- freq_df %>%
  mutate(
    YEAR = factor(year(Date)),
    weekend = ifelse( weekdays(Date) %in% c("Saturday", "Sunday"), "Weekend", "Weekday"),
    season = case_when(
      month(Date) %in% c(12, 1, 2) ~ "Winter",
      month(Date) %in% 3:5 ~ "Spring",
      month(Date) %in% 6:8 ~ "Summer",
      month(Date) %in% 9:11 ~ "Fall"),
    hours = case_when(
      time_block == "Overnight" ~ 6,
      time_block == "Morning" ~ 4,
      time_block == "Midday" ~ 5,
      time_block == "Evening" ~ 4,
      time_block == "Night" ~ 5))
 # Record the duration of each time block, these durations will be included as an offset in the regressions allowing 
  # comparisons of expected crash rates per hour rather than raw counts across blocks that are not uniform in length

# make sure the sum of hours across all the time blocks for all recorded days = 24 hours
daily_hours <- freq_df %>%
  group_by(Date) %>%
  summarise(total_hours = sum(hours))
# Test
stopifnot(all(daily_hours$total_hours == 24))

# Set reference categories
freq_df <- freq_df %>% mutate(
    time_block = relevel(factor(time_block), ref = ref_time_block), # need make the reference groups objects so we can reproduce them
    weekend = relevel(factor(weekend), ref = ref_weekend),
    season = relevel(factor(season), ref = ref_season),
  YEAR = relevel(factor(YEAR), ref = ref_year))
freq_df

# Verify that all combinations of time blocks and dates were included, no duplicates, etc
stopifnot(
  nrow(freq_df) == length(all_days) * nlevels(df3$time_block),
  sum(freq_df$crashes) == nrow(df3),
  !anyDuplicated(freq_df[c("Date", "time_block")]),
  !anyNA(freq_df),
  all(freq_df$hours > 0)
)
# Examine the number of periods with zero crashes
sum(freq_df$crashes == 0)


# Create an explore holdout split
# Do a random partition of the unique dates into two groups 80:20, sampling by date will make sure that all five time blocks from
# the same day remain in a dataset
# Set seed for reproducibility
set.seed(random_seed)

# Identify all unique dates
all_dates <- unique(freq_df$Date)

# Randomly select 80% of dates for exploration
explore_dates <- sample(all_dates, size = floor(explore_proportion * length(all_dates)))

# Create exploration and hold-out datasets
explore <- freq_df %>% filter(Date %in% explore_dates)
holdout <- freq_df %>% filter(!Date %in% explore_dates)
nrow(explore)
nrow(holdout)
length(unique(explore$Date))
length(unique(holdout$Date))

# Verify no dates overlap in explore and holdout datasets
stopifnot(
  length(intersect(explore$Date, holdout$Date)) == 0,
  nrow(explore) + nrow(holdout) == nrow(freq_df))


# Run the evaluations based on the original dataset
# Time Block
model_time_train_0 <- glm(crashes ~ time_block + offset(log(hours)), data = freq_df, family = poisson())
# Add weekend 
model_time_weekend_0 <- update(model_time_train_0, . ~ . + weekend)
# Add season
model_time_season_0 <- update(model_time_train_0, . ~ . + season)
# Add year 
model_time_year_0 <- update(model_time_train_0, . ~ . + YEAR)
# Compare models
AIC(model_time_train_0, model_time_weekend_0, model_time_season_0, model_time_year_0)
BIC(model_time_train_0, model_time_weekend_0, model_time_season_0, model_time_year_0)
# The results are very close, though it would appear that YEAR and Weekend produce the lowest AIC / BIC values


# Run the evaluations on the explore data
# Time Block
model_time_train <- glm(crashes ~ time_block + offset(log(hours)), data = explore, family = poisson())
# Add weekend to the time model
model_time_weekend <- update(model_time_train, . ~ . + weekend)
# Add season to the time model
model_time_season <- update(model_time_train, . ~ . + season)
# Add year to the time model
model_time_year <- update(model_time_train, . ~ . + YEAR)
# Compare models
AIC(model_time_train, model_time_weekend, model_time_season, model_time_year)
BIC(model_time_train, model_time_weekend, model_time_season, model_time_year)
# Again, super close results but still YEAR and weekend indicate the most improvement in model fit


# Run the evaluations on the holdout
# Time block
model_time_train_2 <- glm(crashes ~ time_block + offset(log(hours)), data = holdout, family = poisson())

# Add weekend to the time model
model_time_weekend_2 <- update(model_time_train_2, . ~ . + weekend)

# Add season to the time model
model_time_season_2 <- update(model_time_train_2, . ~ . + season)

# Add year to the time model
model_time_year_2 <- update(model_time_train_2, . ~ . + YEAR)

# Compare model selection criteria
AIC(model_time_train_2, model_time_weekend_2, model_time_season_2, model_time_year_2)
BIC(model_time_train_2, model_time_weekend_2, model_time_season_2, model_time_year_2)
# These final results still indicate that Weekend and YEAR are the most solid additions to the model


# Final regression using the full dataset
model_full <- glm(crashes ~ time_block + weekend + YEAR + offset(log(hours)), data = freq_df, family = poisson())
summary(model_full)

# Interpret coefficients as crash rate ratios
round(exp(coef(model_full)), 3)
# Interesting and understandable finding
# For overnight, the expected hourly crash rate is about 65% lower than during evening hours holding weekend and year status constant, 
# On weekdays, the expected hourly crash rate is about 7.6% lower than on weekends, not sure what to have expected which makes this more interesting
# both of the above findings are statistically significant at the 0.05 level
# The significance for factors of year directly follow the earlier graph showing a trade off in updown at a consistent pace, worth noting

# Evaluate each predictor's contribution
drop1(model_full, test = "Chisq")


# Diagnostic plots
plot(model_full)

#Out of sample predictability
# Fit the final regression specification on the explore dataset
model_explore <- glm(crashes ~ time_block + weekend + YEAR + offset(log(hours)), data = explore,family = poisson())

# Predict crash counts in the holdout dataset
holdout$predicted_crashes <- predict(model_explore, newdata = holdout, type = "response")

# Compare mean predicted and observed crash counts
mean(holdout$predicted_crashes)
mean(holdout$crashes)
# Over prediction of a little under one percent, fairly solid predictive accurracy

# Compare total predicted and observed crash counts
sum(holdout$predicted_crashes)
sum(holdout$crashes)

# Record computational environment
sessionInfo()










