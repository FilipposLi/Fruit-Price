# Load packages, perhaps installation is needed
library(tidyverse)
library(lubridate)
library(janitor)
library(skimr)
library(naniar)

# Import dataset
fruits <- read_csv("ProductPriceIndex.csv",  show_col_types = FALSE)
# Dataset dimensions
dim(fruits)
# Column names
colnames(fruits)
# Structure of dataset
str(fruits)
fruits <- fruits %>% clean_names()

# Number of unique dates
n_distinct(fruits$date)
# Number of unique products
n_distinct(fruits$productname)
# List all products
sort(unique(fruits$productname))
# Convert monetary variables into numeric
fruits <- fruits %>%
  mutate(
    across(
      c(
        farmprice,
        atlantaretail,
        chicagoretail,
        losangelesretail,
        newyorkretail
      ),
      ~ parse_number(.x)
    )
  )
# And convert percentage to numeric
fruits <- fruits %>%
  mutate(
    averagespread = parse_number(averagespread)
  )

# Missing values per variable
colSums(is.na(fruits))

###      ----------   Inspect date format   ----------     ###
# Calculate time differences between consecutive unique dates
dates <- fruits %>%
  distinct(date) %>%
  arrange(date)
dates <- dates %>%
  mutate(
    days_between = as.numeric(date - lag(date))
  )
# Frequency of intervals
table(dates$days_between)


# Check observation per product
product_counts <- fruits %>%
  count(productname, name = "observations") %>%
  arrange(desc(observations))

print(product_counts)

# Identify rows containing missing values
missing_rows <- fruits %>%
  filter(if_any(everything(), is.na))

print(missing_rows, n = Inf)

# Calculate average per product
product_coverage <- fruits %>%
  group_by(productname) %>%
  summarise(
    observations = n(),
    first_date = min(date),
    last_date = max(date),
    unique_dates = n_distinct(date),
    .groups = "drop"
  ) %>%
  arrange(first_date)
print(product_coverage, n = Inf)

# Identify missing weekly observations
weekly_completeness <- fruits %>%
  group_by(productname) %>%
  summarise(
    first_date = min(date),
    last_date = max(date),
    observed_dates = n_distinct(date),
    expected_dates = length(
      seq.Date(
        min(date),
        max(date),
        by = "week"
      )
    ),
    missing_dates = expected_dates - observed_dates,
    completeness = round(
      observed_dates / expected_dates * 100,
      2
    ),
    .groups = "drop"
  ) %>%
  arrange(completeness)
print(weekly_completeness, n = Inf)

# Identify missing weekly observations
weekly_completeness <- fruits %>%
  group_by(productname) %>%
  summarise(
    first_date = min(date),
    last_date = max(date),
    observed_dates = n_distinct(date),
    expected_dates = length(
      seq.Date(
        min(date),
        max(date),
        by = "week"
      )
    ),
    missing_dates = expected_dates - observed_dates,
    completeness = round(
      observed_dates / expected_dates * 100,
      2
    ),
    .groups = "drop"
  ) %>%
  arrange(completeness)
print(weekly_completeness, n = Inf)

# Check reporting intervals for each product
product_intervals <- fruits %>%
  arrange(productname, date) %>%
  group_by(productname) %>%
  mutate(days_between = as.numeric(date - lag(date))) %>%
  summarise(
    median_interval = median(days_between, na.rm = TRUE),
    mean_interval = mean(days_between, na.rm = TRUE),
    min_interval = min(days_between, na.rm = TRUE),
    max_interval = max(days_between, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(median_interval)
print(product_intervals, n = Inf)

# Seasonal availability
seasonal_coverage <- fruits %>%
  mutate(month = lubridate::month(date, label = TRUE)) %>%
  group_by(productname, month) %>%
  summarise(
    observations = n(),
    .groups = "drop"
  )
print(seasonal_coverage, n = Inf)

# Check for dublicates
duplicates <- fruits %>%
  count(productname, date) %>%
  filter(n > 1)
print(duplicates, n = Inf)

sum(duplicated(fruits))
duplicate_comparison <- fruits %>%
  group_by(productname, date) %>%
  filter(n() > 1) %>%
  summarise(
    records = n(),
    farmprice_values = n_distinct(farmprice),
    atlanta_values = n_distinct(atlantaretail),
    chicago_values = n_distinct(chicagoretail),
    losangeles_values = n_distinct(losangelesretail),
    newyork_values = n_distinct(newyorkretail),
    .groups = "drop"
  )
print(duplicate_comparison, n = Inf)


# Inspect 2 valus dublicates
conflicting_keys <- duplicate_comparison %>%
  filter(
    farmprice_values > 1 |
      atlanta_values > 1 |
      chicago_values > 1 |
      losangeles_values > 1 |
      newyork_values > 1
  ) %>%
  select(productname, date)
conflicting_records <- fruits %>%
  semi_join(conflicting_keys, by = c("productname", "date")) %>%
  arrange(productname, date)
print(conflicting_records, n = Inf)

# Count identical vs conficting identical of groups
duplicate_comparison %>%
  summarise(
    total_duplicate_groups = n(),
    identical_price_groups = sum(
      farmprice_values == 1 &
        atlanta_values == 1 &
        chicago_values == 1 &
        losangeles_values == 1 &
        newyork_values == 1
    ),
    conflicting_price_groups = sum(
      farmprice_values > 1 |
        atlanta_values > 1 |
        chicago_values > 1 |
        losangeles_values > 1 |
        newyork_values > 1
    )
  )
# Back up the original dataset
fruits_raw <- fruits
fruits_original <- fruits
# Remove exact duplicates only
fruits_clean <- fruits %>% distinct()


# Chicago data entries have lots of 0 for the first years
fruits_stage2 <- fruits_clean %>%
  mutate(
    chicagoretail = if_else(
      lubridate::year(date) %in% c(1999, 2000) &
        chicagoretail == 0,
      NA_real_,
      chicagoretail
    )
  )

# Identify unresolved duplicate keys
conflict_keys <- fruits_stage2 %>%
  count(productname, date) %>%
  filter(n > 1) %>%
  select(productname, date)

# Create an analytical dataset, convert 0 to NA
fruits_analysis <- fruits_stage2 %>%
  anti_join(conflict_keys, by = c("productname", "date")) %>%
  mutate(
    across(
      c(farmprice, atlantaretail, chicagoretail,
        losangelesretail, newyorkretail),
      ~ if_else(.x == 0, NA_real_, .x)
    )
  )

# Missing percentage overall
overall_missing <- fruits_analysis %>%
  summarise(
    across(
      c(farmprice, atlantaretail, chicagoretail,
        losangelesretail, newyorkretail),
      ~ round(mean(is.na(.x)) * 100, 2)
    )
  )

overall_missing
