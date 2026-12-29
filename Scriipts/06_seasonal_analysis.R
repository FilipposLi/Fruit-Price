# Calculate monthly prices
monthly_prices <- fruits_model %>%
  mutate(
    month = month(date, label = TRUE, abbr = FALSE),
    retail_price_4city = rowMeans(
      select(
        .,
        atlantaretail,
        chicagoretail,
        losangelesretail,
        newyorkretail
      ),
      na.rm = FALSE
    )
  ) %>%
  group_by(productname, month) %>%
  summarise(
    average_farmprice = mean(farmprice, na.rm = TRUE),
    average_retail_price = if (all(is.na(retail_price_4city))) {
      NA_real_
    } else {
      mean(retail_price_4city, na.rm = TRUE)
    },
    farm_observations = sum(!is.na(farmprice)),
    retail_observations = sum(!is.na(retail_price_4city)),
    .groups = "drop"
  )

monthly_prices

# Identify products with sufficient data
retail_coverage <- monthly_prices %>%
  group_by(productname) %>%
  summarise(
    total_retail_observations = sum(retail_observations),
    months_with_data = sum(retail_observations > 0),
    .groups = "drop"
  ) %>%
  arrange(desc(total_retail_observations))
# We see how many months have sufficient data by product
print(retail_coverage, n=22)

# Examine retail-price patterns
complete_seasonal_products <- retail_coverage %>%
  filter(months_with_data == 12) %>%
  pull(productname)
seasonal_complete <- monthly_prices %>%
  filter(productname %in% complete_seasonal_products)
seasonal_complete
# Examine seasonal price variation
seasonal_variation <- seasonal_complete %>%
  group_by(productname) %>%
  summarise(
    lowest_price = min(average_retail_price, na.rm = TRUE),
    lowest_month = as.character(
      month[which.min(average_retail_price)]
    ),
    highest_price = max(average_retail_price, na.rm = TRUE),
    highest_month = as.character(
      month[which.max(average_retail_price)]
    ),
    price_difference = highest_price - lowest_price,
    .groups = "drop"
  ) %>%
  arrange(desc(price_difference))
seasonal_variation

# Input a seasonal index
seasonal_index <- seasonal_complete %>%
  group_by(productname) %>%
  mutate(
    overall_average = mean(average_retail_price, na.rm = TRUE),
    seasonal_index = average_retail_price / overall_average
  ) %>%
  ungroup() %>%
  select(
    productname,
    month,
    average_retail_price,
    seasonal_index,
    retail_observations
  )
seasonal_index
# Identify strongest seasonal months
seasonal_index_summary <- seasonal_index %>%
  group_by(productname) %>%
  summarise(
    lowest_index = min(seasonal_index),
    lowest_month = as.character(
      month[which.min(seasonal_index)]
    ),
    highest_index = max(seasonal_index),
    highest_month = as.character(
      month[which.max(seasonal_index)]
    ),
    seasonal_range = highest_index - lowest_index,
    .groups = "drop"
  ) %>%
  arrange(desc(seasonal_range))
seasonal_index_summary
