# Data preperation
yearly_prices <- fruits_model %>%
  mutate(year = year(date)) %>%
  group_by(year) %>%
  summarise(
    across(
      c(
        farmprice,
        atlantaretail,
        chicagoretail,
        losangelesretail,
        newyorkretail
      ),
      ~ mean(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )
print(yearly_prices, n = 21)

# Analyse individual product price trends
product_yearly_prices <- fruits_model %>%
  mutate(year = year(date)) %>%
  group_by(productname, year) %>%
  summarise(
    across(
      c(
        farmprice,
        atlantaretail,
        chicagoretail,
        losangelesretail,
        newyorkretail
      ),
      ~ if (all(is.na(.x))) NA_real_ else mean(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )
# Long format
product_yearly_long <- product_yearly_prices %>%
  pivot_longer(
    cols = c(
      farmprice,
      atlantaretail,
      chicagoretail,
      losangelesretail,
      newyorkretail
    ),
    names_to = "market",
    values_to = "average_price"
  )


# Farm price trend by product, will use later
product_yearly_prices <- fruits_model %>%
  mutate(year = year(date)) %>%
  group_by(productname, year) %>%
  summarise(
    average_farmprice = mean(farmprice, na.rm = TRUE),
    .groups = "drop"
  )

# Price Change by product
farm_price_changes <- product_yearly_prices %>%
  group_by(productname) %>%
  arrange(year, .by_group = TRUE) %>%
  summarise(
    first_year = first(year),
    last_year = last(year),
    first_price = first(average_farmprice),
    last_price = last(average_farmprice),
    absolute_change = last_price - first_price,
    percentage_change = 
      ((last_price - first_price) / first_price) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(percentage_change))
print(farm_price_changes, n = 22)

# Retail price trends by city
retail_yearly_prices <- fruits_model %>%
  mutate(year = year(date)) %>%
  group_by(productname, year) %>%
  summarise(
    across(
      c(
        atlantaretail,
        chicagoretail,
        losangelesretail,
        newyorkretail
      ),
      ~ mean(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )
# Calculate percentage change
retail_price_changes <- retail_yearly_prices %>%
  pivot_longer(
    cols = -c(productname, year),
    names_to = "city",
    values_to = "average_price"
  ) %>%
  filter(!is.na(average_price)) %>%
  group_by(productname, city) %>%
  arrange(year, .by_group = TRUE) %>%
  summarise(
    first_year = first(year),
    last_year = last(year),
    first_price = first(average_price),
    last_price = last(average_price),
    percentage_change =
      ((last_price - first_price) / first_price) * 100,
    .groups = "drop"
  )


### Correlation ###
farm_retail_data <- fruits_model %>%
  select(
    productname,
    date,
    farmprice,
    atlantaretail,
    chicagoretail,
    losangelesretail,
    newyorkretail
  ) %>%
  pivot_longer(
    cols = c(
      atlantaretail,
      chicagoretail,
      losangelesretail,
      newyorkretail
    ),
    names_to = "city",
    values_to = "retail_price"
  ) %>%
  filter(
    !is.na(farmprice),
    !is.na(retail_price)
  )
farm_retail_correlations <- farm_retail_data %>%
  group_by(productname, city) %>%
  summarise(
    correlation = cor(farmprice, retail_price),
    observations = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(correlation))

print(farm_retail_correlations, n = 88)
