library(tidyverse)

price_summary <- fruits_analysis %>%
  summarise(
    across(
      c(farmprice, atlantaretail, chicagoretail,
        losangelesretail, newyorkretail),
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        median = ~ median(.x, na.rm = TRUE),
        sd = ~ sd(.x, na.rm = TRUE),
        min = ~ min(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE)
      )
    )
  )

print(price_summary, width = Inf)

# Descriptive Statistics by product
product_summary <- fruits_analysis %>%
  group_by(productname) %>%
  summarise(
    observations = n(),
    
    across(
      c(farmprice, atlantaretail, chicagoretail,
        losangelesretail, newyorkretail),
      
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        median = ~ median(.x, na.rm = TRUE),
        sd = ~ sd(.x, na.rm = TRUE)
      )
    ),
    
    .groups = "drop"
  )
print(product_summary, n = Inf, width = Inf)

# Ranking analysis
top_retail_prices <- product_summary %>%
  select(
    productname,
    atlantaretail_mean,
    chicagoretail_mean,
    losangelesretail_mean,
    newyorkretail_mean
  ) %>%
  pivot_longer(
    cols = -productname,
    names_to = "market",
    values_to = "mean_price"
  ) %>%
  group_by(market) %>%
  arrange(desc(mean_price), .by_group = TRUE) %>%
  slice_head(n = 5) %>%
  ungroup()

print(top_retail_prices, n = Inf)

# Visualize average prices
retail_comparison <- product_summary %>%
  select(
    productname,
    atlantaretail_mean,
    chicagoretail_mean,
    losangelesretail_mean,
    newyorkretail_mean
  ) %>%
  pivot_longer(
    cols = -productname,
    names_to = "market",
    values_to = "mean_price"
  ) %>%
  mutate(
    market = recode(
      market,
      atlantaretail_mean = "Atlanta",
      chicagoretail_mean = "Chicago",
      losangelesretail_mean = "Los Angeles",
      newyorkretail_mean = "New York"
    )
  )

ggplot(retail_comparison,
       aes(x = reorder(productname, mean_price),
           y = mean_price,
           fill = market)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Average Retail Prices by Product and Market",
    x = "Product",
    y = "Average Retail Price",
    fill = "Market"
  ) +
  theme_minimal()
