retail_long <- fruits_analysis %>%
  select(
    atlantaretail,
    chicagoretail,
    losangelesretail,
    newyorkretail
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "market",
    values_to = "price"
  )

ggplot(retail_long,
       aes(x = market, y = price)) +
  geom_boxplot() +
  labs(
    title = "Retail Price Distributions Across Markets",
    x = "Market",
    y = "Retail Price"
  ) +
  theme_minimal()


outlier_summary <- fruits_analysis %>%
  summarise(
    across(
      c(farmprice, atlantaretail, chicagoretail,
        losangelesretail, newyorkretail),
      
      list(
        Q1 = ~ quantile(.x, 0.25, na.rm = TRUE),
        Q3 = ~ quantile(.x, 0.75, na.rm = TRUE),
        IQR = ~ IQR(.x, na.rm = TRUE)
      )
    )
  )

outlier_summary
# Potentional outliers spotted
outlier_limits <- fruits_analysis %>%
  select(
    productname,
    farmprice,
    atlantaretail,
    chicagoretail,
    losangelesretail,
    newyorkretail
  ) %>%
  pivot_longer(
    cols = -productname,
    names_to = "market",
    values_to = "price"
  ) %>%
  group_by(productname, market) %>%
  summarise(
    Q1 = quantile(price, 0.25, na.rm = TRUE),
    Q3 = quantile(price, 0.75, na.rm = TRUE),
    IQR = IQR(price, na.rm = TRUE),
    lower_bound = Q1 - 1.5 * IQR,
    upper_bound = Q3 + 1.5 * IQR,
    .groups = "drop"
  )

# Identify New York outliers
newyork_outliers <- fruits_analysis %>%
  select(productname, date, newyorkretail) %>%
  left_join(
    outlier_limits %>%
      filter(market == "newyorkretail"),
    by = "productname"
  ) %>%
  filter(
    !is.na(newyorkretail),
    newyorkretail > upper_bound |
      newyorkretail < lower_bound
  ) %>%
  arrange(desc(newyorkretail))

print(newyork_outliers, n = Inf)

# Compare prices of biggest New York outlier with naerby
fruits_analysis %>%
  filter(
    productname == "Red Leaf Lettuce",
    date >= as.Date("2004-05-30"),
    date <= as.Date("2004-07-11")
  ) %>%
  select(
    date,
    farmprice,
    atlantaretail,
    chicagoretail,
    losangelesretail,
    newyorkretail
  ) %>%
  arrange(date)

# Flag outlier
fruits_analysis <- fruits_analysis %>%
  mutate(
    ny_outlier_flag = 
      productname == "Red Leaf Lettuce" &
      date == as.Date("2004-06-20")
  )

# Check other outliers
## First 15
newyork_outliers %>%
  filter(newyorkretail < 41.49) %>%
  arrange(desc(newyorkretail)) %>%
  select(productname, date, newyorkretail, upper_bound) %>%
  slice_head(n = 15)

# Most extreme
newyork_outliers %>%
  filter(newyorkretail > Q3 + 3 * IQR) %>%
  arrange(desc(newyorkretail)) %>%
  select(productname, date, newyorkretail, Q3, IQR) 

# Must compare
suspect_dates <- tibble(
  productname = c(
    "Broccoli Crowns",
    "Red Leaf Lettuce",
    "Red Leaf Lettuce",
    "Green Leaf Lettuce",
    "Carrots"
  ),
  event_date = as.Date(c(
    "2018-03-18",
    "2018-09-23",
    "2004-01-25",
    "2006-07-09",
    "2017-05-07"
  ))
)

suspect_comparison <- fruits_analysis %>%
  inner_join(suspect_dates, by = "productname") %>%
  filter(
    date >= event_date - 28,
    date <= event_date + 28
  ) %>%
  select(
    productname, event_date, date,
    farmprice, atlantaretail, chicagoretail,
    losangelesretail, newyorkretail
  ) %>%
  arrange(productname, event_date, date)

print(suspect_comparison, n = Inf)


# Record suspicious observations
suspicious_outliers <- tibble(
  productname = c(
    "Red Leaf Lettuce",
    "Broccoli Crowns",
    "Carrots",
    "Green Leaf Lettuce"
  ),
  date = as.Date(c(
    "2004-06-20",
    "2018-03-18",
    "2017-05-07",
    "2006-07-09"
  )),
  newyorkretail = c(41.49, 11.70, 2.17, 3.49),
  assessment = c(
    "Likely data error",
    "Likely data error",
    "Possible data error",
    "Requires further investigation"
  )
)
suspicious_outliers

# Outlier flagged
fruits_flagged <- fruits_analysis %>%
  left_join(
    suspicious_outliers %>%
      select(productname, date, assessment),
    by = c("productname", "date")
  ) %>%
  mutate(
    outlier_flag = case_when(
      !is.na(assessment) ~ assessment,
      TRUE ~ "Not flagged"
    )
  )

# Exclude them for modeling
fruits_model <- fruits_flagged %>%
  filter(outlier_flag == "Not flagged") %>%
  select(-assessment, -outlier_flag)

# After investigation
suspicious_farm_outliers <- tibble(
  productname = "Asparagus",
  date = as.Date("2012-07-02"),
  farmprice = 9,
  assessment = "Likely data error"
)
fruits_model <- fruits_model %>%
  anti_join(
    suspicious_farm_outliers,
    by = c("productname", "date")
  )

# Finally, we will use fruits_model for analysis