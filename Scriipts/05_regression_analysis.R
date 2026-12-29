library(tidyverse)

# Calculate average retail price across the four cities
# We will build 22 models
farm_retail_average <- fruits_model %>%
  mutate(
    average_retail_price = rowMeans(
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
  select(
    productname,
    date,
    farmprice,
    average_retail_price
  ) %>%
  filter(
    !is.na(farmprice),
    !is.na(average_retail_price)
  )

# Run regression for the 22 models
farm_retail_regression <- farm_retail_average %>%
  group_by(productname) %>%
  group_modify(~ {
    model <- lm(
      average_retail_price ~ farmprice,
      data = .x
    )
    
    tibble(
      observations = nrow(.x),
      intercept = coef(model)[1],
      slope = coef(model)[2],
      r_squared = summary(model)$r.squared,
      p_value = summary(model)$coefficients[2, 4]
    )
  }) %>%
  ungroup() %>%
  arrange(desc(r_squared))
print(farm_retail_regression, n=22)
