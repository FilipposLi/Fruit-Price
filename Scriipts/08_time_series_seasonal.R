# Identify, Descriptive first
low_coverage_products <- monthly_coverage_all %>%
  filter(coverage_percent < 70) %>%
  arrange(coverage_percent)
low_coverage_products

# Examine which calendar months have data
low_coverage_months <- monthly_prices %>%
  filter(productname %in% low_coverage_products$productname) %>%
  group_by(productname) %>%
  summarise(
    months_available = paste(
      month[retail_observations > 0],
      collapse = ", "
    ),
    number_of_months = sum(retail_observations > 0),
    .groups = "drop"
  )
low_coverage_months

# Descriptive monthly averages
low_coverage_seasonal <- monthly_prices %>%
  filter(productname %in% low_coverage_products$productname) %>%
  filter(retail_observations > 0) %>%
  arrange(productname, month)
print(low_coverage_seasonal, n=82)

# Reliable monthly averages
# Exclude months with fewer than 10 retail observations
reliable_monthly_prices <- low_coverage_seasonal %>%
  filter(retail_observations >= 10)

reliable_seasonal_summary <- reliable_monthly_prices %>%
  group_by(productname) %>%
  summarise(
    lowest_month = as.character(
      month[which.min(average_retail_price)]
    ),
    lowest_price = min(average_retail_price),
    highest_month = as.character(
      month[which.max(average_retail_price)]
    ),
    highest_price = max(average_retail_price),
    months_included = n(),
    .groups = "drop"
  )

reliable_seasonal_summary

# Observed price differences
reliable_seasonal_summary <- reliable_seasonal_summary %>%
  mutate(
    price_difference = highest_price - lowest_price,
    percentage_difference =
      (price_difference / lowest_price) * 100
  ) %>%
  arrange(desc(percentage_difference))
print(reliable_seasonal_summary, n=12)


# Seasonal regression
low_coverage_data <- fruits_model %>%
  filter(productname %in% low_coverage_products$productname) %>%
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
    ),
    month = factor(
      lubridate::month(date),
      levels = 1:12,
      labels = month.abb
    ),
    year = factor(lubridate::year(date))
  ) %>%
  filter(!is.na(average_retail_price))
# Check sample sizes
low_coverage_data %>%
  group_by(productname) %>%
  summarise(
    observations = n(),
    months_observed = n_distinct(month),
    years_observed = n_distinct(year),
    .groups = "drop"
  )
# Fit seasonal regression
seasonal_models <- low_coverage_data %>%
  group_by(productname) %>%
  group_split() %>%
  setNames(unique(low_coverage_data$productname)) %>%
  lapply(function(data) {
    lm(
      average_retail_price ~ month + year,
      data = data
    )
  })
# Extract model results
seasonal_model_results <- lapply(
  seasonal_models,
  function(model) {
    summary(model)$fstatistic
  }
)

seasonal_model_summary <- data.frame(
  productname = names(seasonal_models),
  observations = sapply(seasonal_models, nobs),
  r_squared = sapply(
    seasonal_models,
    function(model) summary(model)$r.squared
  ),
  adjusted_r_squared = sapply(
    seasonal_models,
    function(model) summary(model)$adj.r.squared
  ),
  model_p_value = sapply(
    seasonal_models,
    function(model) {
      f <- summary(model)$fstatistic
      pf(f[1], f[2], f[3], lower.tail = FALSE)
    }
  )
)

seasonal_model_summary
# Correct products labels, potentional problm with unique()
seasonal_models <- low_coverage_data %>%
  group_by(productname) %>%
  group_nest() %>%
  {
    setNames(
      lapply(.$data, function(data) {
        lm(
          average_retail_price ~ month + year,
          data = data
        )
      }),
      .$productname
    )
  }
seasonal_model_summary <- data.frame(
  productname = names(seasonal_models),
  
  observations = sapply(
    seasonal_models, nobs
  ),
  
  r_squared = sapply(
    seasonal_models,
    function(model) summary(model)$r.squared
  ),
  
  adjusted_r_squared = sapply(
    seasonal_models,
    function(model) summary(model)$adj.r.squared
  ),
  
  model_p_value = sapply(
    seasonal_models,
    function(model) {
      f <- summary(model)$fstatistic
      pf(f[1], f[2], f[3], lower.tail = FALSE)
    }
  )
)
seasonal_model_summary

# Test the monthly effect for each product
# Create reduced models containing year effects only
reduced_models <- split(
  low_coverage_data,
  low_coverage_data$productname
) |>
  lapply(function(data) {
    lm(average_retail_price ~ year, data = data)
  })

# Compare reduced and full models
seasonal_tests <- lapply(names(seasonal_models), function(product) {
  
  comparison <- anova(
    reduced_models[[product]],
    seasonal_models[[product]]
  )
  
  data.frame(
    productname = product,
    observations = nobs(seasonal_models[[product]]),
    F_statistic = comparison$F[2],
    month_p_value = comparison$`Pr(>F)`[2]
  )
})

# Combine results
seasonal_test_summary <- do.call(rbind, seasonal_tests)

# Display results
seasonal_test_summary

# erase "#" if not installed install.packages("emmeans")
library(emmeans)
# Calculate estimated monthly prices
seasonal_emmeans <- lapply(names(seasonal_models), function(product) {
  
  emmeans(
    seasonal_models[[product]],
    ~ month
  ) |>
    as.data.frame() |>
    mutate(productname = product)
  
})
seasonal_emmeans <- bind_rows(seasonal_emmeans)
seasonal_emmeans
