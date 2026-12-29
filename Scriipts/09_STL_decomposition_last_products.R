# Prepare monthly data
stl_products <- c(
  "Celery",
  "Red Leaf Lettuce",
  "Strawberries"
)

stl_monthly <- fruits_model %>%
  filter(productname %in% stl_products) %>%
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
    year = lubridate::year(date),
    month = lubridate::month(date)
  ) %>%
  filter(!is.na(average_retail_price)) %>%
  group_by(productname, year, month) %>%
  summarise(
    monthly_price = mean(average_retail_price),
    observations = n(),
    .groups = "drop"
  ) %>%
  arrange(productname, year, month)

# Check coverage
stl_coverage <- stl_monthly %>%
  group_by(productname) %>%
  summarise(
    observed_months = n(),
    first_year = min(year),
    last_year = max(year),
    missing_months =
      12 * (max(year) - min(year) + 1) - n(),
    .groups = "drop"
  )
stl_coverage
# STL requires full data set so we forecast missing values
# Complete missing months and perform STL decomposition
stl_data <- stl_monthly %>%
  group_by(productname) %>%
  tidyr::complete(
    year = min(year):max(year),
    month = 1:12
  ) %>%
  arrange(year, month) %>%
  ungroup()

stl_models <- split(
  stl_data,
  stl_data$productname
) %>%
  lapply(function(data) {
    
    start_year <- min(data$year)
    
    ts_data <- ts(
      data$monthly_price,
      start = c(start_year, 1),
      frequency = 12
    )
    
    ts_filled <- forecast::na.interp(ts_data)
    
    stl(
      ts_filled,
      s.window = "periodic",
      robust = TRUE
    )
  })

# Extract seasonal effects
stl_seasonal_results <- bind_rows(
  lapply(names(stl_models), function(product) {
    
    data.frame(
      productname = product,
      month = month.abb,
      seasonal_effect = as.numeric(
        stl_models[[product]]$time.series[, "seasonal"][1:12]
      )
    )
    
  })
)
stl_seasonal_results %>%
  arrange(productname, seasonal_effect)

# Extract trend statistics
stl_trend_results <- bind_rows(
  lapply(names(stl_models), function(product) {
    
    trend <- as.numeric(
      stl_models[[product]]$time.series[, "trend"]
    )
    
    data.frame(
      productname = product,
      minimum_trend = min(trend, na.rm = TRUE),
      maximum_trend = max(trend, na.rm = TRUE),
      mean_trend = mean(trend, na.rm = TRUE),
      sd_trend = sd(trend, na.rm = TRUE)
    )
    
  })
)
stl_trend_results


# Compute fitted prices. Fitted price = Trend + Seasonal component
stl_fitted_data <- bind_rows(
  lapply(names(stl_models), function(product) {
    
    model <- stl_models[[product]]
    
    original_data <- stl_data %>%
      filter(productname == product) %>%
      arrange(year, month)
    
    data.frame(
      productname = product,
      date = seq(
        from = as.Date(paste0(min(original_data$year), "-01-01")),
        by = "month",
        length.out = nrow(original_data)
      ),
      actual = original_data$monthly_price,
      trend = as.numeric(model$time.series[, "trend"]),
      seasonal = as.numeric(model$time.series[, "seasonal"]),
      remainder = as.numeric(model$time.series[, "remainder"])
    ) %>%
      mutate(fitted = trend + seasonal)
    
  })
)

# Calculate accurancy measures
stl_accuracy <- stl_fitted_data %>%
  filter(!is.na(actual), !is.na(fitted)) %>%
  group_by(productname) %>%
  summarise(
    RMSE = sqrt(mean((actual - fitted)^2)),
    MAE = mean(abs(actual - fitted)),
    MAPE = mean(abs((actual - fitted) / actual)) * 100,
    .groups = "drop"
  )
stl_accuracy
