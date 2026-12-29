library(forecast)
library(purrr)
# ARIMA for 22 products
monthly_all <- fruits_model %>%
  mutate(
    year = lubridate::year(date),
    month_number = lubridate::month(date),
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
  group_by(productname, year, month_number) %>%
  summarise(
    average_retail_price = if (all(is.na(average_retail_price))) {
      NA_real_
    } else {
      mean(average_retail_price, na.rm = TRUE)
    },
    observations = sum(!is.na(average_retail_price)),
    .groups = "drop"
  )

# Complete monthlycalendar
monthly_regular_all <- monthly_all %>%
  group_by(productname) %>%
  complete(
    year = full_seq(year, 1),
    month_number = 1:12
  ) %>%
  arrange(productname, year, month_number) %>%
  ungroup()
# Check coverage
monthly_coverage_all <- monthly_regular_all %>%
  group_by(productname) %>%
  summarise(
    total_months = n(),
    observed_months = sum(!is.na(average_retail_price)),
    missing_months = sum(is.na(average_retail_price)),
    coverage_percent = round(
      observed_months / total_months * 100, 1
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(coverage_percent))
print(monthly_coverage_all, n=22)


### ARIMA analysis only if monthly coverage > 70% (arbitrary limit). 12 products
arima_products <- monthly_coverage_all %>%
  filter(coverage_percent >= 70) %>%
  pull(productname)
# Create monthly time series objects
monthly_ts_arima <- monthly_regular_all %>%
  filter(productname %in% arima_products) %>%
  arrange(productname, year, month_number) %>%
  group_by(productname) %>%
  group_split()

names(monthly_ts_arima) <- monthly_regular_all %>%
  filter(productname %in% arima_products) %>%
  distinct(productname) %>%
  pull(productname)

monthly_ts_arima <- lapply(monthly_ts_arima, function(df) {
  ts(
    df$average_retail_price,
    start = c(min(df$year), 1),
    frequency = 12
  )
})

# Fit ARIMA 
system.time({
  arima_models <- lapply(monthly_ts_arima, function(x) {
    
    auto.arima(
      x,
      seasonal = FALSE,
      stepwise = TRUE,
      approximation = TRUE
    )
  })
})
names(arima_models) <- names(monthly_ts_arima)
# Display models
for (product in names(arima_models)) {
  cat("\n\nProduct:", product, "\n")
  print(arima_models[[product]])
}

# Diagnostics
arima_diagnostics <- map_dfr(
  names(arima_models),
  function(product) {
    
    model <- arima_models[[product]]
    
    residual_values <- na.omit(
      as.numeric(residuals(model))
    )
    
    lb <- Box.test(
      residual_values,
      lag = 24,
      type = "Ljung-Box",
      fitdf = length(coef(model))
    )
    
    tibble(
      productname = product,
      AIC = as.numeric(AIC(model)),
      residual_mean = mean(residual_values),
      residual_sd = sd(residual_values),
      ljung_box_p_value = lb$p.value
    )
  }
)
arima_diagnostics
