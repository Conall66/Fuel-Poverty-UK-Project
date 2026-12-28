fp <- data.frame(
  Year = c(2019, 2020, 2019, 2020),
  Area_Code = c("E1", "E1", "E2", "E2"),
  households = c(1000, 1010, 500, 505),
  fuel_poor = c(100, 90, 60, 55),
  proportion = c(10, 8.9, 12, 10.9)
)
wmi <- data.frame(Year = c(2019, 2020), Area_Code = c("E1", "E1"), wmi = c(15, NA))

noisy_series <- data.frame(Year = 2012:2021, value = c(20, 19, 19.5, 17, 17.8, 16, 15.1, 15.9, 13, 13.4))

test_that("region_series for fuel-poor households returns fuel_poor, not total households", {
  s <- region_series(fp, wmi, "E1", "fuel_poor")
  expect_equal(s$Year, c(2019, 2020))
  expect_equal(s$value, c(100, 90))
})

test_that("region_series returns the chosen area's rate and WMI", {
  expect_equal(region_series(fp, wmi, "E2", "proportion")$value, c(12, 10.9))
  expect_equal(region_series(fp, wmi, "E1", "wmi")$value, c(15, NA))
})

test_that("trend_forecast covers each year after the last observation up to `to`", {
  f <- trend_forecast(noisy_series, to = 2025)$forecast
  expect_equal(f$Year, 2022:2025)
})

test_that("trend_forecast gives a 95% interval by default", {
  expect_equal(trend_forecast(noisy_series)$forecast, trend_forecast(noisy_series, level = 0.95)$forecast)
})

test_that("trend_forecast interval is a prediction interval, wider than the confidence interval for the line", {
  result <- trend_forecast(noisy_series, to = 2022)
  ci <- predict(result$model, data.frame(Year = 2022), interval = "confidence", level = 0.95)
  f <- result$forecast
  expect_gt(f$upper - f$lower, ci[, "upr"] - ci[, "lwr"])
  expect_lt(f$lower, f$fit)
  expect_gt(f$upper, f$fit)
})

test_that("trend_forecast ignores missing values and starts after the last real one", {
  s <- noisy_series
  s$value[c(3, 10)] <- NA
  f <- trend_forecast(s, to = 2022)$forecast
  expect_equal(f$Year, 2021:2022)
  expect_false(anyNA(f$fit))
})
