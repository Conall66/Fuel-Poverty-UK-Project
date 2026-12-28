# Linear trend forecasts for one local authority. Base R only.

# One area's history for a measure: "proportion" (% fuel poor),
# "fuel_poor" (fuel-poor households) or "wmi". Returns Year, value.
region_series <- function(fp, wmi, code, measure) {
  data <- if (measure == "wmi") wmi else fp
  data <- data[data$Area_Code == code, ]
  data.frame(Year = data$Year, value = data[[measure]])
}

# Straight-line trend through the series, projected to `to` with a
# prediction interval (where a single future value is likely to fall).
# Missing values are left out of the fit.
trend_forecast <- function(series, to = 2025, level = 0.95) {
  model <- lm(value ~ Year, data = series)
  last_year <- max(series$Year[!is.na(series$value)])
  future <- data.frame(Year = seq(last_year + 1, to))
  p <- predict(model, future, interval = "prediction", level = level)
  list(
    model = model,
    forecast = data.frame(future, fit = p[, "fit"], lower = p[, "lwr"], upper = p[, "upr"])
  )
}
