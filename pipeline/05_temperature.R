# Step 05: mean winter minimum temperature (UK, Dec-Feb) for winters
# 2012/13 to 2021/22, aligned with the WMI. Writes app/data/uk_winter_tmin.csv.
# Run from the repository root.

source("pipeline/R/temperature.R")

url <- "https://www.metoffice.gov.uk/pub/data/weather/uk/climate/datasets/Tmin/date/UK.txt"

write.csv(winter_tmin(readLines(url), 2012:2021), "app/data/uk_winter_tmin.csv", row.names = FALSE)
