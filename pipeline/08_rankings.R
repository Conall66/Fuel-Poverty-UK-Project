# Step 08: top 10 areas for the dashboard's "Most Affected Regions" table.
# Needs app/data/global_medians.rds from step 07. Run from the repository root.

source("app/R/data.R")
source("pipeline/R/rankings.R")

fp <- load_fuel_poverty("app/data/fuel_poverty")
wmi <- wmi_long(read.csv("app/data/wmi_2012_2020.csv", check.names = FALSE))
medians <- readRDS("app/data/global_medians.rds")

top_regions <- rank_regions(fp, wmi, medians, 2012:2020)
print(top_regions)
saveRDS(top_regions, "app/data/top_regions.rds")
