# Step 04: ONS winter mortality index (WMI) for English local authorities,
# winters 2012/13 to 2020/21. Writes app/data/wmi_2012_2020.csv.
# Run from the repository root.

library(readxl)
source("pipeline/R/wmi.R")

raw <- read_xlsx("data/raw/wintermortalityreferencetable.xlsx",
                 sheet = "Table_10", skip = 5, col_types = "text")

wmi <- tidy_wmi(raw, 2012:2020)

write.csv(wmi, "app/data/wmi_2012_2020.csv", row.names = FALSE)
