# Step 01: extract the local authority table from each DESNZ sub-regional
# fuel poverty workbook (2011-2022) into data/interim/first_pass/.
# Run from the repository root. Close the workbooks in Excel first.

library(readxl)

Sub_Reg_Files <- list.files("data/raw/fuel_poverty", full.names = TRUE)

file_yr <- 2011 # Files sort by year, starting at 2011

dir.create("data/interim/first_pass", recursive = TRUE, showWarnings = FALSE)

for(file in Sub_Reg_Files){

  file_name <- paste("Sub_Reg_Data", file_yr, ".csv", sep = "_")
  file_path <- file.path("data/interim/first_pass", file_name)

  # The local authority sheet is called something different in 2011
  sheet <- if(file_yr == 2011) "Local Authority" else "Table 2"
  file_sht <- read_xlsx(file, sheet)

  write.csv(file_sht, file_path)
  file_yr <- file_yr + 1
}
