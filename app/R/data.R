# Data helpers for the dashboard. Base R only, so tests need only testthat.

# All fuel poverty files stacked into one table: Year, Area_Code,
# households, fuel_poor, proportion (percentage of households fuel poor).
load_fuel_poverty <- function(dir) {
  files <- list.files(dir, pattern = "^Sub_Reg_Data_\\d{4}_LILEE\\.csv$", full.names = TRUE)
  do.call(rbind, lapply(files, function(file) {
    d <- read.csv(file) # "Area Codes" and "Area.Codes" both become Area.Codes
    data.frame(
      Year = as.integer(sub("^Sub_Reg_Data_(\\d{4}).*", "\\1", basename(file))),
      Area_Code = d$Area.Codes,
      households = d$households,
      fuel_poor = d$fuel_poor,
      proportion = d$proportion
    )
  }))
}

# The wide WMI file as one row per area and winter: Year, Area_Code,
# Area_Name, wmi, lower, upper.
wmi_long <- function(wide) {
  index_cols <- grep("^Winter mortality index \\d{4}$", names(wide), value = TRUE)
  years <- as.integer(sub("Winter mortality index ", "", index_cols))
  do.call(rbind, lapply(years, function(year) {
    data.frame(
      Year = year,
      Area_Code = wide[["Area code"]],
      Area_Name = wide[["Area name"]],
      wmi = wide[[paste("Winter mortality index", year)]],
      lower = wide[[paste("Lower Confidence Limit", year)]],
      upper = wide[[paste("Upper Confidence Limit", year)]]
    )
  }))
}

# Years the year slider may offer for a view.
view_years <- function(view, fp, wmi) {
  fp_years <- sort(unique(fp$Year))
  wmi_years <- sort(unique(wmi$Year[!is.na(wmi$wmi)]))
  switch(view,
    fuel = fp_years,
    mortality = wmi_years,
    bivariate = intersect(fp_years, wmi_years)
  )
}

# Percentage of all households that are fuel poor (not a mean of area rates).
england_rate <- function(fp) {
  100 * sum(fp$fuel_poor) / sum(fp$households)
}

# Colour bin breaks built once from every year, so a colour means the same
# value whichever year is shown.
scale_breaks <- function(x, n = 7) {
  pretty(range(x, na.rm = TRUE), n)
}

# 2x2 bivariate colours, named "<mortality>_<fuel poverty>". A value equal
# to the median counts as low.
BIVARIATE_COLOURS <- c(
  low_low = "#D3D3D3", low_high = "#6277A5",
  high_low = "#689E73", high_high = "#30585C"
)

bivariate_colour <- function(mortality, fuel_poverty, mortality_median, fuel_poverty_median) {
  key <- paste(
    ifelse(mortality > mortality_median, "high", "low"),
    ifelse(fuel_poverty > fuel_poverty_median, "high", "low"),
    sep = "_"
  )
  colours <- unname(BIVARIATE_COLOURS[key])
  colours[is.na(mortality) | is.na(fuel_poverty)] <- NA_character_
  colours
}
