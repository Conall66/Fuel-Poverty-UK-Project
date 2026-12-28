write_fp_file <- function(dir, year, header, codes, households, fuel_poor) {
  lines <- c(header, sprintf("%s,%d,%d,%f", codes, households, fuel_poor, 100 * fuel_poor / households))
  writeLines(lines, file.path(dir, sprintf("Sub_Reg_Data_%d_LILEE.csv", year)))
}

fp_dir <- function() {
  dir <- tempfile()
  dir.create(dir)
  # 2019 and 2020 files use different headers for the area code column.
  write_fp_file(dir, 2019, "Area.Codes,households,fuel_poor,proportion", c("E1", "E2"), c(100, 200), c(10, 40))
  write_fp_file(dir, 2020, "Area Codes,households,fuel_poor,proportion", c("E1", "E2"), c(100, 200), c(20, 30))
  dir
}

wmi_wide <- function() {
  data.frame(
    `Area code` = c("E1", "E2"), `Area name` = c("One", "Two"),
    `Winter mortality index 2019` = c(10, NA),
    `Lower Confidence Limit 2019` = c(5, NA),
    `Upper Confidence Limit 2019` = c(15, NA),
    `Winter mortality index 2020` = c(12, 14),
    `Lower Confidence Limit 2020` = c(6, 7),
    `Upper Confidence Limit 2020` = c(18, 21),
    check.names = FALSE
  )
}

test_that("load_fuel_poverty stacks every year with its year and area code", {
  fp <- load_fuel_poverty(fp_dir())
  expect_equal(fp$Year, c(2019, 2019, 2020, 2020))
  expect_equal(fp$Area_Code, c("E1", "E2", "E1", "E2"))
  expect_equal(fp$fuel_poor, c(10, 40, 20, 30))
})

test_that("wmi_long gives one row per area and winter", {
  wmi <- wmi_long(wmi_wide())
  expect_equal(wmi$Year, c(2019, 2019, 2020, 2020))
  expect_equal(wmi$Area_Code, c("E1", "E2", "E1", "E2"))
  expect_equal(wmi$Area_Name, c("One", "Two", "One", "Two"))
  expect_equal(wmi$wmi, c(10, NA, 12, 14))
  expect_equal(wmi$upper, c(15, NA, 18, 21))
})

test_that("view_years only offers years that have data for the view", {
  fp <- data.frame(Year = c(2019, 2020, 2021))
  wmi <- data.frame(Year = c(2019, 2020), wmi = c(1, 2))
  expect_equal(view_years("fuel", fp, wmi), c(2019, 2020, 2021))
  expect_equal(view_years("mortality", fp, wmi), c(2019, 2020))
  expect_equal(view_years("bivariate", fp, wmi), c(2019, 2020))
})

test_that("england_rate weights each area by its households", {
  fp <- data.frame(households = c(10, 100), fuel_poor = c(1, 50))
  expect_equal(england_rate(fp), 100 * 51 / 110)
})

test_that("scale_breaks spans the values of every year, so colours mean the same each year", {
  all_years <- c(2.5, 8, 31.2)
  breaks <- scale_breaks(all_years)
  expect_lte(min(breaks), 2.5)
  expect_gte(max(breaks), 31.2)
})

test_that("bivariate_colour picks the colour for each high/low combination", {
  colours <- bivariate_colour(
    mortality    = c(1, 1, 3, 3),
    fuel_poverty = c(1, 3, 1, 3),
    mortality_median = 2, fuel_poverty_median = 2
  )
  expect_equal(colours, c("#D3D3D3", "#6277A5", "#689E73", "#30585C"))
})

test_that("bivariate_colour treats a value equal to the median as low", {
  expect_equal(bivariate_colour(2, 2, 2, 2), "#D3D3D3")
})

test_that("bivariate_colour gives NA when either measure is missing", {
  expect_equal(bivariate_colour(c(NA, 3), c(3, NA), 2, 2), c(NA_character_, NA_character_))
})
