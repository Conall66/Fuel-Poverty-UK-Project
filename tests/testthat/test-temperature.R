# First lines of the Met Office UK Tmin series, trimmed to three years.
met_office_lines <- c(
  "Areal values from HadUK-Grid 1km gridded climate data from land surface network",
  "Source: Met Office National Climate Information Centre",
  "Monthly, seasonal and annual mean of daily minimum air temperature for UK",
  "Areal series, starting in 1884",
  "Last updated 01-Dec-2026 12:20",
  "year    jan    feb    mar    apr    may    jun    jul    aug    sep    oct    nov    dec     win     spr     sum     aut     ann",
  "1884    2.7    1.4    1.8    2.2    5.0    7.9   10.3   10.5    9.0    4.9    1.8    0.9     ---    3.01    9.59    5.24    4.88",
  "2012    1.8    1.2    3.4    2.5    6.0    8.7   10.3   11.3    8.0    4.8    2.8    1.0    1.69    3.96   10.15    5.18    5.17",
  "2013    1.0   -0.2   -0.7    2.2    5.2    8.5   11.9   11.4    8.9    8.3    2.3    2.7    0.63    2.23   10.62    6.52    5.16",
  "2014    2.1    2.5    2.8    5.3    7.3    9.8   11.5    9.9    9.7    7.8    4.8    1.5    2.42    5.13   10.40    7.42    6.26"
)

test_that("winter_tmin names each winter by the year it starts, like the WMI", {
  # Met Office "win" for 2013 is Dec 2012 to Feb 2013: the 2012/13 winter.
  out <- winter_tmin(met_office_lines, 2012:2013)
  expect_equal(out$Year, c(2012, 2013))
  expect_equal(out$Min_Temp, c(0.63, 2.42))
})

test_that("winter_tmin keeps only the requested winters", {
  out <- winter_tmin(met_office_lines, 2012)
  expect_equal(nrow(out), 1)
})
