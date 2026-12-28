# A cut-down copy of ONS Table_10 as read_xlsx(skip = 5) returns it.
raw_table_10 <- function() {
  raw <- data.frame(
    c("E92000001", "W06000001", "E06000001", "E09000001"),
    c("England", "Isle of Anglesey", "Hartlepool", "City of London"),
    c("20.1", "15", "[z]", "[z]"),
    c("19.9", "10", "[z]", "[z]"),
    c("20.3", "20", "[z]", "[z]"),
    c("99", "99", "99", "99"),
    c("98", "98", "98", "98"),
    c("100", "100", "100", "100"),
    c("5.5", "6", "-21.4", "0"),
    c("1", "2", "-30", "-5"),
    c("9", "10", "-10", "5")
  )
  names(raw) <- c(
    "Area code", "Area name",
    "Winter mortality index\r\n\r\n2012/2013",
    "Lower Confidence Limit\r\n\r\n2012/2013",
    "Upper Confidence Limit\r\n\r\n2012/2013",
    "Winter mortality index\r\n\r\n2020/2021\r\nIncluding COVID-19",
    "Lower Confidence Limit\r\n\r\n2020/2021\r\nIncluding COVID-19",
    "Upper Confidence Limit\r\n\r\n2020/2021\r\nIncluding COVID-19",
    "Winter mortality index\r\n\r\n2020/2021\r\nExcluding COVID-19",
    "Lower Confidence Limit\r\n\r\n2020/2021\r\nExcluding COVID-19",
    "Upper Confidence Limit\r\n\r\n2020/2021\r\nExcluding COVID-19"
  )
  raw
}

test_that("tidy_wmi keeps only English local authorities", {
  out <- tidy_wmi(raw_table_10(), c(2012, 2020))
  expect_equal(out[["Area code"]], c("E06000001", "E09000001"))
})

test_that("tidy_wmi names each winter by the year it starts", {
  out <- tidy_wmi(raw_table_10(), c(2012, 2020))
  expect_equal(names(out), c(
    "Area code", "Area name",
    "Winter mortality index 2012", "Lower Confidence Limit 2012", "Upper Confidence Limit 2012",
    "Winter mortality index 2020", "Lower Confidence Limit 2020", "Upper Confidence Limit 2020"
  ))
})

test_that("tidy_wmi turns ONS [z] (index not presented) into NA, not zero", {
  out <- tidy_wmi(raw_table_10(), 2012)
  expect_true(all(is.na(out[["Winter mortality index 2012"]])))
  expect_true(all(is.na(out[["Lower Confidence Limit 2012"]])))
})

test_that("tidy_wmi uses the excluding-COVID-19 series when ONS gives both", {
  out <- tidy_wmi(raw_table_10(), 2020)
  expect_equal(out[["Winter mortality index 2020"]], c(-21.4, 0))
})

test_that("tidy_wmi fails loudly when a requested winter is missing", {
  expect_error(tidy_wmi(raw_table_10(), 2030), "2030")
})
