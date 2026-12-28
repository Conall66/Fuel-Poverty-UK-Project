fp <- data.frame(
  Year = rep(2019:2020, each = 3),
  Area_Code = rep(c("E1", "E2", "E3"), 2),
  proportion = c(20, 5, 30, 22, 6, 28)
)
wmi <- data.frame(
  Year = rep(2019:2020, each = 3),
  Area_Code = rep(c("E1", "E2", "E3"), 2),
  Area_Name = rep(c("One", "Two", "Three"), 2),
  wmi = c(30, 10, NA, 32, 12, 40)
)
medians <- list(mortality_median = 20, fuel_poverty_median = 10)

test_that("rank_regions counts the years an area is high on both measures", {
  r <- rank_regions(fp, wmi, medians, 2019:2020)
  expect_equal(r$High_High_Count[r$Area_Code == "E1"], 2)
  expect_equal(r$High_High_Count[r$Area_Code == "E2"], 0)
})

test_that("rank_regions averages over the years an area has data, not a fixed count", {
  r <- rank_regions(fp, wmi, medians, 2019:2020)
  e3 <- r[r$Area_Code == "E3", ]
  expect_equal(e3$Avg_Mortality, 40)
  expect_equal(e3$Avg_Fuel_Poverty, 28)
})

test_that("rank_regions keeps areas with no data in the first year", {
  r <- rank_regions(fp, wmi, medians, 2019:2020)
  expect_true("E3" %in% r$Area_Code)
})

test_that("rank_regions orders by high-high years first", {
  r <- rank_regions(fp, wmi, medians, 2019:2020)
  expect_equal(r$Area_Code[1], "E1")
})

test_that("rank_regions returns at most `top` areas", {
  expect_equal(nrow(rank_regions(fp, wmi, medians, 2019:2020, top = 2)), 2)
})
