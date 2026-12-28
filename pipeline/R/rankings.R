# Areas ranked by how many years they are above the median on both winter
# mortality and fuel poverty, then by a combined risk score. Averages use
# only the years an area has both values.
rank_regions <- function(fp, wmi, medians, years, top = 10) {
  d <- merge(
    fp[fp$Year %in% years, c("Year", "Area_Code", "proportion")],
    wmi[wmi$Year %in% years, c("Year", "Area_Code", "Area_Name", "wmi")]
  )
  d <- d[complete.cases(d), ]
  d$high_high <- d$wmi > medians$mortality_median & d$proportion > medians$fuel_poverty_median

  out <- do.call(rbind, lapply(split(d, d$Area_Code), function(area) {
    data.frame(
      Area_Code = area$Area_Code[1],
      Area_Name = area$Area_Name[1],
      High_High_Count = sum(area$high_high),
      Years_With_Data = nrow(area),
      Avg_Mortality = mean(area$wmi),
      Avg_Fuel_Poverty = mean(area$proportion)
    )
  }))
  out$Risk_Score <- (out$Avg_Mortality / mean(out$Avg_Mortality) +
                       out$Avg_Fuel_Poverty / mean(out$Avg_Fuel_Poverty)) / 2

  out <- out[order(-out$High_High_Count, -out$Risk_Score), ]
  rownames(out) <- NULL
  head(out, top)
}
