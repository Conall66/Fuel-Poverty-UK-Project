# Mean winter (Dec-Feb) daily minimum temperature for the UK from the Met
# Office areal series. Met Office labels a winter by the year it ends; the
# WMI labels it by the year it starts, so "win" for year Y becomes Y - 1.
winter_tmin <- function(lines, years) {
  header <- grep("^year\\s", lines)
  met <- read.table(text = lines[header:length(lines)], header = TRUE,
                    na.strings = "---", fill = TRUE)
  out <- data.frame(Year = met$year - 1, Min_Temp = met$win)
  out <- out[out$Year %in% years, ]
  rownames(out) <- NULL
  out
}
