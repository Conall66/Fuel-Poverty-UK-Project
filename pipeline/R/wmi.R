# Tidy ONS Table_10 (winter mortality by local authority) into one row per
# English local authority, with columns "<measure> <year>" for each winter.
# A winter is named by the year it starts: "2012" means winter 2012/2013.
tidy_wmi <- function(raw, years) {
  raw <- raw[grepl("^E0[6-9]", raw[["Area code"]]), ]
  out <- raw[c("Area code", "Area name")]

  for (year in years) {
    for (measure in c("Winter mortality index", "Lower Confidence Limit", "Upper Confidence Limit")) {
      pattern <- sprintf("^%s\\s+%d/%d(\\s+Excluding COVID-19)?\\s*$", measure, year, year + 1)
      col <- grep(pattern, names(raw), value = TRUE)
      if (length(col) > 1) col <- grep("Excluding COVID-19", col, value = TRUE)
      if (length(col) != 1) stop("No single '", measure, "' column for winter ", year)

      # ONS [z] means the index was not presented (excess deaths <= 0).
      # It is missing, not zero.
      values <- raw[[col]]
      values[values == "[z]"] <- NA
      out[[paste(measure, year)]] <- as.numeric(values)
    }
  }

  rownames(out) <- NULL
  out
}
