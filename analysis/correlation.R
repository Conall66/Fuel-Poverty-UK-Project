# Is fuel poverty related to winter mortality across English local authorities?
# Prints the figures quoted in README.md ("How reliable are the findings?").
# Run from the repository root: Rscript analysis/correlation.R

library(readxl)
source("app/R/data.R")
source("pipeline/R/wmi.R")

fp <- load_fuel_poverty("app/data/fuel_poverty")
wmi <- wmi_long(read.csv("app/data/wmi_2012_2020.csv", check.names = FALSE))
d <- merge(fp, wmi)
d <- d[!is.na(d$wmi), ]

spearman <- function(x, y) {
  t <- cor.test(x, y, method = "spearman", exact = FALSE)
  c(rho = round(unname(t$estimate), 2), p = signif(t$p.value, 2))
}

cat("1. Each winter, across local authorities (Spearman)\n")
by_year <- t(sapply(split(d, d$Year), function(x) c(areas = nrow(x), spearman(x$proportion, x$wmi))))
print(by_year)

cat("\n2. Each area's 2012-2020 average (Spearman)\n")
means <- aggregate(cbind(proportion, wmi) ~ Area_Code, d, mean)
print(c(areas = nrow(means), spearman(means$proportion, means$wmi)))

cat("\n3. Share of area-years above the median on both measures\n")
both_high <- mean(d$proportion > median(d$proportion) & d$wmi > median(d$wmi))
cat(sprintf("%.1f%% (about 25%% expected if the two measures are unrelated)\n", 100 * both_high))

cat("\n4. Local WMI precision\n")
cat(sprintf("Median half-width of the 95%% confidence interval: %.1f points\n",
            median((d$upper - d$lower) / 2, na.rm = TRUE)))
cat(sprintf("Typical spread (SD) between areas in a winter: %.1f points\n",
            mean(tapply(d$wmi, d$Year, sd))))

cat("\n5. England as a whole, by winter\n")
raw <- read_xlsx("data/raw/wintermortalityreferencetable.xlsx", sheet = "Table_10",
                 skip = 5, col_types = "text")
raw <- raw[raw[["Area code"]] == "E92000001", ]
raw[["Area code"]] <- "E06999999" # let tidy_wmi keep the England row
england_wmi <- unlist(tidy_wmi(raw, 2012:2020)[paste("Winter mortality index", 2012:2020)])
england_fp <- sapply(2012:2020, function(y) england_rate(fp[fp$Year == y, ]))
print(data.frame(Winter = 2012:2020, fuel_poverty_rate = round(england_fp, 1),
                 wmi = unname(england_wmi)), row.names = FALSE)
print(c(winters = 9, spearman(england_fp, england_wmi)))
