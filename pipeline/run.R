# Rebuild every file the dashboard reads that can be rebuilt from source.
# Run from the repository root: Rscript pipeline/run.R
# Steps 01-03 (fuel poverty extraction, boundary harmonisation, LIHC to
# LILEE conversion) are not included: see docs/METHODOLOGY.md.

for (step in c("04_winter_mortality.R", "05_temperature.R", "06_changes.R",
               "07_medians.R", "08_rankings.R")) {
  message("Running ", step)
  source(file.path("pipeline", step), local = new.env())
}
