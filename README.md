# England Fuel Poverty & Winter Mortality Dashboard

An R Shiny dashboard that maps fuel poverty and winter mortality for the 309
local authorities in England, 2012–2021. It has three views:

- **Fuel poverty**: share of households that are fuel poor (DESNZ sub-regional
  statistics, LILEE measure), with optional arrows for large year-on-year changes.
- **Winter mortality**: the ONS Winter Mortality Index (WMI) for winters
  2012/13 to 2020/21, with a trend chart for the selected area.
- **Combined analysis**: a 2×2 map of areas above or below the median on each
  measure, a table of the areas most often high on both, and each area's pattern
  over time.

It also shows the UK mean winter minimum temperature for the selected winter
and a simple straight-line trend forecast for the selected area.

Joint project: Conall Templeman and James Garside.

Read [docs/METHODOLOGY.md](docs/METHODOLOGY.md) before you draw conclusions
from the maps. It lists the data sources and the limits of each one.

## Running the dashboard

You need R 4.1 or later. Install the packages once:

```r
install.packages(c("shiny", "shinyjs", "leaflet", "sf", "dplyr", "ggplot2",
                   "readxl", "testthat"))
```

Then, from the repository root:

```r
shiny::runApp("app")
```

Everything the app reads is in `app/data/`, so the `app/` folder can be
deployed on its own (for example to shinyapps.io).

## Running the tests

```sh
Rscript -e 'testthat::test_dir("tests/testthat")'
```

The tests cover the data handling and calculations in `app/R/` and
`pipeline/R/`. They do not start the Shiny app.

## Rebuilding the data

```sh
Rscript pipeline/run.R
```

This rebuilds the winter mortality, temperature, year-on-year change, median
and ranking files in `app/data/` from the raw sources. The fuel poverty files
in `app/data/fuel_poverty/` cannot yet be rebuilt automatically; see
[docs/METHODOLOGY.md](docs/METHODOLOGY.md#reproducibility).

## Repository layout

```
app/                 Shiny app
  app.R              UI and server
  R/                 tested helper functions (sourced by Shiny automatically)
  www/icons/         images served to the browser
  data/              every file the app reads
pipeline/            data preparation, numbered in run order
  R/                 tested helper functions used by the pipeline
  run.R              rebuilds the reproducible app inputs
data/
  raw/               source workbooks and lookup tables as downloaded
  interim/           intermediate files from the fuel poverty steps
analysis/            exploratory analysis (descriptive statistics, correlations)
outputs/figures/     plots produced by the analysis
tests/testthat/      unit tests
docs/                methodology and caveats
```
