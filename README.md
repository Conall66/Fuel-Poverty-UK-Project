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

## Opening the dashboard

### 1. One-time setup

You need R 4.1 or later.

**macOS with Homebrew R** (`brew install r`): Homebrew's R builds packages
from source. The map package `sf` needs some geospatial libraries first, and
compiling needs the Xcode command line tools:

```sh
xcode-select --install                       # skip if already installed
brew install pkgconf gdal geos proj udunits
```

**Windows, or R from CRAN on macOS:** CRAN provides ready-built packages, so
skip the step above.

Then install the R packages. This takes a few minutes the first time, because
`sf` is compiled:

```sh
Rscript -e 'install.packages(c("shiny", "shinyjs", "leaflet", "sf", "dplyr", "ggplot2", "readxl", "testthat"), repos = "https://cloud.r-project.org")'
```

### 2. Start the dashboard

From a terminal in the repository root (the folder that contains `app/`):

```sh
Rscript -e 'shiny::runApp("app", launch.browser = TRUE)'
```

The dashboard opens in your web browser. The terminal also prints its address
(for example `Listening on http://127.0.0.1:1234`), which you can open by hand.
Press `Ctrl+C` in the terminal to stop it.

**In RStudio:** open `Fuel-Poverty-UK-Project.Rproj`, then either run
`shiny::runApp("app")` in the console, or open `app/app.R` and click
**Run App**.

### 3. Using it

1. Choose a view: **Fuel Poverty**, **Winter Mortality** or **Combined Analysis**.
2. Move the **Select Year** slider. It only offers years that have data for
   that view (winter mortality stops at winter 2020/21).
3. Hover over an area to see its figures. Click an area to select it for the
   trend chart, the forecast and the combined pattern over time.
4. In the fuel poverty view, tick **Show Year-on-Year Changes** to see arrows
   where an area's rate changed by more than 20%.

### If it does not start

- `cannot open file 'data/...'`: R is looking in the wrong folder. Start the
  app with `shiny::runApp("app")` from the repository root, not by running
  `app.R` from another folder.
- `there is no package called 'sf'` (or another package): repeat step 1. If
  `sf` fails to install on macOS, check that the `brew install` line ran
  without errors.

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
