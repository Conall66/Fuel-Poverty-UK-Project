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

## Key findings

**Coverage: England only.** The fuel poverty statistics cover England's 309
local authorities. Scotland, Wales and Northern Ireland measure fuel poverty in
different ways and are not included, so these results do not describe the UK
as a whole.

**We found no measurable link between fuel poverty and winter mortality at
local authority level, either positive or negative.** Areas with more fuel
poverty do not have a noticeably higher (or lower) Winter Mortality Index.

| Test | Result | Meaning |
|---|---|---|
| Correlation across areas, each winter 2012/13 to 2020/21 | ρ between −0.09 and 0.09; no winter significant (all p > 0.1) | No link in any single winter |
| Correlation of each area's 9-winter average | ρ = 0.02, p = 0.71 | No link once year-to-year noise is averaged out |
| Area-winters above the median on both measures | 26.9% (25% expected by chance) | Little more overlap than chance |
| England-wide totals, 9 winters | ρ = 0.24, p = 0.53 | Too few points to say anything |

ρ is Spearman's rank correlation: +1 means the two always rise together, −1
means one always falls as the other rises, and 0 means no relationship. The
p-value is the chance of seeing a correlation at least this strong if there
were no real link; below 0.05 is the usual bar for "significant".

Reproduce these figures with `Rscript analysis/correlation.R`.

### How reliable are the findings?

"No link found" is **not** the same as "fuel poverty does not affect winter
deaths". Several things make a real link hard to detect with this data:

- **Local winter mortality figures are noisy.** A typical area's WMI has a 95%
  confidence interval of ±3.9 points, while areas differ from each other by
  about 7.6 points (standard deviation). Around half of the differences on the
  map could be chance.
- **The WMI measures the winter rise in deaths, not how many people die.** An
  area with high deaths all year round can have a low WMI. Age structure,
  care-home populations and general health affect it strongly, and this
  analysis does not adjust for them.
- **Area averages hide individuals.** A local authority contains fuel-poor and
  non-fuel-poor households. A link between households and deaths may not show
  up when whole areas are compared (the ecological fallacy).
- **Fuel poverty figures for 2012–2018 are converted estimates.** They are
  scaled from an older measure, so the pattern between areas in those years is
  approximate (see [docs/METHODOLOGY.md](docs/METHODOLOGY.md)).
- **Some data is missing.** ONS does not publish an index where winter deaths
  did not exceed non-winter deaths. These area-winters (77 of 2,781) are left
  out, not counted as zero.
- **COVID-19.** Winters 2019/20 and 2020/21 use the ONS series excluding
  COVID-19 deaths. England's WMI for 2020/21 (1.2) is far below other winters,
  so treat that winter with care.

The forecasts in the dashboard are straight-line trends for illustration and
are not findings. The bivariate map shows where high values of both measures
happen to coincide; it does not show that one causes the other.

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
