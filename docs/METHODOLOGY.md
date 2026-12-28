# Methodology and caveats

This document explains where each dataset comes from, how it is processed and
what it can and cannot tell you. Every caveat here also applies to the
dashboard.

## Data sources

| Dataset | Publisher | Raw file | Used for |
|---|---|---|---|
| Sub-regional fuel poverty, 2011–2022 | DESNZ (formerly BEIS) | `data/raw/fuel_poverty/*.xlsx` | Fuel poverty view, combined view, forecasts |
| LIHC to LILEE national totals, 2010–2019 | DESNZ | `data/raw/lihc_to_lilee_multipliers.csv` | Converting 2012–2018 to the LILEE measure |
| Winter mortality reference table, Table 10 (local authorities) | ONS | `data/raw/wintermortalityreferencetable.xlsx` | Winter mortality view, combined view |
| UK areal series of daily minimum temperature (HadUK-Grid) | Met Office | downloaded by `pipeline/05_temperature.R` | Temperature panel |
| Local authority district boundaries, December 2022 (BGC) | ONS Open Geography Portal | `app/data/boundaries/` | Map |
| Local authority code changes | Manually compiled | `data/raw/la_code_changes.csv` | Harmonising boundaries |

## Fuel poverty

### Measure

From 2019, England measures fuel poverty with **Low Income Low Energy
Efficiency (LILEE)**. A household is fuel poor if its home has an energy
efficiency rating of band D or below and its income after housing and energy
costs is below the poverty line. Before 2019 the measure was **Low Income High
Costs (LIHC)**. The two measures count different households. LILEE depends
strongly on housing stock; LIHC depends on above-average energy costs.

### Converting 2012–2018 to LILEE

DESNZ publishes national LILEE estimates back to 2010, but sub-regional figures
only for LIHC before 2019. `pipeline/03_lihc_to_lilee.R` multiplies every
area's LIHC count by that year's national ratio (LILEE total ÷ LIHC total,
1.86 in 2012 falling to 1.47 in 2018).

**What this means:**

- National totals for 2012–2018 match the official LILEE back-series.
- The pattern between areas in 2012–2018 is still the LIHC pattern. Areas
  with old, inefficient housing are likely to be under-counted compared with
  LILEE, and areas with high energy costs over-counted.
- Changes between 2018 and 2019, and any trend that crosses that boundary,
  combine two different measures. The year-on-year arrows and the forecasts
  are affected.

The dashboard shows a caveat for 2012–2018.

### Boundary changes

Local authorities merged or changed code between 2018 and 2023. All years are
mapped onto the December 2022 boundaries:

- **2011–2017** (`02a`): predecessor councils are summed into their successors
  (for example Bournemouth, Christchurch and Poole; Dorset; East and West
  Suffolk; Buckinghamshire; North and West Northamptonshire).
- **2018–2020** (`02b`–`02f`): the same, applied with per-year scripts.
- **2021** (`02g`): DESNZ published 2021 figures for the new councils of
  Cumberland, Westmorland and Furness, North Yorkshire and Somerset (April
  2023). These are split back into their former districts using each district's
  **2020** share of households and fuel-poor households. Differences between
  those districts in 2021 therefore come from 2020, not from 2021 data.

Rates are recalculated from summed counts (fuel-poor households ÷ households),
not averaged.

### England rate

The summary panel shows the household-weighted rate for England (all fuel-poor
households ÷ all households). This is not the same as the average of the 309
area rates, which gives small authorities the same weight as large ones.

### Year-on-year change arrows

`pipeline/06_changes.R` computes the relative change in each area's rate from
the previous year. Arrows show changes of more than 20%, 25% and 35%. The
threshold is a display choice, not a statistical test. Sub-regional estimates
come from a modelled survey, so year-to-year movement in small areas includes
noise.

## Winter mortality

### Measure

The ONS **Winter Mortality Index (WMI)** compares deaths in winter (December to
March) with the average of the preceding August–November and following
April–July:

WMI = (winter deaths − average non-winter deaths) ÷ average non-winter deaths × 100

A WMI of 20 means 20% more deaths in winter. In this project a winter is
labelled by the year it starts: "2012" means winter 2012/13.

### Processing (`pipeline/04_winter_mortality.R`)

- Only English local authorities (codes E06–E09) are kept.
- For 2019/20 and 2020/21, ONS gives series including and excluding COVID-19
  deaths. The **excluding COVID-19** series is used.
- **Missing values:** for winters up to 2019/20, ONS does not show an index
  where winter deaths were at or below non-winter deaths. It marks these `[z]`.
  They are kept as missing (NA). An earlier version set them to 0, which
  created 81 false zeros. From 2020/21 ONS shows negative values, so that
  winter can be negative.
- The confidence limits are the ONS 95% limits.

Local WMI values are based on small numbers of deaths and vary a lot from year
to year. Use the confidence band in the trend chart.

## Temperature

`pipeline/05_temperature.R` takes the Met Office **winter (December–February)
mean of daily minimum temperature for the whole UK**. The Met Office labels
a winter by the year it ends, so its value is moved back one year to match the
WMI label. It is one UK-wide number per winter, not a minimum, and not specific
to England or to any local authority. Note that the ONS winter runs December to
March, one month longer than the Met Office winter.

## Combined (bivariate) view

Each area is classed high or low on each measure by comparing it with the
**median of all area-years from 2012 to 2020** (`pipeline/07_medians.R`). A
value equal to the median counts as low.

- Because the medians are pooled over all years and fuel poverty fell over the
  period (partly because of the conversion described above), early years
  have more "high" fuel poverty areas than later years.
- The "Most Affected Regions" table (`pipeline/08_rankings.R`) counts the
  years each area is high on both measures. Averages use only the years the
  area has both values.
- A 2×2 split is coarse. Areas just either side of a median get different
  colours.

**Interpretation:** the view shows where high fuel poverty and high winter
mortality occur in the same area. It does not show that fuel poverty causes
winter deaths, and area-level patterns do not describe individual households
(the ecological fallacy). Age structure, health and housing all affect both
measures.

## Forecasts

The forecast panel fits a straight line to an area's history and extends it to
2025. The shaded band is a **95% prediction interval**: the range a single
future value would be expected to fall in if the straight-line trend held.

- With 9–10 data points a straight line is a description of the past, not a
  model of what drives fuel poverty or mortality.
- Fuel poverty trends cross the 2018–2019 change of measure.
- The forecasts do not account for events after the data ends, such as the
  2022 energy price rise.

## Exploratory analysis

`analysis/correlation.R` tests whether fuel poverty and WMI are related across
local authorities, using the corrected data. Its results are summarised in the
README under "Key findings".

`analysis/descriptive.R` produces the box plots, distributions and scatter
plots in `outputs/figures/`, and calculates Spearman correlations between fuel
poverty and WMI for each year. It still reads `data/interim/mortality_data.csv`,
which was built before `[z]` values were treated as missing, so its WMI
figures include those false zeros. The correlations between yearly England
averages and temperature use only 9 points and should not be relied on.

## Reproducibility

| App input | Rebuilt by |
|---|---|
| `wmi_2012_2020.csv` | `pipeline/04_winter_mortality.R` |
| `uk_winter_tmin.csv` | `pipeline/05_temperature.R` |
| `fuel_poverty_changes.csv` | `pipeline/06_changes.R` |
| `global_medians.rds` | `pipeline/07_medians.R` |
| `top_regions.rds` | `pipeline/08_rankings.R` |
| `fuel_poverty/Sub_Reg_Data_<year>_LILEE.csv` | Copied by hand; see below |

`Rscript pipeline/run.R` runs steps 04–08.

The fuel poverty files were assembled by hand from the intermediate outputs of
steps 01–03:

- 2012–2018: identical to `data/interim/harmonised/Sub_Reg_Data_<year>_Updated_LILEE.csv`.
- 2020–2021: identical to `data/interim/harmonised/Sub_Reg_Data_<year>_Updated.csv`.
- **2019: source unknown.** It differs slightly from
  `data/interim/harmonised/Sub_Reg_Data_2019_Updated.csv` in 308 of 309 areas
  (for example Hartlepool has 6,268 fuel-poor households, not 6,292). DESNZ
  revised 2019 between publications, which may explain this. Confirm which
  release was used.

The scripts for steps 01–03 were written for an older folder layout and have
not been run since their paths were updated. Joining steps 01–03 into one
script that writes `app/data/fuel_poverty/` is the next step towards a fully
reproducible pipeline.
