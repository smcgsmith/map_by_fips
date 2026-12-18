# map_by_fips

R code for fast, flexible **county-level maps of the United States** from FIPS
codes, drawn with `ggplot2`. Adapted from the original `map_by_fips()` written by
Clay Hallman.

`map_by_fips_tidy()` supports:

- **Univariate choropleths** with a **continuous** colourbar or **discrete** bins
- **Log-scale** colour spacing
- **Bivariate maps** using `biscale`
- **Facility points** sized or coloured by a metric, alone or over a choropleth
- **Alaska, Hawaii and Puerto Rico insets** (or true positions)
- **Boundary vintages**: 2024 Census boundaries (Connecticut planning regions) or
  2016 (legacy Connecticut counties)
- Masking counties, picking states by name / abbreviation / FIPS, any projection
- Returns a **`ggplot2` object** you can keep editing

![Discrete map with insets](man/figures/discrete_insets.png)

---

## Installation

```r
# install.packages("remotes")
remotes::install_github("smcgsmith/map_by_fips")
library(mapbyfips)
```

Dependencies: `ggplot2`, `sf`, `scales`, `rlang`. For bivariate maps also
`biscale` and `cowplot`. The old `sp`-based data files are gone: boundaries now
ship as `sf` objects, so `sp`, `rgdal` and `maptools` are not needed.

### Sourcing without installing (old workflow)

`source()` still works, from a local clone or straight from GitHub. The script
finds the rest of the repo from wherever it was sourced:

```r
source("https://raw.githubusercontent.com/smcgsmith/map_by_fips/main/map_by_fips_tidy.R")
# or
source("~/code/map_by_fips/map_by_fips_tidy.R")
```

If you source a copy that lives somewhere else, point it at the repo with
`options(map_by_fips_base_path = "~/code/map_by_fips")` or
`options(map_by_fips_base_url = "https://raw.githubusercontent.com/smcgsmith/map_by_fips/main")`
(or the `MAP_BY_FIPS_BASE_PATH` / `MAP_BY_FIPS_BASE_URL` environment variables).
Packages are no longer installed automatically; you get a clear message
listing anything missing.

---

## Mapping one variable

The input needs a FIPS column and a value column. Columns named
`FIPS`/`GEOID`/`fips` and `value`/`val` are found automatically; otherwise the
first two columns are used, or name them with `fips.col` / `value.col`. FIPS can
be numbers or strings, with or without leading zeros.

```r
library(tibble)
data <- tibble(
  FIPS  = c("01001", "01003", "01005"),
  value = c(0.001, 0.02, 0.15)
)

# Continuous colourbar on a log scale
p <- map_by_fips_tidy(
  data.to.map        = data,
  log_scale          = TRUE,
  color.break.type   = "values",
  color.break.values = log_breaks(data$value, n = 6, min_val = 0.001, digits = 2),
  color.break.digits = 6,
  color.sequence     = c("white", "darkred"),
  county.border.col  = NA
)

# Discrete bins with a "No data" legend key
p <- map_by_fips_tidy(
  data,
  discrete_scale     = TRUE,
  color.break.type   = "values",
  color.break.values = c(0, 0.01, 0.05, 0.2),
  color.break.digits = 2,
  missing.include    = TRUE,
  color.sequence     = c("#fff7ec", "#7f0000")
)

p + ggplot2::labs(title = "My map")   # still a ggplot
```

Bins that no county falls into are left out of a discrete legend. Use
`drop.empty.bins = FALSE` to keep every bin, e.g. so several maps share one
legend. `missing.include = TRUE` adds the `na.label` key on continuous maps too.

### Breaks

| `color.break.type` | `color.break.values` means |
|---|---|
| `"quantiles"` (default) | probabilities, e.g. `seq(0, 1, 0.1)` |
| `"values"` | the break values themselves |
| `"range"` | `c(n, min, max)`: `n` evenly spaced breaks |

Breaks are rounded to `color.break.digits` decimals. Values outside the breaks
take the end colours rather than disappearing. `make_breaks()` and
`log_breaks()` help build break vectors. Use `labels =` (a vector or a
function of the breaks) for custom legend labels.

## Regions, insets, vintages and projections

```r
# Selected states: names, abbreviations or FIPS codes
map_by_fips_tidy(data, state.to.plot = c("Alabama", "GA", "12"))

# Whole country with Alaska / Hawaii / Puerto Rico as insets
map_by_fips_tidy(data, continental.us = FALSE)

# ... or in their true positions
map_by_fips_tidy(data, continental.us = FALSE, shift.noncontinental = FALSE)

# Data that use Connecticut's legacy counties (e.g. NASS Census of Ag)
map_by_fips_tidy(data, vintage = "2016")

# Any projection sf understands (EPSG code, PROJ string, WKT)
map_by_fips_tidy(data, proj.info = 5070)
```

`vintage = "2024"` (default) uses Connecticut's nine planning regions
(09110-09190); `"2016"` uses the eight legacy counties (09001-09015). FIPS codes
that do not match the chosen vintage trigger a warning that says which vintage
they need.

`mask.fips` blanks out counties and fills them with `mask.color`.

## Facilities

```r
facs <- data.frame(
  lat    = c(40.6, 29.8, 61.2),
  lon    = c(-105.1, -95.4, -149.9),
  metric = c(10, 50, 30)
)

# Points sized by metric
map_by_fips_tidy(NULL, facilities = facs, continental.us = FALSE)

# Coloured points over a choropleth
map_by_fips_tidy(data, facilities = facs, facility.scale = "color",
                 facility.legend.title = "Capacity")
```

The original 4-column input (`FIPS, slat, slon, metric` passed as `data.to.map`)
still works and also fills the counties that contain a facility.

## Bivariate mapping

```r
library(biscale)
df <- tibble(
  FIPS   = c(1001, 1003, 1005),
  risk   = c(0.02, 0.15, 0.40),
  impact = c(0.5, 2.3, 4.8)
)

biv_data <- bi_class(df, x = risk, y = impact, style = "fisher", dim = 4)[, c("FIPS", "bi_class")]
break_vals <- bi_class_breaks(df, x = risk, y = impact, style = "fisher", dim = 4, split = TRUE)

p <- map_by_fips_tidy(
  data.to.map        = biv_data,
  bivariate          = TRUE,
  pal                = "BlueOr",
  dim                = 4,
  bi_break_values    = break_vals,
  xlab               = "Risk (X)",
  ylab               = "Impact (Y)",
  bi.legend.position = c(0, 0, 0.3, 0.3),   # x, y, width, height
  county.border.col  = NA
)
```

Use `bi.legend = FALSE` to get the map alone and place the legend yourself.

## Using the boundaries directly

```r
co <- county_map_data("county", state.to.plot = "CO")   # projected sf object
ggplot2::ggplot(co) + ggplot2::geom_sf()
```

## Updating the boundary data

`data-raw/build_boundaries.R` downloads the Census cartographic boundary files
and writes `inst/extdata/boundaries_<year>.rds`. To add a newer vintage, add it
to `vintages` in that script and to `map_by_fips_vintages()`.
