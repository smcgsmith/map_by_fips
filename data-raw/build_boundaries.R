# ============================================================
# data-raw/build_boundaries.R
#
# Developer-only script that converts U.S. Census cartographic boundary
# files into the plain lon/lat data frames shipped in inst/extdata/.
#
# Output: one .rds per vintage holding sf objects in NAD83 lon/lat.
# The 2016 vintage is rebuilt from the legacy sp objects in git history,
# so sp is needed here only; the package itself never touches sp.
#
# Run from the repository root:
#   Rscript data-raw/build_boundaries.R            # every vintage
#   Rscript data-raw/build_boundaries.R 2024       # one vintage
#
# To add a vintage, add an entry to `vintages` below. The Census Bureau
# publishes cartographic boundary files at
#   https://www2.census.gov/geo/tiger/GENZ<year>/shp/cb_<year>_us_<layer>_5m.zip
# ============================================================

suppressPackageStartupMessages(library(sf))

sf::sf_use_s2(FALSE)

out_dir <- file.path("inst", "extdata")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


# Territories other than Puerto Rico are dropped.
keep_statefp <- c(sprintf("%02d", c(1:56)), "72")

region_of <- function(statefp) {
  ifelse(statefp == "02", "AK",
         ifelse(statefp == "15", "HI",
                ifelse(statefp == "72", "PR", "lower48")))
}

# ------------------------------------------------------------------
# Readers: each returns list(county = sf, state = sf) with columns
# GEOID, NAME, STATEFP and (state only) STUSPS.
# ------------------------------------------------------------------
download_cb <- function(year, layer) {
  name <- sprintf("cb_%s_us_%s_5m", year, layer)
  url  <- sprintf("https://www2.census.gov/geo/tiger/GENZ%s/shp/%s.zip", year, name)
  zip  <- file.path(tempdir(), paste0(name, ".zip"))
  if (!file.exists(zip)) utils::download.file(url, zip, mode = "wb", quiet = TRUE)
  dir <- file.path(tempdir(), name)
  utils::unzip(zip, exdir = dir)
  sf::st_read(dir, quiet = TRUE)
}

read_cb <- function(year) {
  county <- download_cb(year, "county")
  state  <- download_cb(year, "state")
  list(
    county = county[, c("GEOID", "NAME", "STATEFP")],
    state  = state[, c("GEOID", "NAME", "STATEFP", "STUSPS")]
  )
}

# The 2016 layer comes from the sp objects this repo used to ship
# (legacy Connecticut counties 09001-09015). They live in git history.
read_legacy_2016 <- function() {
  suppressPackageStartupMessages(library(sp))
  get_legacy <- function(file, object) {
    path <- file.path(tempdir(), basename(file))
    if (!file.exists(path)) {
      system2("git", c("show", paste0("c8ea563:", file)), stdout = path)
    }
    e <- new.env()
    load(path, envir = e)
    sf::st_as_sf(e[[object]])
  }
  county <- get_legacy("data/MAP_county_census2016_5m.RData", "county_boundary_2016_5m")
  state  <- get_legacy("data/MAP_state_census2016_5m.RData",  "state_boundary_2016_5m")
  list(
    county = county[, c("GEOID", "NAME", "STATEFP")],
    state  = state[, c("GEOID", "NAME", "STATEFP", "STUSPS")]
  )
}

vintages <- list(
  "2016" = read_legacy_2016,
  "2024" = function() read_cb(2024)
)

# ------------------------------------------------------------------
# Tidy one layer: NAD83 lon/lat, MULTIPOLYGON, sorted, standard columns.
# ------------------------------------------------------------------
tidy_layer <- function(x, st_lookup) {
  x <- sf::st_transform(x, 4269)
  x <- sf::st_cast(x, "MULTIPOLYGON", warn = FALSE)
  if (!"STUSPS" %in% names(x)) x <- merge(x, st_lookup[, c("STATEFP", "STUSPS")], by = "STATEFP")
  x <- merge(x, st_lookup[, c("STATEFP", "STATE_NAME")], by = "STATEFP")
  x$region <- region_of(x$STATEFP)
  x <- x[order(x$GEOID), c("GEOID", "NAME", "STATEFP", "STUSPS", "STATE_NAME", "region")]
  sf::st_geometry(x) <- "geometry"
  # Round to ~1 m so the file compresses well; far below 1:5m precision.
  sf::st_precision(x) <- 1e5
  x <- sf::st_set_precision(x, 1e5)
  x <- sf::st_cast(sf::st_make_valid(x), "MULTIPOLYGON", warn = FALSE)
  rownames(x) <- NULL
  x
}

build_vintage <- function(year) {
  message("Building ", year, " ...")
  layers <- vintages[[year]]()

  state  <- layers$state[layers$state$STATEFP %in% keep_statefp, ]
  county <- layers$county[layers$county$STATEFP %in% keep_statefp, ]

  st_lookup <- sf::st_drop_geometry(state)[, c("STATEFP", "NAME", "STUSPS")]
  names(st_lookup) <- c("STATEFP", "STATE_NAME", "STUSPS")

  out <- list(
    vintage = year,
    source  = sprintf("U.S. Census Bureau cartographic boundary files, %s, 1:5,000,000", year),
    county  = tidy_layer(county, st_lookup),
    state   = tidy_layer(state, st_lookup)
  )
  path <- file.path(out_dir, sprintf("boundaries_%s.rds", year))
  saveRDS(out, path, compress = "xz")
  message("  wrote ", path, " (", round(file.size(path) / 2^20, 1), " MB, ",
          nrow(out$county), " counties, ", nrow(out$state), " states)")
}

args <- commandArgs(trailingOnly = TRUE)
for (year in if (length(args)) args else names(vintages)) build_vintage(year)
