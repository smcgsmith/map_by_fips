# ------------------------------------------------------------------
# Boundary data and geometry helpers
#
# County and state outlines ship as sf objects (NAD83 lon/lat) in
# inst/extdata/boundaries_<vintage>.rds, built by data-raw/build_boundaries.R.
# ------------------------------------------------------------------

.mbf_default_proj <- paste(
  "+proj=aea +lat_1=29.5 +lat_2=45.5 +lat_0=37.5 +lon_0=-96",
  "+x_0=0 +y_0=0 +datum=NAD83 +units=km +no_defs"
)

.mbf_cache <- new.env(parent = emptyenv())

#' Boundary vintages shipped with the package
#'
#' `"2024"` uses the Census Bureau's 2024 cartographic boundaries, in which
#' Connecticut is divided into nine planning regions (FIPS 09110-09190).
#' `"2016"` keeps Connecticut's eight legacy counties (09001-09015), which
#' many older and agricultural data sets (e.g. the NASS Census of
#' Agriculture) still use.
#'
#' @return Character vector of available vintages, newest first.
#' @export
map_by_fips_vintages <- function() {
  c("2024", "2016")
}

# Where are the .rds files? Installed package -> system.file(); sourced
# from a clone or URL -> the base recorded by map_by_fips_tidy.R.
.mbf_data_location <- function(file) {
  if (identical(environmentName(topenv(environment(.mbf_data_location))), "mapbyfips")) {
    path <- system.file("extdata", file, package = "mapbyfips")
    if (nzchar(path)) return(list(type = "path", where = path))
  }
  base <- getOption("map_by_fips.base", list(type = "path", base = "."))
  rel <- paste0("inst/extdata/", file)
  if (identical(base$type, "url")) {
    return(list(type = "url", where = paste0(sub("/$", "", base$base), "/", rel)))
  }
  path <- file.path(base$base, rel)
  if (!file.exists(path)) {
    stop("map_by_fips: could not find ", path, ". Install the package with ",
         "remotes::install_github(\"smcgsmith/map_by_fips\"), or set ",
         "options(map_by_fips_base_path = \"<path to your clone>\") before sourcing.",
         call. = FALSE)
  }
  list(type = "path", where = path)
}

.mbf_boundaries <- function(vintage = map_by_fips_vintages()[1]) {
  vintage <- as.character(vintage)
  if (length(vintage) != 1 || !vintage %in% map_by_fips_vintages()) {
    stop("`vintage` must be one of ", paste(map_by_fips_vintages(), collapse = ", "),
         "; got ", paste(vintage, collapse = ", "), ".", call. = FALSE)
  }
  key <- paste0("boundaries_", vintage)
  if (is.null(.mbf_cache[[key]])) {
    loc <- .mbf_data_location(paste0(key, ".rds"))
    path <- loc$where
    if (identical(loc$type, "url")) {
      path <- tempfile(fileext = ".rds")
      utils::download.file(loc$where, path, mode = "wb", quiet = TRUE)
    }
    .mbf_cache[[key]] <- readRDS(path)
  }
  .mbf_cache[[key]]
}

#' County or state boundaries as an sf object
#'
#' The same projected, filtered (and, if requested, inset) geometry that
#' [map_by_fips_tidy()] draws, for building your own maps or joining data.
#'
#' @param level `"county"` or `"state"`.
#' @inheritParams map_by_fips_tidy
#' @return An sf object with columns `GEOID`, `NAME`, `STATEFP`, `STUSPS`,
#'   `STATE_NAME`, `region` and `geometry`.
#' @export
#' @examples
#' co <- county_map_data(state.to.plot = "CO")
#' head(co)
county_map_data <- function(level = c("county", "state"),
                            vintage = map_by_fips_vintages()[1],
                            state.to.plot = ".",
                            continental.us = TRUE,
                            shift.noncontinental = TRUE,
                            proj.info = .mbf_default_proj) {
  level <- match.arg(level)
  geo <- .mbf_geometry(vintage, state.to.plot, continental.us,
                       shift.noncontinental, proj.info)
  geo[[level]]
}

# Filter, project and (optionally) inset counties and states. Returns
# list(county, state, crs, layout, frame) so points can follow the same path.
.mbf_geometry <- function(vintage, state.to.plot, continental.us,
                          shift.noncontinental, proj.info) {
  bnd <- .mbf_boundaries(vintage)
  crs <- sf::st_crs(proj.info)
  if (is.na(crs)) stop("`proj.info` is not a valid CRS: ", format(proj.info), call. = FALSE)

  county <- bnd$county
  state  <- bnd$state

  if (!is.null(state.to.plot) && !all(state.to.plot == ".")) {
    fp <- .mbf_match_states(state.to.plot, state)
    county <- county[county$STATEFP %in% fp, ]
    state  <- state[state$STATEFP %in% fp, ]
    # Naming AK/HI/PR explicitly means "draw them".
    if (any(state$region != "lower48")) continental.us <- FALSE
  }
  if (isTRUE(continental.us)) {
    county <- county[county$region == "lower48", ]
    state  <- state[state$region == "lower48", ]
  }

  regions <- unique(state$region)
  inset <- isTRUE(shift.noncontinental) && !isTRUE(sf::st_is_longlat(crs)) &&
    "lower48" %in% regions && any(regions != "lower48")
  frame <- if (inset) .mbf_inset_frame(bnd, crs) else NULL

  list(
    county = .mbf_place(county, county$region, crs, frame),
    state  = .mbf_place(state, state$region, crs, frame),
    crs = crs,
    frame = frame
  )
}

# Accept full names, USPS abbreviations or 2-digit FIPS codes.
.mbf_match_states <- function(x, states) {
  x <- trimws(as.character(x))
  is_num <- grepl("^[0-9]{1,2}$", x)
  hit <- rep(NA_character_, length(x))
  hit[is_num] <- sprintf("%02d", as.integer(x[is_num]))
  hit[!hit %in% states$STATEFP] <- NA
  miss <- is.na(hit)
  hit[miss] <- states$STATEFP[match(toupper(x[miss]), toupper(states$STUSPS))]
  miss <- is.na(hit)
  hit[miss] <- states$STATEFP[match(tolower(x[miss]), tolower(states$STATE_NAME))]
  if (anyNA(hit)) {
    stop("Unknown state(s) in `state.to.plot`: ", paste(x[is.na(hit)], collapse = ", "),
         ". Use names (\"Colorado\"), abbreviations (\"CO\") or FIPS codes (\"08\").",
         call. = FALSE)
  }
  unique(hit)
}

# ------------------------------------------------------------------
# Alaska / Hawaii / Puerto Rico insets
#
# Each is drawn in its own Albers projection, scaled, and moved under the
# lower 48 (Census-style national map). Placement is a fraction of the
# lower-48 bounding box, so it follows any projected `proj.info`.
# ------------------------------------------------------------------
.mbf_inset_spec <- list(
  AK = list(aea = c(lat_1 = 55, lat_2 = 65, lat_0 = 50, lon_0 = -154),
            scale = 0.35, at = c(x = 0.00, y = -0.04)),
  HI = list(aea = c(lat_1 = 8, lat_2 = 18, lat_0 = 13, lon_0 = -157),
            scale = 1.00, at = c(x = 0.24, y = -0.02)),
  PR = list(aea = c(lat_1 = 8, lat_2 = 18, lat_0 = 13, lon_0 = -66),
            scale = 1.00, at = c(x = 0.86, y = -0.02))
)

.mbf_region_crs <- function(r, crs) {
  a <- .mbf_inset_spec[[r]]$aea
  units <- crs$units
  if (is.null(units) || is.na(units)) units <- "m"
  sf::st_crs(sprintf(
    "+proj=aea +lat_1=%s +lat_2=%s +lat_0=%s +lon_0=%s +x_0=0 +y_0=0 +datum=NAD83 +units=%s +no_defs",
    a[["lat_1"]], a[["lat_2"]], a[["lat_0"]], a[["lon_0"]], units))
}

.mbf_inset_frame <- function(bnd, crs) {
  key <- paste0("frame_", bnd$vintage, "_", crs$wkt)
  if (!is.null(.mbf_cache[[key]])) return(.mbf_cache[[key]])
  st <- bnd$state
  frame <- list(lower48 = sf::st_bbox(sf::st_transform(st[st$region == "lower48", ], crs)))
  for (r in names(.mbf_inset_spec)) {
    frame[[r]] <- sf::st_bbox(sf::st_transform(st[st$region == r, ], .mbf_region_crs(r, crs)))
  }
  .mbf_cache[[key]] <- frame
  frame
}

# Project `x` (sf in lon/lat) to `crs`; with a frame, move AK/HI/PR rows
# into their inset positions.
.mbf_place <- function(x, region, crs, frame = NULL) {
  out <- sf::st_transform(x, crs)
  if (is.null(frame) || nrow(x) == 0) return(out)
  geom <- sf::st_geometry(out)
  l48 <- frame$lower48
  w <- l48[["xmax"]] - l48[["xmin"]]
  h <- l48[["ymax"]] - l48[["ymin"]]
  for (r in intersect(names(.mbf_inset_spec), unique(region))) {
    idx <- which(region == r)
    spec <- .mbf_inset_spec[[r]]
    rb <- frame[[r]]
    g <- sf::st_geometry(sf::st_transform(x[idx, ], .mbf_region_crs(r, crs)))
    g <- sf::st_set_crs(g, NA)
    origin <- c(rb[["xmin"]], rb[["ymin"]])
    target <- c(l48[["xmin"]] + spec$at[["x"]] * w,
                l48[["ymin"]] + spec$at[["y"]] * h)
    g <- (g - origin) * spec$scale + target
    geom[idx] <- sf::st_set_crs(g, crs)
  }
  sf::st_set_geometry(out, geom)
}

# Region of points from lon/lat alone (for facility points).
.mbf_point_region <- function(lon, lat) {
  out <- rep("lower48", length(lon))
  out[(lon < -129 & lat > 50) | lon > 170] <- "AK"
  out[lon < -150 & lat > 15 & lat < 30] <- "HI"
  out[lon > -68 & lon < -64.5 & lat > 17 & lat < 19] <- "PR"
  out
}
