#' Map U.S. counties by FIPS code with ggplot2
#'
#' Draws a county choropleth (continuous or discrete colours, optional log
#' scale), a bivariate map (via \pkg{biscale}), and/or facility points
#' scaled by size or colour. Returns a ggplot object you can keep editing.
#'
#' @section Input modes:
#' * **Univariate:** `data.to.map` has a FIPS column and a value column
#'   (by name - `FIPS`/`GEOID`/`fips` and `value`/`val` - or else the first two
#'   columns).
#' * **Bivariate:** `bivariate = TRUE` and a `bi_class` column (e.g. from
#'   [biscale::bi_class()]).
#' * **Facilities:** pass a points table to `facilities` (lat, lon, metric),
#'   on its own or on top of a choropleth. For backward compatibility, a
#'   `data.to.map` with 4+ columns (FIPS, lat, lon, metric) and no value
#'   column is treated as a facilities table.
#'
#' @param data.to.map Data frame of county data (see *Input modes*). May be
#'   `NULL` when only `facilities` are drawn.
#' @param state.border.col,state.border.width Colour and line width of state
#'   borders. Use `NA` to hide.
#' @param county.border.col,county.border.width Colour and line width of
#'   county borders. Use `NA` to hide.
#' @param state.to.plot `"."` for all states, or a vector of state names,
#'   USPS abbreviations or 2-digit FIPS codes (mixed is fine).
#' @param continental.us If `TRUE` (default) draw only the lower 48 + DC.
#'   If `FALSE`, also draw Alaska, Hawaii and Puerto Rico.
#' @param shift.noncontinental When Alaska/Hawaii/Puerto Rico are drawn with
#'   the lower 48, move and scale them into insets under it (default `TRUE`);
#'   `FALSE` draws them in their true positions.
#' @param missing.include Add a legend key for counties with no data,
#'   labelled `na.label` and filled with `na_color`. Works with discrete and
#'   continuous scales; the key appears only when some drawn, unmasked
#'   county has no data.
#' @param color.break.type How breaks are chosen: `"quantiles"` (probs in
#'   `color.break.values`), `"values"` (the break values themselves) or
#'   `"range"` (`color.break.values = c(n, min, max)`: `n` even breaks).
#' @param color.break.values See `color.break.type`.
#' @param color.break.digits Breaks are rounded to this many decimals.
#' @param color.sequence Colours interpolated across the breaks.
#' @param na_color Fill for counties with no data.
#' @param legend.title Legend title.
#' @param mask.fips FIPS codes of counties to blank out and fill with
#'   `mask.color` (e.g. counties excluded from a study).
#' @param mask.color Fill for masked counties.
#' @param bivariate Draw a bivariate map from a `bi_class` column.
#' @param pal,dim,flip_axes,rotate_pal Bivariate palette options passed to
#'   [biscale::bi_scale_fill()] and [biscale::bi_legend()].
#' @param bi_break_values Optional break labels for the bivariate legend,
#'   e.g. from `biscale::bi_class_breaks(..., split = TRUE)`.
#' @param xlab,ylab Bivariate legend axis labels.
#' @param proj.info Map projection: anything [sf::st_crs()] accepts (PROJ
#'   string, EPSG code such as `5070`, WKT). Default is a km-based Albers
#'   equal-area projection for the lower 48.
#' @param log_scale Continuous scale only: space colours on a log10 scale
#'   (labels stay on the original scale). Values `<= 0` show as `na_color`.
#' @param discrete_scale If `TRUE`, colour counties by bins between breaks
#'   with a stepped legend; if `FALSE` (default), a continuous colourbar.
#' @param drop.empty.bins Discrete scale only. If `TRUE` (default), bins
#'   that no county falls into are left out of the legend. Set `FALSE` to
#'   keep every bin, with its colour, e.g. so several maps share one legend.
#' @param facility.scale Map facility `metric` to point `"size"` or `"color"`.
#' @param vintage Boundary year, one of [map_by_fips_vintages()]. `"2024"`
#'   (default) uses Connecticut planning regions; `"2016"` uses the legacy
#'   Connecticut counties.
#' @param fips.col,value.col Column names to use instead of guessing.
#' @param facilities Optional data frame of points with latitude, longitude
#'   and metric columns (named `lat`/`latitude`/`slat`, `lon`/`long`/
#'   `longitude`/`slon`, `metric`/`value`, or else columns 1-3).
#' @param labels Optional legend labels: a character vector (one per bin for
#'   discrete scales, one per break for continuous) or a function of the
#'   break values.
#' @param na.label Legend label for missing data (`missing.include = TRUE`).
#' @param facility.fill,facility.alpha,facility.size,facility.size.range
#'   Facility point styling. `facility.size` is used when
#'   `facility.scale = "color"`; `facility.size.range` when `"size"`.
#' @param facility.legend.title Legend title for facility points.
#' @param facility.county.fill Legacy facilities mode only: fill for
#'   counties that contain a facility (`NA` to skip).
#' @param bi.legend If `FALSE`, return the bivariate map without the legend
#'   (build it yourself with [biscale::bi_legend()]).
#' @param bi.legend.position Bivariate legend placement as
#'   `c(x, y, width, height)` in fractions of the figure.
#' @param bi.legend.size Bivariate legend text size.
#'
#' @return A ggplot object (for bivariate maps with a legend, a cowplot
#'   drawing, which is also a ggplot).
#' @export
#' @examples
#' d <- data.frame(FIPS = c("08069", "08013", "08031"), value = c(3, 10, 40))
#' map_by_fips_tidy(d, state.to.plot = "CO", color.break.type = "values",
#'                  color.break.values = c(0, 10, 20, 40), discrete_scale = TRUE)
map_by_fips_tidy <- function(
    data.to.map,
    state.border.col = "black",
    state.border.width = 0.75,
    county.border.col = "black",
    county.border.width = 0.5,
    state.to.plot = ".",
    continental.us = TRUE,
    missing.include = FALSE,
    color.break.type = "quantiles",
    color.break.values = seq(0, 1, by = 0.1),
    color.break.digits = 0,
    color.sequence = c("blue", "green", "yellow", "red"),
    na_color = "white",
    legend.title = "Value",
    mask.fips = NA,
    mask.color = "black",
    bivariate = FALSE,
    pal = "DkViolet",
    flip_axes = FALSE,
    rotate_pal = FALSE,
    dim = 3,
    bi_break_values = NA,
    xlab = "X Axis",
    ylab = "Y Axis",
    proj.info = .mbf_default_proj,
    log_scale = FALSE,
    discrete_scale = FALSE,
    drop.empty.bins = TRUE,
    facility.scale = c("size", "color"),
    vintage = map_by_fips_vintages()[1],
    shift.noncontinental = TRUE,
    fips.col = NULL,
    value.col = NULL,
    facilities = NULL,
    labels = NULL,
    na.label = "No data",
    facility.fill = "yellow3",
    facility.alpha = NULL,
    facility.size = 3,
    facility.size.range = c(2, 12),
    facility.county.fill = color.sequence[1],
    facility.legend.title = legend.title,
    bi.legend = TRUE,
    bi.legend.position = c(0, 0, 0.3, 0.3),
    bi.legend.size = 14
) {
  facility.scale <- match.arg(facility.scale)
  vintage <- as.character(vintage)

  geo <- .mbf_geometry(vintage, state.to.plot, continental.us,
                       shift.noncontinental, proj.info)
  county_sf <- geo$county
  state_sf  <- geo$state
  all_geoid <- .mbf_boundaries(vintage)$county$GEOID

  # ---------------------------------------------------------------
  # Legacy facilities mode: data.to.map = FIPS, lat, lon, metric
  # ---------------------------------------------------------------
  legacy_facilities <- !is.null(data.to.map) && is.null(facilities) && !bivariate &&
    is.null(value.col) && ncol(data.to.map) >= 4 &&
    !any(tolower(names(data.to.map)) %in% c("value", "val"))
  if (legacy_facilities) {
    facilities <- as.data.frame(data.to.map)[, 2:4]
    names(facilities) <- c("lat", "lon", "metric")
    fac_fips <- fips5(as.data.frame(data.to.map)[[1]])
    county_sf$has_facility <- county_sf$GEOID %in% fac_fips
    data.to.map <- NULL
  }

  p <- ggplot2::ggplot()

  # ---------------------------------------------------------------
  # County layer
  # ---------------------------------------------------------------
  if (is.null(data.to.map)) {
    fill_layer <- if (legacy_facilities && !is.na(facility.county.fill)) {
      list(
        ggplot2::geom_sf(data = county_sf,
                         ggplot2::aes(fill = .data$has_facility),
                         color = county.border.col, linewidth = county.border.width,
                         show.legend = FALSE),
        ggplot2::scale_fill_manual(values = c(`TRUE` = facility.county.fill, `FALSE` = na_color))
      )
    } else {
      ggplot2::geom_sf(data = county_sf, fill = na_color,
                       color = county.border.col, linewidth = county.border.width)
    }
    p <- p + fill_layer
  } else {
    data.to.map <- as.data.frame(data.to.map)
    f_col <- .mbf_col(data.to.map, fips.col, c("FIPS", "GEOID", "fips", "county_fips"), 1, "FIPS")
    v_default <- if (bivariate) "bi_class" else c("value", "val")
    v_col <- .mbf_col(data.to.map, value.col, v_default,
                      if (bivariate) NULL else setdiff(seq_along(data.to.map), match(f_col, names(data.to.map)))[1],
                      if (bivariate) "bi_class" else "value")

    d <- data.frame(GEOID = fips5(data.to.map[[f_col]]), val = data.to.map[[v_col]],
                    stringsAsFactors = FALSE)
    d <- d[!is.na(d$GEOID), , drop = FALSE]
    .mbf_check_join(d$GEOID, all_geoid, vintage)

    county_sf$val <- d$val[match(county_sf$GEOID, d$GEOID)]

    masked <- rep(FALSE, nrow(county_sf))
    if (length(mask.fips) && !all(is.na(mask.fips))) {
      masked <- county_sf$GEOID %in% fips5(mask.fips[!is.na(mask.fips)])
      county_sf$val[masked] <- NA
    }
    county_sf$masked <- masked

    p <- if (bivariate) {
      .mbf_bivariate_layer(p, county_sf, pal, dim, flip_axes, rotate_pal,
                           na_color, county.border.col, county.border.width)
    } else {
      .mbf_univariate_layer(p, county_sf, color.break.type, color.break.values,
                            color.break.digits, color.sequence, na_color,
                            legend.title, log_scale, discrete_scale, labels,
                            missing.include, na.label, drop.empty.bins,
                            county.border.col, county.border.width)
    }

    if (any(masked)) {
      p <- p + ggplot2::geom_sf(data = county_sf[masked, ], fill = mask.color,
                                color = county.border.col, linewidth = county.border.width,
                                inherit.aes = FALSE)
    }
  }

  # ---------------------------------------------------------------
  # State borders, facilities, theme
  # ---------------------------------------------------------------
  p <- p + ggplot2::geom_sf(data = state_sf, fill = NA, color = state.border.col,
                            linewidth = state.border.width, inherit.aes = FALSE)

  if (!is.null(facilities)) {
    p <- .mbf_facility_layer(p, facilities, geo, facility.scale, color.sequence,
                             facility.legend.title, facility.fill, facility.alpha,
                             facility.size, facility.size.range)
  }

  # Frame the map on the drawn states so stray points do not widen it.
  bb <- sf::st_bbox(state_sf)
  p <- p +
    ggplot2::coord_sf(crs = geo$crs, datum = NA,
                      xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")]) +
    ggplot2::theme_void() +
    ggplot2::theme(legend.position = "right",
                   legend.text = ggplot2::element_text(size = 12))

  if (bivariate && !is.null(data.to.map) && isTRUE(bi.legend)) {
    p <- .mbf_add_bi_legend(p, pal, dim, xlab, ylab, flip_axes, rotate_pal,
                            bi_break_values, bi.legend.position, bi.legend.size)
  }
  p
}

#' @rdname map_by_fips_tidy
#' @param ... Arguments passed to `map_by_fips_tidy()`.
#' @export
map_by_fips <- function(...) map_by_fips_tidy(...)

# ------------------------------------------------------------------
# Univariate (continuous or discrete)
# ------------------------------------------------------------------
.mbf_breaks <- function(val, type, values, digits, log_scale) {
  type <- match.arg(type, c("quantiles", "values", "range", "equal", "seq"))
  br <- switch(type,
    quantiles = stats::quantile(val, probs = values, na.rm = TRUE, names = FALSE),
    values    = values,
    {
      if (length(values) != 3) {
        stop("color.break.type = \"range\" needs color.break.values = c(n, min, max).",
             call. = FALSE)
      }
      seq(values[2], values[3], length.out = values[1])
    }
  )
  br <- as.numeric(br)
  if (!length(br) || all(is.na(br))) {
    stop("No values to compute breaks from: none of the mapped counties have data. ",
         "Check `state.to.plot` / `continental.us`, or give breaks with ",
         "color.break.type = \"values\".", call. = FALSE)
  }
  rounded <- sort(unique(round(br, digits)))
  if (length(rounded) < 2 && length(unique(br)) >= 2) {
    message("map_by_fips: rounding breaks to ", digits, " decimal(s) leaves fewer than two; ",
            "using 3 significant digits instead (set `color.break.digits`).")
    rounded <- sort(unique(signif(br, 3)))
  }
  br <- rounded
  if (log_scale && any(br <= 0)) {
    message("map_by_fips: dropping break(s) <= 0 for the log scale: ",
            paste(br[br <= 0], collapse = ", "))
    br <- br[br > 0]
  }
  if (length(br) < 2) {
    stop("Need at least two distinct breaks after rounding to ", digits,
         " digit(s); got ", paste(br, collapse = ", "),
         ". Increase `color.break.digits` or change the breaks.", call. = FALSE)
  }
  br
}

.mbf_format <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
}

.mbf_univariate_layer <- function(p, county_sf, break_type, break_values, digits,
                                  color.sequence, na_color, legend.title,
                                  log_scale, discrete_scale, labels,
                                  missing.include, na.label, drop.empty.bins,
                                  border_col, border_width) {
  val <- county_sf$val
  if (!is.numeric(val)) {
    stop("The value column must be numeric for a univariate map (use bivariate = TRUE ",
         "for bi_class).", call. = FALSE)
  }
  br <- .mbf_breaks(val, break_type, break_values, digits, log_scale && !discrete_scale)
  # Masked counties are redrawn on top, so their NAs are not "no data".
  unmasked <- if (is.null(county_sf$masked)) TRUE else !county_sf$masked

  if (discrete_scale) {
    n_bins <- length(br) - 1
    bin_labels <- if (is.function(labels)) labels(br) else labels
    if (is.null(bin_labels)) {
      b <- .mbf_format(br)
      dash <- if (isTRUE(l10n_info()[["UTF-8"]])) " \u2013 " else " - "
      bin_labels <- paste0(b[-length(b)], dash, b[-1])
    }
    if (length(bin_labels) != n_bins) {
      stop("`labels` must have one entry per bin (", n_bins, ").", call. = FALSE)
    }
    # Values outside the breaks go to the end bins rather than vanishing.
    clamped <- pmin(pmax(val, br[1]), br[length(br)])
    county_sf$bin <- cut(clamped, br, labels = bin_labels, include.lowest = TRUE)
    cols <- stats::setNames(grDevices::colorRampPalette(color.sequence)(n_bins), bin_labels)

    keep_all <- !isTRUE(drop.empty.bins)
    show_na <- isTRUE(missing.include) && any(is.na(county_sf$bin) & unmasked)

    # ggplot2 >= 3.5 draws a key swatch only for levels present in the layer
    # unless show.legend = TRUE; without it, kept empty bins get a blank key.
    p +
      ggplot2::geom_sf(data = county_sf, ggplot2::aes(fill = .data$bin),
                       color = border_col, linewidth = border_width,
                       show.legend = if (keep_all) TRUE else NA) +
      ggplot2::scale_fill_manual(
        values = cols, drop = !keep_all, na.value = na_color,
        na.translate = show_na,
        labels = function(x) ifelse(is.na(x), na.label, x),
        name = legend.title,
        guide = ggplot2::guide_legend(reverse = TRUE)
      )
  } else {
    plot_val <- val
    br_mapped <- br
    if (log_scale) {
      plot_val <- ifelse(!is.na(val) & val > 0, log10(val), NA)
      br_mapped <- log10(br)
    }
    county_sf$val_plot <- plot_val
    lab <- if (is.function(labels)) labels(br) else if (is.null(labels)) .mbf_format(br) else labels
    if (length(lab) != length(br)) {
      stop("`labels` must have one entry per break (", length(br), ").", call. = FALSE)
    }

    p <- p +
      ggplot2::geom_sf(data = county_sf, ggplot2::aes(fill = .data$val_plot),
                       color = border_col, linewidth = border_width) +
      ggplot2::scale_fill_gradientn(
        colors = grDevices::colorRampPalette(color.sequence)(length(br)),
        values = scales::rescale(br_mapped),
        breaks = br_mapped, labels = lab,
        limits = range(br_mapped),
        oob = scales::oob_squish,
        na.value = na_color,
        name = legend.title,
        guide = ggplot2::guide_colorbar(order = 1)
      )

    # A colourbar cannot hold an NA key, so missing counties are redrawn as
    # their own layer and keyed through the otherwise unused linetype scale.
    missing <- is.na(plot_val) & unmasked
    if (isTRUE(missing.include) && any(missing)) {
      county_sf$na_key <- na.label
      p <- p +
        ggplot2::geom_sf(data = county_sf[missing, ],
                         ggplot2::aes(linetype = .data$na_key),
                         fill = na_color, color = border_col,
                         linewidth = border_width, inherit.aes = FALSE) +
        ggplot2::scale_linetype_manual(
          values = "solid", name = NULL,
          guide = ggplot2::guide_legend(order = 2, override.aes = list(
            fill = na_color, color = border_col, linewidth = border_width))
        )
    }
    p
  }
}

# ------------------------------------------------------------------
# Bivariate
# ------------------------------------------------------------------
.mbf_bivariate_layer <- function(p, county_sf, pal, dim, flip_axes, rotate_pal,
                                 na_color, border_col, border_width) {
  .mbf_need("biscale", "for bivariate maps")
  county_sf$bi_class <- as.character(county_sf$val)
  p +
    ggplot2::geom_sf(data = county_sf, ggplot2::aes(fill = .data$bi_class),
                     color = border_col, linewidth = border_width, show.legend = FALSE) +
    biscale::bi_scale_fill(pal = pal, dim = dim, flip_axes = flip_axes,
                           rotate_pal = rotate_pal, na.value = na_color)
}

.mbf_add_bi_legend <- function(p, pal, dim, xlab, ylab, flip_axes, rotate_pal,
                               bi_break_values, position, size) {
  .mbf_need("cowplot", "to place the bivariate legend (or use bi.legend = FALSE)")
  brk <- if (length(bi_break_values) == 1 && is.na(bi_break_values)) NULL else bi_break_values
  legend <- biscale::bi_legend(pal = pal, dim = dim, xlab = xlab, ylab = ylab,
                               size = size, flip_axes = flip_axes,
                               rotate_pal = rotate_pal, arrows = FALSE, breaks = brk)
  cowplot::ggdraw() +
    cowplot::draw_plot(p, 0, 0, 1, 1) +
    cowplot::draw_plot(legend, position[1], position[2], position[3], position[4])
}

# ------------------------------------------------------------------
# Facility points
# ------------------------------------------------------------------
.mbf_facility_layer <- function(p, facilities, geo, facility.scale, color.sequence,
                                legend.title, fill, alpha, size, size.range) {
  facilities <- as.data.frame(facilities)
  lat_c <- .mbf_col(facilities, NULL, c("lat", "latitude", "slat", "y"), 1, "latitude")
  lon_c <- .mbf_col(facilities, NULL, c("lon", "long", "longitude", "slon", "lng", "x"), 2, "longitude")
  met_c <- .mbf_col(facilities, NULL, c("metric", "value", "val"), 3, "metric")

  fac <- data.frame(lat = as.numeric(facilities[[lat_c]]),
                    lon = as.numeric(facilities[[lon_c]]),
                    metric = facilities[[met_c]])
  fac <- fac[stats::complete.cases(fac), , drop = FALSE]
  if (!nrow(fac)) return(p)

  pts <- sf::st_as_sf(fac, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  pts <- sf::st_transform(pts, 4269)
  region <- .mbf_point_region(fac$lon, fac$lat)
  pts <- .mbf_place(pts, region, geo$crs, geo$frame)

  if (facility.scale == "color") {
    p +
      ggplot2::geom_sf(data = pts, ggplot2::aes(color = .data$metric),
                       size = size, alpha = if (is.null(alpha)) 0.8 else alpha,
                       inherit.aes = FALSE) +
      ggplot2::scale_color_gradientn(
        colors = grDevices::colorRampPalette(color.sequence)(256), name = legend.title)
  } else {
    p +
      ggplot2::geom_sf(data = pts, ggplot2::aes(size = .data$metric),
                       fill = fill, color = "black", shape = 21,
                       alpha = if (is.null(alpha)) 0.7 else alpha,
                       inherit.aes = FALSE) +
      ggplot2::scale_size_continuous(range = size.range, name = legend.title)
  }
}
