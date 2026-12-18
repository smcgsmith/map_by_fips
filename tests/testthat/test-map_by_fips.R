co_fips <- function(vintage = "2024") mapbyfips:::.mbf_boundaries(vintage)$county$GEOID

test_that("fips5 pads numbers and strings and flags junk", {
  expect_equal(fips5(c(1001, "1003", "01005", 1007.0)), c("01001", "01003", "01005", "01007"))
  expect_warning(out <- fips5(c("abc", "01001")), "not 1-5 digit")
  expect_equal(out, c(NA, "01001"))
})

test_that("both vintages load with the expected Connecticut codes", {
  expect_true(all(sprintf("09%03d", seq(110, 190, 10)) %in% co_fips("2024")))
  expect_true(all(sprintf("09%03d", seq(1, 15, 2)) %in% co_fips("2016")))
  expect_error(mapbyfips:::.mbf_boundaries("1999"), "vintage")
})

test_that("states can be selected by name, abbreviation or FIPS", {
  s <- county_map_data("state", state.to.plot = c("Colorado", "wy", "49"))
  expect_setequal(s$STUSPS, c("CO", "WY", "UT"))
  expect_error(county_map_data(state.to.plot = "Narnia"), "Unknown state")
})

test_that("continental.us and insets control AK/HI/PR", {
  l48 <- county_map_data("state")
  expect_false(any(l48$region != "lower48"))
  all_states <- county_map_data("state", continental.us = FALSE)
  expect_setequal(unique(all_states$region), c("lower48", "AK", "HI", "PR"))
  # Insets sit inside the lower-48 x-range; true positions do not.
  bb48 <- sf::st_bbox(all_states[all_states$region == "lower48", ])
  bbak <- sf::st_bbox(all_states[all_states$STUSPS == "AK", ])
  expect_gte(bbak[["xmin"]], bb48[["xmin"]] - 1)
  true_pos <- county_map_data("state", continental.us = FALSE, shift.noncontinental = FALSE)
  expect_lt(sf::st_bbox(true_pos[true_pos$STUSPS == "AK", ])[["xmin"]], bb48[["xmin"]])
})

test_that("default projection is the km-based Albers", {
  s <- county_map_data("state", state.to.plot = "CO")
  expect_equal(sf::st_crs(s)$units, "km")
})

test_that("continuous univariate map builds", {
  d <- data.frame(FIPS = as.integer(co_fips()), value = seq_along(co_fips()))
  p <- map_by_fips_tidy(d, county.border.col = NA)
  expect_s3_class(p, "ggplot")
  b <- ggplot2::ggplot_build(p)
  expect_true(any(vapply(b$plot$scales$scales, function(s) "fill" %in% s$aesthetics, logical(1))))
})

test_that("discrete scale bins values and can show missing data", {
  d <- data.frame(FIPS = c("08069", "08013", "08031"), value = c(1, 15, 40))
  p <- map_by_fips_tidy(d, state.to.plot = "CO", discrete_scale = TRUE,
                        color.break.type = "values", color.break.values = c(0, 10, 20, 50),
                        missing.include = TRUE)
  layer_data <- p$layers[[1]]$data
  expect_s3_class(layer_data$bin, "factor")
  expect_equal(nlevels(layer_data$bin), 3)
  expect_equal(as.character(layer_data$bin[layer_data$GEOID == "08031"]),
               levels(layer_data$bin)[3])
  expect_true(all(is.na(layer_data$bin[!layer_data$GEOID %in% d$FIPS])))
})

legend_labels <- function(p, aes = "fill") {
  b <- ggplot2::ggplot_build(p)
  s <- b$plot$scales$get_scales(aes)
  s$get_labels(s$get_breaks())
}

test_that("empty bins leave the legend unless drop.empty.bins = FALSE", {
  d <- data.frame(FIPS = c("08069", "08013", "08031", "08001", "08005", "08059"),
                  value = c(0.2, 1.2, 3.5, 10, 22, 51))
  args <- list(d, state.to.plot = "CO", discrete_scale = TRUE, color.break.digits = 1,
               color.break.type = "values",
               color.break.values = c(0.2, 1.2, 3.5, 10, 22, 35, 51))
  dropped <- legend_labels(do.call(map_by_fips_tidy, args))
  expect_length(dropped, 5)
  expect_false(any(grepl("^22", dropped)))

  p_all <- do.call(map_by_fips_tidy, c(args, drop.empty.bins = FALSE))
  expect_length(legend_labels(p_all), 6)
  # Kept empty bins still draw a swatch.
  expect_true(isTRUE(p_all$layers[[1]]$show.legend))
})

test_that("continuous maps can show a labelled missing-data key", {
  d <- data.frame(FIPS = c("08069", "08013"), value = c(1, 40))
  p <- map_by_fips_tidy(d, state.to.plot = "CO", missing.include = TRUE,
                        na.label = "None")
  expect_equal(legend_labels(p, "linetype"), "None")

  # No key when the only missing counties are masked.
  others <- setdiff(county_map_data(state.to.plot = "CO")$GEOID, d$FIPS)
  p2 <- map_by_fips_tidy(d, state.to.plot = "CO", missing.include = TRUE,
                         mask.fips = others)
  expect_null(ggplot2::ggplot_build(p2)$plot$scales$get_scales("linetype"))
})

test_that("log scale drops non-positive breaks and values", {
  d <- data.frame(FIPS = c("08069", "08013"), value = c(0, 100))
  expect_message(
    p <- map_by_fips_tidy(d, state.to.plot = "CO", log_scale = TRUE,
                          color.break.type = "values", color.break.values = c(0, 1, 10, 100)),
    "dropping break"
  )
  vals <- p$layers[[1]]$data$val_plot
  expect_true(is.na(vals[p$layers[[1]]$data$GEOID == "08069"]))
})

test_that("range breaks and too-coarse rounding are handled", {
  d <- data.frame(FIPS = "08069", value = 0.5)
  expect_s3_class(map_by_fips_tidy(d, state.to.plot = "CO", color.break.type = "range",
                                   color.break.values = c(5, 0, 1), color.break.digits = 2),
                  "ggplot")
  expect_message(map_by_fips_tidy(d, state.to.plot = "CO", color.break.type = "values",
                                  color.break.values = c(0.1, 0.2)), "significant digits")
  expect_error(map_by_fips_tidy(d, state.to.plot = "CO", color.break.type = "values",
                                color.break.values = c(1, 1)), "two distinct breaks")
  expect_error(map_by_fips_tidy(d, state.to.plot = "WY"), "No values")
})

test_that("masked counties get their own layer", {
  d <- data.frame(FIPS = c("08069", "08013"), value = c(1, 2))
  p <- map_by_fips_tidy(d, state.to.plot = "CO", mask.fips = 8069,
                        color.break.type = "values", color.break.values = c(0, 1, 2))
  masked <- p$layers[[2]]$data
  expect_equal(masked$GEOID, "08069")
})

test_that("bad input gives clear messages", {
  expect_error(map_by_fips_tidy(data.frame(FIPS = c(8069, 8069), value = 1:2)), "only once")
  expect_warning(
    map_by_fips_tidy(data.frame(FIPS = c("09001", "08069"), value = 1:2),
                     color.break.type = "values", color.break.values = c(0, 1, 2)),
    "legacy counties"
  )
  expect_error(map_by_fips_tidy(data.frame(FIPS = "08069", value = "a")), "numeric")
})

test_that("custom column names work", {
  d <- data.frame(county = "08069", cases = 3, other = "x")
  p <- map_by_fips_tidy(d, fips.col = "county", value.col = "cases", state.to.plot = "CO",
                        color.break.type = "values", color.break.values = c(0, 5))
  expect_equal(p$layers[[1]]$data$val[p$layers[[1]]$data$GEOID == "08069"], 3)
})

test_that("legacy 4-column input draws facilities", {
  fac <- data.frame(FIPS = c(8069, 2020), slat = c(40.6, 61.2), slon = c(-105.1, -149.9),
                    metric = c(10, 30))
  p <- map_by_fips_tidy(fac, continental.us = FALSE)
  pts <- p$layers[[length(p$layers)]]$data
  expect_equal(nrow(pts), 2)
  # Anchorage is moved into the inset, under the lower 48
  l48 <- sf::st_bbox(county_map_data("state"))
  expect_lt(sf::st_coordinates(pts)[2, "Y"], l48[["ymin"]] + 0.3 * (l48[["ymax"]] - l48[["ymin"]]))
})

test_that("facilities overlay a choropleth", {
  d <- data.frame(FIPS = "08069", value = 3)
  fac <- data.frame(lat = 40.6, lon = -105.1, metric = 5)
  p <- map_by_fips_tidy(d, facilities = fac, facility.scale = "color", state.to.plot = "CO",
                        color.break.type = "values", color.break.values = c(0, 5))
  expect_true(any(vapply(p$layers, function(l) "colour" %in% names(l$mapping), logical(1))))
})

test_that("bivariate maps build", {
  skip_if_not_installed("biscale")
  skip_if_not_installed("cowplot")
  d <- data.frame(FIPS = c("08069", "08013"), bi_class = c("1-1", "3-3"))
  p <- map_by_fips_tidy(d, bivariate = TRUE, state.to.plot = "CO")
  expect_s3_class(p, "ggplot")
  p2 <- map_by_fips_tidy(d, bivariate = TRUE, state.to.plot = "CO", bi.legend = FALSE)
  expect_s3_class(p2$layers[[1]]$data, "sf")
})

test_that("break helpers are unchanged", {
  expect_equal(log_breaks(c(1, 1000), n = 4), c(1, 10, 100, 1000))
  expect_equal(make_breaks(c(0, 10), n = 3), c(0, 5, 10))
  expect_equal(make_breaks(c(1, 1000), n = 4, log = TRUE, min_val = 1), c(1, 10, 100, 1000))
})
