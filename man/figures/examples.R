# Regenerates the README figures: Rscript man/figures/examples.R
devtools::load_all(quiet = TRUE)
set.seed(42)
co <- county_map_data(continental.us = FALSE)
d <- data.frame(FIPS = co$GEOID, value = rlnorm(nrow(co), 0, 1.5))

p <- map_by_fips_tidy(d, continental.us = FALSE, discrete_scale = TRUE,
                      color.break.values = seq(0, 1, 0.2), color.break.digits = 1,
                      color.sequence = c("#fff7ec", "#7f0000"),
                      county.border.col = "grey80", county.border.width = 0.05,
                      legend.title = "Value")
ggplot2::ggsave("man/figures/discrete_insets.png", p, width = 8, height = 5, dpi = 110, bg = "white")

p <- map_by_fips_tidy(d, log_scale = TRUE, color.break.type = "values",
                      color.break.values = log_breaks(d$value, n = 5, min_val = 0.05, digits = 1),
                      color.break.digits = 2, color.sequence = c("white", "darkred"),
                      county.border.col = NA)
ggplot2::ggsave("man/figures/continuous_log.png", p, width = 8, height = 5, dpi = 110, bg = "white")
