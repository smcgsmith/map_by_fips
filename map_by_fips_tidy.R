# ============================================================
# map_by_fips_tidy.R  --  source() entry point
#
# Prefer installing the package:
#   remotes::install_github("smcgsmith/map_by_fips")
#   library(mapbyfips)
#
# This file keeps the old workflow working without installing:
#   source("https://raw.githubusercontent.com/smcgsmith/map_by_fips/main/map_by_fips_tidy.R")
#   source("~/code/map_by_fips/map_by_fips_tidy.R")
#
# It finds the repo from wherever it was sourced (local path or URL), or
# from options(map_by_fips_base_path / map_by_fips_base_url) or the
# MAP_BY_FIPS_BASE_PATH / MAP_BY_FIPS_BASE_URL environment variables, then
# sources R/*.R and points the boundary loader at inst/extdata/.
# Required packages: ggplot2, sf, scales, rlang (+ biscale, cowplot for
# bivariate maps). They are NOT installed automatically.
# ============================================================

local({
  resolve_base <- function() {
    opt_path <- getOption("map_by_fips_base_path", "")
    opt_url  <- getOption("map_by_fips_base_url", "")
    env_path <- Sys.getenv("MAP_BY_FIPS_BASE_PATH", "")
    env_url  <- Sys.getenv("MAP_BY_FIPS_BASE_URL", "")
    if (nzchar(opt_path)) return(list(type = "path", base = path.expand(opt_path)))
    if (nzchar(env_path)) return(list(type = "path", base = path.expand(env_path)))
    if (nzchar(opt_url))  return(list(type = "url", base = opt_url))
    if (nzchar(env_url))  return(list(type = "url", base = env_url))

    # Where was this file sourced from? source() stores it as `ofile`.
    for (i in rev(seq_len(sys.nframe()))) {
      f <- sys.frame(i)$ofile
      if (!is.null(f) && is.character(f)) {
        if (grepl("^https?://", f)) return(list(type = "url", base = dirname(f)))
        return(list(type = "path", base = dirname(normalizePath(f))))
      }
    }
    list(type = "path", base = ".")
  }

  base <- resolve_base()

  needed <- c("ggplot2", "sf", "scales", "rlang")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("map_by_fips needs: ", paste(missing, collapse = ", "),
         ". Install with install.packages(c(\"", paste(missing, collapse = "\", \""), "\")).",
         call. = FALSE)
  }

  files <- c("R/utils.R", "R/breaks.R", "R/boundaries.R", "R/map_by_fips.R")
  for (f in files) {
    src <- if (base$type == "url") paste0(sub("/$", "", base$base), "/", f) else file.path(base$base, f)
    if (base$type == "path" && !file.exists(src)) {
      stop("map_by_fips: could not find ", src,
           ". Set options(map_by_fips_base_path = \"<path to your clone>\").", call. = FALSE)
    }
    source(src, local = globalenv())
  }
  options(map_by_fips.base = base)
})
