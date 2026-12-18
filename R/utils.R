# ------------------------------------------------------------------
# Input helpers
# ------------------------------------------------------------------

#' Standardise county FIPS codes to 5-character strings
#'
#' Accepts numbers (`1001`), strings with or without leading zeros
#' (`"1001"`, `"01001"`) and factors. Anything that is not a 1-5 digit code
#' becomes `NA` with a warning.
#'
#' @param x Vector of FIPS codes.
#' @return Character vector of 5-digit FIPS codes.
#' @export
#' @examples
#' fips5(c(1001, "1003", "01005"))
fips5 <- function(x) {
  x <- trimws(as.character(x))
  x <- sub("\\.0+$", "", x)
  ok <- !is.na(x) & grepl("^[0-9]{1,5}$", x)
  bad <- !ok & !is.na(x) & nzchar(x)
  if (any(bad)) {
    warning("Ignoring ", sum(bad), " FIPS value(s) that are not 1-5 digit codes: ",
            .mbf_show(unique(x[bad])), call. = FALSE)
  }
  out <- rep(NA_character_, length(x))
  out[ok] <- formatC(as.integer(x[ok]), width = 5, flag = "0")
  out
}

# Pick a column: an explicit name wins, then the first matching candidate
# name (case-insensitive), then a position.
.mbf_col <- function(df, explicit, candidates, position, what) {
  nms <- names(df)
  if (!is.null(explicit)) {
    if (!explicit %in% nms) {
      stop("Column `", explicit, "` (", what, ") is not in the data.", call. = FALSE)
    }
    return(explicit)
  }
  hit <- nms[match(tolower(candidates), tolower(nms))]
  hit <- hit[!is.na(hit)]
  if (length(hit)) return(hit[1])
  if (!is.null(position) && position <= length(nms)) return(nms[position])
  stop("Could not find the ", what, " column; name it one of ",
       paste(candidates, collapse = ", "), ".", call. = FALSE)
}

.mbf_show <- function(x, n = 10) {
  x <- as.character(x)
  more <- if (length(x) > n) paste0(", ... (", length(x) - n, " more)") else ""
  paste0(paste(utils::head(x, n), collapse = ", "), more)
}

.mbf_need <- function(pkg, why) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package '", pkg, "' is needed ", why, ". Install it with install.packages(\"",
         pkg, "\").", call. = FALSE)
  }
}

# Stop on duplicated FIPS; warn about FIPS with no county in the boundaries.
.mbf_check_join <- function(fips, all_geoid, vintage) {
  dup <- unique(fips[duplicated(fips) & !is.na(fips)])
  if (length(dup)) {
    stop("Each FIPS may appear only once in `data.to.map`; duplicated: ", .mbf_show(dup),
         ". Summarise to one row per county first.", call. = FALSE)
  }
  unknown <- setdiff(stats::na.omit(fips), all_geoid)
  if (length(unknown)) {
    hint <- ""
    if (any(unknown %in% sprintf("09%03d", seq(1, 15, 2)))) {
      hint <- " Connecticut's legacy counties (09001-09015) need vintage = \"2016\"."
    } else if (any(unknown %in% sprintf("09%03d", seq(110, 190, 10)))) {
      hint <- " Connecticut's planning regions (09110-09190) need vintage = \"2024\"."
    }
    warning(length(unknown), " FIPS code(s) do not match any ", vintage,
            " county and are not drawn: ", .mbf_show(unknown), ".", hint, call. = FALSE)
  }
  invisible(NULL)
}
