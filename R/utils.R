#' Extract constraint range from plotly event data
#'
#' Parses constraint data from plotly restyle events and extracts
#' the min/max range values. Handles various data formats returned
#' by plotly's parallel coordinates constraint events.
#'
#' @param constraint_range Raw constraint data from plotly event
#' @return Numeric vector c(min, max) or NULL if constraint was removed
#' @export
extract_constraint_range <- function(constraint_range) {
  if (is.null(constraint_range)) {
    return(NULL)
  }

  if (is.list(constraint_range) && length(constraint_range) == 0) {
    return(NULL)
  }

  if (is.matrix(constraint_range) && nrow(constraint_range) > 0) {
    return(c(constraint_range[1, 1], constraint_range[1, 2]))
  }

  if (is.numeric(constraint_range) && length(constraint_range) >= 2) {
    return(c(constraint_range[1], constraint_range[2]))
  }

  if (is.list(constraint_range) && length(constraint_range) == 1) {
    inner <- constraint_range[[1]]

    if (is.null(inner) || (is.list(inner) && length(inner) == 0)) {
      return(NULL)
    }

    if (is.numeric(inner) && length(inner) >= 2) {
      return(c(inner[1], inner[2]))
    }
  }

  warning("Unexpected constraint format: ", class(constraint_range))
  NULL
}

#' Convert snake_case column names into human-readable labels
#'
#' This helper is used at render time so the app can keep raw database/query
#' column names internally while generating consistent UI labels from the same
#' central transformation everywhere they are displayed.
#'
#' @param x Character vector of raw column names
#' @return Character vector of prettified labels
#' @export
prettify_names <- function(x) {
  acronyms <- c(
    shm = "SHM",
    epc = "EPC",
    bbr = "BBR",
    id = "ID",
    kwh = "KWH",
    dhw = "DHW",
    sh = "SH"
  )
  
  out <- vapply(x, function(value) {
    parts <- strsplit(as.character(value), "_", fixed = TRUE)[[1]]
    pretty_parts <- vapply(parts, function(part) {
      key <- tolower(part)
      if (key %in% names(acronyms)) {
        acronyms[[key]]
      } else if (nchar(part) == 0) {
        part
      } else {
        paste0(toupper(substr(part, 1, 1)), tolower(substr(part, 2, nchar(part))))
      }
    }, character(1), USE.NAMES = FALSE)
    
    paste(pretty_parts, collapse = " ")
  }, character(1), USE.NAMES = FALSE)
  
  out
}
