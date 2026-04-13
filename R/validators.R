# R/validators.R
# Input sanitization. All user-supplied values pass through here before touching SQL.
# Column names and sort direction use a whitelist (SQL cannot parameterise identifiers).
# Search values are sanitised as belt-and-suspenders; they are also passed as bind params.

#' Validate that a sort column is in the SORTABLE_COLUMNS whitelist.
#' Stops with a user-safe message if not found.
safe_sort_column <- function(col) {
  if (!col %in% SORTABLE_COLUMNS) {
    stop("Invalid sort column: must be one of the configured sortable columns.")
  }
  col
}

#' Validate sort direction.
safe_sort_dir <- function(dir) {
  if (!dir %in% c("ASC", "DESC")) {
    stop("Invalid sort direction: must be ASC or DESC.")
  }
  dir
}

#' Validate page size against the allowed choices.
safe_page_size <- function(ps) {
  ps <- suppressWarnings(as.integer(ps))
  if (is.na(ps) || !ps %in% PAGE_SIZE_CHOICES) {
    stop(paste("Invalid page size: must be one of",
               paste(PAGE_SIZE_CHOICES, collapse = ", ")))
  }
  ps
}

#' Coerce page number to a valid positive integer, defaulting to 1.
safe_page_num <- function(pn) {
  pn <- suppressWarnings(as.integer(pn))
  if (is.na(pn) || pn < 1L) 1L else pn
}

#' Sanitise a free-text search string.
#' Strips characters that have no place in a LIKE search term.
#' The value is also passed as a bind parameter, so this is defence-in-depth.
safe_search <- function(s) {
  if (is.null(s) || nchar(trimws(s)) == 0L) return("")
  s <- trimws(s)
  s <- substr(s, 1L, 200L)
  # Keep alphanumerics, spaces, and common punctuation used in LIKE patterns.
  # Strip quotes, semicolons, and other characters that should never appear.
  gsub("[^[:alnum:][:space:]%_.,@/-]", "", s)
}
