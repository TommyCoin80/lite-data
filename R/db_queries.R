# R/db_queries.R
# All SQL construction and execution against the Oracle pool.
# Column names are injected via whitelist (safe_sort_column).
# Search values are always passed as positional bind parameters (?).

#' Build a WHERE clause fragment and the matching bind parameter list.
#'
#' @param search         character. Empty string means no filter.
#' @param search_columns character vector. Oracle column names to apply LIKE to.
#' @return list(sql = character, params = list)
#'   sql is either "" or "WHERE col1 LIKE ? OR col2 LIKE ?" etc.
#'   params is an unnamed list of the bind values (one per ? placeholder).
build_where <- function(search, search_columns) {
  if (nchar(search) == 0L) {
    return(list(sql = "", params = list()))
  }
  like_val  <- paste0("%", search, "%")
  fragments <- paste(sprintf("%s LIKE ?", search_columns), collapse = " OR ")
  params    <- rep(list(like_val), length(search_columns))
  list(sql = paste("WHERE", fragments), params = params)
}

#' Return the total number of rows that match the current filter.
#'
#' @param pool           pool object created in global.R
#' @param search         character search term (may be empty)
#' @param search_columns character vector of columns to search
#' @return integer
get_row_count <- function(pool, search, search_columns) {
  search <- safe_search(search)
  where  <- build_where(search, search_columns)
  sql    <- sprintf("SELECT COUNT(*) AS N FROM %s %s", DB_TABLE, where$sql)
  result <- pool::dbGetQuery(pool, sql, params = where$params)
  as.integer(result[[1L, 1L]])
}

#' Fetch exactly one page of rows from Oracle.
#'
#' Supports Oracle 12c+ (OFFSET/FETCH NEXT) and Oracle 11g (ROWNUM subquery).
#' The active dialect is selected by the ORACLE_VERSION global set in global.R.
#'
#' @param pool           pool object
#' @param page           integer, 1-based page number
#' @param page_size      integer rows per page
#' @param sort_col       character, validated column name (from whitelist)
#' @param sort_dir       character, "ASC" or "DESC"
#' @param search         character search term (may be empty)
#' @param search_columns character vector of columns to search
#' @return data.frame with at most page_size rows
get_page <- function(pool, page, page_size, sort_col, sort_dir,
                     search, search_columns) {

  page      <- safe_page_num(page)
  page_size <- safe_page_size(page_size)
  sort_col  <- safe_sort_column(sort_col)
  sort_dir  <- safe_sort_dir(sort_dir)
  search    <- safe_search(search)

  offset <- (page - 1L) * page_size
  where  <- build_where(search, search_columns)

  if (ORACLE_VERSION == "12c") {
    # Oracle 12c+: OFFSET n ROWS FETCH NEXT m ROWS ONLY
    sql <- sprintf(
      "SELECT * FROM %s\n       %s\n       ORDER BY %s %s\n       OFFSET ? ROWS FETCH NEXT ? ROWS ONLY",
      DB_TABLE, where$sql, sort_col, sort_dir
    )
    params <- c(where$params, list(offset, page_size))

  } else {
    # Oracle 11g: ROWNUM double-subquery.
    # ROWNUM is assigned before ORDER BY in Oracle's logical processing order,
    # so the sort must happen in the innermost subquery.
    row_start <- offset + 1L
    row_end   <- offset + page_size

    sql <- sprintf(
      paste0(
        "SELECT * FROM (\n",
        "  SELECT inner_.*, ROWNUM AS RN\n",
        "  FROM (\n",
        "    SELECT * FROM %s\n",
        "    %s\n",
        "    ORDER BY %s %s\n",
        "  ) inner_\n",
        "  WHERE ROWNUM <= ?\n",
        ")\n",
        "WHERE RN >= ?"
      ),
      DB_TABLE, where$sql, sort_col, sort_dir
    )
    # Bind order: search params, then row_end (for ROWNUM <=), then row_start (for RN >=)
    params <- c(where$params, list(row_end, row_start))
  }

  pool::dbGetQuery(pool, sql, params = params)
}
