# global.R
# Sourced once per R process (not once per session).
# Sets up the connection pool, constants, and validates config at startup.
# Shiny auto-sources all files in R/ before this file, so validators.R and
# db_queries.R are already available here.

# ---- Config from environment variables ----
DB_DRIVER      <- Sys.getenv("APP_DB_DRIVER",      "Oracle")
DB_HOST        <- Sys.getenv("APP_DB_HOST")
DB_PORT        <- suppressWarnings(as.integer(Sys.getenv("APP_DB_PORT", "1521")))
DB_SERVICE     <- Sys.getenv("APP_DB_SERVICE")
DB_USER        <- Sys.getenv("APP_DB_USER")
DB_PASSWORD    <- Sys.getenv("APP_DB_PASSWORD")
DB_TABLE       <- Sys.getenv("APP_DB_TABLE")
ORACLE_VERSION <- Sys.getenv("APP_ORACLE_VERSION", "12c")

# ---- Pagination constants ----
PAGE_SIZE_CHOICES <- c(10L, 25L, 50L, 100L)
DEFAULT_PAGE_SIZE <- 25L

# ---- Sortable columns whitelist ----
# Must match the exact Oracle column names in DB_TABLE.
# This whitelist is the ONLY safe defence against SQL injection for ORDER BY,
# because SQL cannot use bind parameters for identifiers.
# Update this vector to match your actual table columns.
SORTABLE_COLUMNS <- c(
  "ID",
  "NAME",
  "CREATED_DATE",
  "STATUS",
  "AMOUNT"
)

# Columns to which the free-text search is applied (subset of table columns).
SEARCH_COLUMNS <- c("NAME", "STATUS")

# ---- Startup guard ----
# Fail loudly at boot rather than silently later with a cryptic DB error.
required_vars <- c(
  "APP_DB_HOST", "APP_DB_SERVICE", "APP_DB_USER", "APP_DB_PASSWORD", "APP_DB_TABLE"
)
missing_vars <- required_vars[nchar(Sys.getenv(required_vars)) == 0L]
if (length(missing_vars) > 0L) {
  stop(sprintf(
    paste0(
      "Missing required environment variables: %s\n",
      "Copy .Renviron.example to .Renviron and fill in the values,\n",
      "or set them in your deployment platform's environment settings."
    ),
    paste(missing_vars, collapse = ", ")
  ))
}

if (!ORACLE_VERSION %in% c("12c", "11g")) {
  stop("APP_ORACLE_VERSION must be '12c' or '11g'.")
}

# ---- Connection pool ----
# pool::dbPool() creates a pool shared across all Shiny sessions in this process.
# Each query borrows a connection automatically and returns it when done.
pool <- pool::dbPool(
  drv = if (DB_DRIVER == "Oracle") {
    ROracle::Oracle()
  } else {
    odbc::odbc()
  },
  dbname = if (DB_DRIVER == "Oracle") {
    # ROracle expects the TNS connect string format
    sprintf("%s:%d/%s", DB_HOST, DB_PORT, DB_SERVICE)
  } else {
    DB_SERVICE
  },
  username = DB_USER,
  password = DB_PASSWORD,
  minSize     = 1L,
  maxSize     = 5L,
  idleTimeout = 300000L  # 5 minutes in milliseconds
)

# Close the pool cleanly when the R process exits (e.g. Shiny Server restart).
shiny::onStop(function() pool::poolClose(pool))
