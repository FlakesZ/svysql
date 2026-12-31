# SQL helpers. Column names always go through dbQuoteIdentifier(). Internal names
# start with "svysql_" so they cannot clash with columns of the user's data.

stop_ <- function(...) stop(..., call. = FALSE)

quote_id <- function(con, x) {
  vapply(x, function(i) as.character(DBI::dbQuoteIdentifier(con, i)), "",
         USE.NAMES = FALSE)
}

run_query <- function(con, sql) {
  tryCatch(
    DBI::dbGetQuery(con, sql),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("out of range", msg, ignore.case = TRUE)) {
        stop_("The sums are out of range. Check the columns for infinite or ",
              "extremely large values.\nDuckDB said: ", msg)
      }
      stop_("DuckDB could not run the query.\nDuckDB said: ", msg)
    }
  )
}

# `from` may be a table name, a DBI::Id(), DBI::SQL() or a dbplyr table.
source_sql <- function(con, from) {
  if (inherits(from, "SQL")) {
    x <- as.character(from)
    if (length(x) != 1 || is.na(x)) stop_("`from` must be a single SQL expression.")
    if (grepl("^\\s*(select|with|from)\\s", x, ignore.case = TRUE)) {
      x <- paste0("(", x, "\n)")
    }
    return(x)
  }
  if (inherits(from, "Id")) return(as.character(DBI::dbQuoteIdentifier(con, from)))
  if (!is.character(from) || length(from) != 1 || is.na(from)) {
    stop_("`from` must be a table name, `DBI::Id()`, `DBI::SQL()` or a dbplyr table.")
  }
  quote_id(con, from)
}

resolve_source <- function(con, from) {
  lazy <- if (inherits(con, "tbl_sql")) con else if (inherits(from, "tbl_sql")) from
  if (!is.null(lazy)) {
    if (!requireNamespace("dbplyr", quietly = TRUE)) {
      stop_("Install the dbplyr package to use a dbplyr table.")
    }
    if (inherits(con, "tbl_sql")) {
      if (!is.null(from)) {
        stop_("Leave `from` out when the first argument is a dbplyr table.")
      }
      con <- dbplyr::remote_con(lazy)
    }
    from <- DBI::SQL(as.character(dbplyr::sql_render(lazy, con = con)))
  }
  if (!inherits(con, "duckdb_connection")) {
    stop_("`con` must be a DuckDB connection, made with ",
          "`DBI::dbConnect(duckdb::duckdb())`.")
  }
  if (is.null(from)) stop_("`from` is missing.")
  list(con = con, from = source_sql(con, from))
}

source_types <- function(con, from) {
  d <- run_query(con, paste("DESCRIBE SELECT * FROM", from))
  stats::setNames(d$column_type, d$column_name)
}

check_columns <- function(x, arg, types, n = NULL) {
  if (!is.character(x) || anyNA(x) || !length(x) || (!is.null(n) && length(x) != n)) {
    stop_("`", arg, "` must be ", if (identical(n, 1L)) "one column name"
          else "a character vector of column names", ".")
  }
  # DuckDB ignores case in column names, quoted or not
  bad <- x[!tolower(x) %in% tolower(names(types))]
  if (length(bad)) {
    stop_("`", arg, "`: no column named ",
          paste0("\"", bad, "\"", collapse = ", "), ".")
  }
  invisible(x)
}

type_of <- function(x, types) unname(types[match(tolower(x), tolower(names(types)))])
is_float <- function(type) type %in% c("DOUBLE", "FLOAT")
is_bigint <- function(type) type %in% c("BIGINT", "UBIGINT", "HUGEINT", "UHUGEINT")
is_number <- function(type) {
  is_float(type) | is_bigint(type) | grepl("^DECIMAL", type) |
    type %in% c("BOOLEAN", "TINYINT", "SMALLINT", "INTEGER",
                "UTINYINT", "USMALLINT", "UINTEGER")
}

# TRUE when the value is there: neither NULL nor NaN
present_sql <- function(con, x, types) {
  q <- quote_id(con, x)
  ifelse(is_float(type_of(x, types)),
         sprintf("(%1$s IS NOT NULL AND NOT isnan(%1$s))", q),
         sprintf("(%s IS NOT NULL)", q))
}

check_number <- function(x, arg, types) {
  if (!is_number(type_of(x, types))) {
    stop_("`", arg, "`: column \"", x, "\" is ", type_of(x, types), ", not numeric.")
  }
}

as_double_sql <- function(con, x) sprintf("CAST(%s AS DOUBLE)", quote_id(con, x))

# WHERE clause: user filter plus "no missing domain"
where_sql <- function(design, by, where) {
  if (!is.null(where) && (!is.character(where) || anyNA(where) || !length(where))) {
    stop_("`where` must be SQL text, for example \"age >= 18\".")
  }
  parts <- c(if (length(where)) paste0("(", where, "\n)"),
             if (length(by)) present_sql(design$con, by, design$types))
  if (length(parts)) paste("WHERE", paste(parts, collapse = " AND ")) else ""
}

cols <- function(...) paste(c(...), collapse = ", ")

join_sql <- function(table, keys, type = "LEFT JOIN") {
  if (!length(keys)) return(paste("CROSS JOIN", table))
  sprintf("%s %s USING (%s)", type, table, cols(keys))
}

keys_as <- function(prefix, x) if (length(x)) paste0("svysql_", prefix, seq_along(x))

# Selects domain columns so that 64-bit integers keep all their digits
domain_out_sql <- function(g, by, types) {
  if (!length(by)) return("1 AS svysql_dom")
  c(sprintf("DENSE_RANK() OVER (ORDER BY %s) AS svysql_dom", cols(g)),
    ifelse(is_bigint(type_of(by, types)), sprintf("CAST(%1$s AS VARCHAR) AS %1$s", g), g))
}

restore_bigint <- function(x) {
  num <- suppressWarnings(as.numeric(x))
  if (all(is.na(x) | (!is.na(num) & abs(num) < 2^53))) num else x
}
