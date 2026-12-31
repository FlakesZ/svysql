# Queries that reduce the microdata to one row per domain (x level) x stratum, or
# per domain (x level) for replicate weights.
#
# Notation, per row: w weight, y numerator, x denominator (1 for a mean).
# r is the estimate in the domain, and w * (y - r * x) is the row's contribution to
# the linearised estimator. Subtracting r inside the database, before summing, keeps
# precision when y is large compared with its spread. fsum() is DuckDB's compensated
# sum.

fsum <- function(x, alias, filter = NULL) {
  sprintf("coalesce(fsum(%s)%s, 0) AS svysql_%s", x,
          if (is.null(filter)) "" else sprintf(" FILTER (WHERE %s)", filter), alias)
}
count_if <- function(cond, alias) {
  sprintf("CAST(count(*) FILTER (WHERE %s) AS DOUBLE) AS svysql_%s", cond, alias)
}
add_up <- function(x) sprintf("CAST(sum(svysql_%1$s) AS DOUBLE) AS svysql_%1$s", x)

# Collapses PSU rows (columns n, nm, np, sw, swy, swx, u, e2) to strata.
# m is the number of PSUs with usable rows, s1 the sum of their u, and ss the sum of
# squares of u around the mean of those m PSUs.
to_strata <- function(keys, sums) {
  cols(keys, add_up(sums),
       "CAST(count(*) FILTER (WHERE svysql_n > 0) AS DOUBLE) AS svysql_m",
       "CAST(count(*) FILTER (WHERE svysql_np > 0) AS DOUBLE) AS svysql_mp",
       fsum("svysql_u", "s1", "svysql_n > 0"),
       paste("coalesce(var_pop(svysql_u) FILTER (WHERE svysql_n > 0)",
             "* count(*) FILTER (WHERE svysql_n > 0), 0) AS svysql_ss"))
}

stratum_out <- function(h) {
  if (length(h)) sprintf("CAST(%1$s AS VARCHAR) AS %1$s", h)
}

# Common table expressions up to one row per domain x PSU (svysql_p), or per row when
# rows are the PSUs. y and x are column names; x = NULL means 1; centre = FALSE for
# totals.
taylor_psus <- function(design, y, x, by, where, centre) {
  con <- design$con
  types <- design$types
  g <- keys_as("g", by)
  h <- keys_as("h", design$strata)
  psu <- if (!is.null(design$ids)) "svysql_c"

  rows <- sprintf(
    "SELECT %s FROM %s AS svysql_src %s",
    cols(if (length(g)) sprintf("%s AS %s", quote_id(con, by), g),
         if (length(h)) sprintf("%s AS %s", quote_id(con, design$strata), h),
         if (length(psu)) sprintf("%s AS svysql_c", quote_id(con, design$ids)),
         sprintf("%s AS svysql_w", as_double_sql(con, design$weights)),
         sprintf("%s AS svysql_ok",
                 paste(present_sql(con, c(y, x), types), collapse = " AND ")),
         sprintf("%s AS svysql_y", as_double_sql(con, y)),
         sprintf("%s AS svysql_x", if (is.null(x)) "1.0" else as_double_sql(con, x))),
    design$from, where_sql(design, by, where))

  est <- sprintf(
    paste("SELECT %s FROM svysql_d WHERE svysql_ok GROUP BY ALL"),
    cols(g, "fsum(svysql_w * svysql_y) / nullif(fsum(svysql_w * svysql_x), 0) AS svysql_r"))

  resid <- "(svysql_y - svysql_r * svysql_x)"
  u <- if (centre) paste("svysql_w *", resid) else "svysql_w * svysql_y"
  if (is.null(psu)) {
    # each row is a PSU: no grouping needed
    on <- function(v) sprintf("CASE WHEN svysql_ok THEN %s ELSE 0 END", v)
    psus <- sprintf(
      "SELECT %s FROM svysql_d %s",
      cols(g, h, "svysql_ok::INT AS svysql_n", "(NOT svysql_ok)::INT AS svysql_nm",
           "(svysql_ok AND svysql_w > 0)::INT AS svysql_np",
           paste(on("svysql_w"), "AS svysql_sw"),
           paste(on("svysql_w * svysql_y"), "AS svysql_swy"),
           paste(on("svysql_w * svysql_x"), "AS svysql_swx"),
           paste(on(u), "AS svysql_u"),
           paste(on(sprintf("svysql_w * %1$s * %1$s", resid)), "AS svysql_e2")),
      join_sql("svysql_e", g))
  } else {
    psus <- sprintf(
      "SELECT %s FROM svysql_d %s GROUP BY ALL",
      cols(g, h, psu, count_if("svysql_ok", "n"), count_if("NOT svysql_ok", "nm"),
           count_if("svysql_ok AND svysql_w > 0", "np"),
           fsum("svysql_w", "sw", "svysql_ok"),
           fsum("svysql_w * svysql_y", "swy", "svysql_ok"),
           fsum("svysql_w * svysql_x", "swx", "svysql_ok"),
           fsum(u, "u", "svysql_ok"),
           fsum(sprintf("svysql_w * %1$s * %1$s", resid), "e2", "svysql_ok")),
      join_sql("svysql_e", g))
  }

  sprintf("WITH svysql_d AS (%s),\nsvysql_e AS (%s),\nsvysql_p AS (%s)", rows, est, psus)
}

taylor_totals <- function(design, y, x, by, where, centre) {
  con <- design$con
  types <- design$types
  g <- keys_as("g", by)
  h <- keys_as("h", design$strata)
  sums <- c("n", "nm", "np", "sw", "swy", "swx", "e2")
  sql <- sprintf(
    paste("%s,\nsvysql_f AS (SELECT %s FROM svysql_p GROUP BY ALL)\n",
          "SELECT %s FROM svysql_f"),
    taylor_psus(design, y, x, by, where, centre), to_strata(c(g, h), sums),
    cols(domain_out_sql(g, by, types), stratum_out(h),
         sprintf("svysql_%s", c(sums, "m", "mp", "s1", "ss"))))
  tidy_totals(run_query(con, sql), by, design)
}

# Proportions. Rows are first counted by level, so the crossing of every PSU with
# every level seen in its domain happens on a small table.
taylor_levels <- function(design, y, by, where) {
  con <- design$con
  types <- design$types
  g <- keys_as("g", by)
  h <- keys_as("h", design$strata)
  psu <- if (!is.null(design$ids)) "svysql_c"

  cells <- sprintf(
    "SELECT %s FROM %s AS svysql_src %s GROUP BY ALL",
    cols(if (length(g)) sprintf("%s AS %s", quote_id(con, by), g),
         if (length(h)) sprintf("%s AS %s", quote_id(con, design$strata), h),
         if (length(psu)) sprintf("%s AS svysql_c", quote_id(con, design$ids)),
         sprintf("%s AS svysql_k", quote_id(con, y)),
         sprintf("%s AS svysql_ok", present_sql(con, y, types)),
         "CAST(count(*) AS DOUBLE) AS svysql_n",
         sprintf("CAST(count(*) FILTER (WHERE %s > 0) AS DOUBLE) AS svysql_np",
                 as_double_sql(con, design$weights)),
         sprintf("fsum(%s) AS svysql_w", as_double_sql(con, design$weights)),
         # spread of the weights inside the cell, used when each row is a PSU
         sprintf("%s AS svysql_wss", if (length(psu)) "0.0" else
           sprintf("var_pop(%s) * count(*)", as_double_sql(con, design$weights)))),
    design$from, where_sql(design, by, where))

  shares <- sprintf(paste(
    "SELECT %s FROM (SELECT %s FROM svysql_a WHERE svysql_ok GROUP BY ALL) %s"),
    cols(g, "svysql_l", "svysql_lw", "svysql_ln",
         "svysql_lw / nullif(svysql_dw, 0) AS svysql_r"),
    cols(g, "svysql_k AS svysql_l", "fsum(svysql_w) AS svysql_lw",
         "sum(svysql_n) AS svysql_ln"),
    join_sql(sprintf("(SELECT %s FROM svysql_a WHERE svysql_ok GROUP BY ALL)",
                     cols(g, "fsum(svysql_w) AS svysql_dw")), g, "JOIN"))

  dev <- "((svysql_k = svysql_l)::INT - svysql_r)"
  crossed <- sprintf("svysql_a %s", join_sql("svysql_s", g, "JOIN"))
  if (length(psu)) {
    psus <- sprintf(
      "SELECT %s FROM %s WHERE svysql_ok GROUP BY ALL",
      cols(g, h, psu, "svysql_l", "sum(svysql_n) AS svysql_n",
           "sum(svysql_np) AS svysql_np", "fsum(svysql_w) AS svysql_sw",
           sprintf("fsum(svysql_w * %s) AS svysql_u", dev)),
      crossed)
    strata <- sprintf("SELECT %s FROM svysql_p GROUP BY ALL",
                      to_strata(c(g, h, "svysql_l"), c("n", "np", "sw")))
  } else {
    # within a cell every row has the same deviation, so the sum of squares follows
    # from the mean and spread of the weights
    psus <- sprintf(
      "SELECT %s, sum(svysql_u) OVER svysql_win / sum(svysql_n) OVER svysql_win AS svysql_mean
       FROM (SELECT %s FROM %s WHERE svysql_ok) WINDOW svysql_win AS (PARTITION BY %s)",
      cols(g, h, "svysql_l", "svysql_n", "svysql_np", "svysql_w", "svysql_u", "svysql_w2"),
      cols(g, h, "svysql_l", "svysql_n", "svysql_np", "svysql_w",
           sprintf("svysql_w * %s AS svysql_u", dev),
           sprintf("svysql_wss * %1$s * %1$s AS svysql_w2", dev)),
      crossed, cols(g, h, "svysql_l"))
    strata <- sprintf(
      "SELECT %s FROM svysql_p GROUP BY ALL",
      cols(g, h, "svysql_l", add_up(c("n", "np")), "fsum(svysql_w) AS svysql_sw",
           "sum(svysql_n) AS svysql_m", "sum(svysql_np) AS svysql_mp",
           "fsum(svysql_u) AS svysql_s1",
           "fsum(svysql_w2 + svysql_n * pow(svysql_u / svysql_n - svysql_mean, 2)) AS svysql_ss"))
  }

  # missing answers travel in rows of their own, with no level
  all_rows <- sprintf(
    "SELECT %s FROM svysql_f %s UNION ALL BY NAME SELECT %s FROM svysql_a WHERE NOT svysql_ok GROUP BY ALL",
    "svysql_f.*, svysql_lw, svysql_ln, 0.0 AS svysql_nm",
    level_join(g),
    cols(g, "CAST(sum(svysql_n) AS DOUBLE) AS svysql_nm"))
  sql <- sprintf(
    paste("WITH svysql_a AS MATERIALIZED (%s),\nsvysql_s AS MATERIALIZED (%s),\n",
          "svysql_p AS (%s),\nsvysql_f AS (%s),\nsvysql_u AS (%s)\n",
          "SELECT %s FROM svysql_u"),
    cells, shares, psus, strata, all_rows,
    cols(domain_out_sql(g, by, types), stratum_out(h),
         "CASE WHEN svysql_l IS NOT NULL THEN DENSE_RANK() OVER (ORDER BY svysql_l) END AS svysql_lev",
         level_text_sql(y, types),
         sprintf("CAST(svysql_%1$s AS DOUBLE) AS svysql_%1$s",
                 c("n", "nm", "np", "sw", "lw", "ln", "m", "mp", "s1", "ss"))))
  tidy_totals(run_query(con, sql), by, design)
}

# whole numbers stored as DOUBLE read "1", not "1.0"
level_text_sql <- function(y, types) {
  if (is_float(type_of(y, types))) {
    "regexp_replace(CAST(svysql_l AS VARCHAR), '\\.0$', '') AS svysql_l"
  } else "CAST(svysql_l AS VARCHAR) AS svysql_l"
}

level_join <- function(g) join_sql("svysql_s", c(g, "svysql_l"), "JOIN")

rep_weight_sql <- function(design) {
  r <- as_double_sql(design$con, design$repweights)
  if (design$combined_weights) r else
    sprintf("%s * %s", as_double_sql(design$con, design$weights), r)
}

rep_totals <- function(design, y, x, by, where, centre) {
  con <- design$con
  types <- design$types
  g <- keys_as("g", by)
  k <- seq_along(design$repweights)
  rw <- paste0("svysql_w", k)
  ok <- paste0("(", paste(present_sql(con, c(y, x), types), collapse = " AND "), ")")
  # Missing rows get y = x = 0 here. A FILTER on each sum would do the same, but then
  # DuckDB needs memory that grows with the square of the number of replicates.
  rows <- sprintf(
    "SELECT %s FROM %s AS svysql_src %s",
    cols(if (length(g)) sprintf("%s AS %s", quote_id(con, by), g),
         sprintf("%s AS svysql_ok", ok),
         sprintf("%s AS svysql_w", as_double_sql(con, design$weights)),
         paste(rep_weight_sql(design), "AS", rw),
         sprintf("CASE WHEN %s THEN %s ELSE 0 END AS svysql_y", ok, as_double_sql(con, y)),
         sprintf("CASE WHEN %s THEN %s ELSE 0 END AS svysql_x", ok,
                 if (is.null(x)) "1.0" else as_double_sql(con, x))),
    design$from, where_sql(design, by, where))
  est <- sprintf(
    "SELECT %s FROM svysql_d WHERE svysql_ok GROUP BY ALL",
    cols(g, "fsum(svysql_w * svysql_y) / nullif(fsum(svysql_w * svysql_x), 0) AS svysql_r"))
  dev <- if (centre) "(svysql_y - svysql_r * svysql_x)" else "svysql_y"
  sums <- sprintf(
    "SELECT %s FROM svysql_d %s GROUP BY ALL",
    cols(g, "CAST(coalesce(sum(svysql_ok::INT), 0) AS DOUBLE) AS svysql_n",
         "CAST(coalesce(sum((NOT svysql_ok)::INT), 0) AS DOUBLE) AS svysql_nm",
         fsum("svysql_w * svysql_y", "swy"), fsum("svysql_w * svysql_x", "swx"),
         if (centre) fsum(paste(rw, "* svysql_x"), paste0("a", k)),
         fsum(sprintf("%s * %s", rw, dev), paste0("b", k))),
    join_sql("svysql_e", g))
  sql <- sprintf(
    paste("WITH svysql_d AS (%s),\nsvysql_e AS (%s),\nsvysql_f AS (%s)\n",
          "SELECT %s FROM svysql_f"),
    rows, est, sums,
    cols(domain_out_sql(g, by, types),
         sprintf("svysql_%s", c("n", "nm", "swy", "swx")),
         if (centre) paste0("svysql_a", k), paste0("svysql_b", k)))
  tidy_totals(run_query(con, sql), by, design)
}

rep_levels <- function(design, y, by, where) {
  con <- design$con
  types <- design$types
  g <- keys_as("g", by)
  k <- seq_along(design$repweights)
  sums <- sprintf(
    "SELECT %s FROM %s AS svysql_src %s GROUP BY ALL",
    cols(if (length(g)) sprintf("%s AS %s", quote_id(con, by), g),
         sprintf("CASE WHEN %s THEN %s END AS svysql_l",
                 present_sql(con, y, types), quote_id(con, y)),
         "CAST(count(*) AS DOUBLE) AS svysql_ln",
         sprintf("CAST(count(*) FILTER (WHERE %s > 0) AS DOUBLE) AS svysql_np",
                 as_double_sql(con, design$weights)),
         sprintf("fsum(%s) AS svysql_lw", as_double_sql(con, design$weights)),
         sprintf("fsum(%s) AS svysql_b%d", rep_weight_sql(design), k)),
    design$from, where_sql(design, by, where))
  sql <- sprintf(
    "WITH svysql_f AS (%s) SELECT %s FROM svysql_f", sums,
    cols(domain_out_sql(g, by, types),
         "CASE WHEN svysql_l IS NOT NULL THEN DENSE_RANK() OVER (ORDER BY svysql_l) END AS svysql_lev",
         level_text_sql(y, types), "svysql_ln", "svysql_np", "svysql_lw",
         paste0("svysql_b", k)))
  tidy_totals(run_query(con, sql), by, design)
}

# Splits the query result: domain table, stratum index and plain numeric columns
tidy_totals <- function(d, by, design) {
  names(d) <- sub("^svysql_", "", names(d))
  g <- if (length(by)) paste0("g", seq_along(by))
  if (!length(by) && "n" %in% names(d)) {
    # sums over nothing come back as a row of NULLs
    d <- d[!(is.na(d$n) & is.na(d$nm)), , drop = FALSE]
  }
  d <- d[order(d$dom), , drop = FALSE]
  first <- !duplicated(d$dom)
  dom <- d[first, g, drop = FALSE]
  for (i in seq_along(by)) {
    if (is_bigint(type_of(by[i], design$types))) dom[[i]] <- restore_bigint(dom[[i]])
  }
  names(dom) <- by
  rownames(dom) <- NULL
  if (!inherits(design, "svysql_repdesign")) {
    d$st <- stratum_index(d, design)
  }
  d$dom <- as.integer(d$dom)
  list(domains = dom, rows = d)
}

# position of each row's stratum in design$st; m is NA in rows that have no stratum
stratum_index <- function(d, design) {
  h <- if (length(design$strata)) paste0("h", seq_along(design$strata))
  st <- if (length(h)) match(stratum_key(d[h]), design$st$key) else rep(1L, nrow(d))
  if (any(is.na(st) & !is.na(d$m))) {
    stop_("Found strata that were not there when the design was created. ",
          "Create the design again.")
  }
  st
}

`%||%` <- function(a, b) if (is.null(a)) b else a
