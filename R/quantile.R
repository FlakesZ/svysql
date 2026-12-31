#' Medians and other quantiles
#'
#' Weighted quantiles with confidence intervals, for the whole population or by domain.
#'
#' @section Method:
#' The quantile is the smallest value with at least a share `probs` of the weight at or
#' below it. It is always a value found in the data: there is no interpolation, so the
#' median of 1, 2, 3 and 4 is 2.
#'
#' The interval is the one of Woodruff (1952): a confidence interval for the share of
#' the population at or below the estimated quantile is turned back into values of `y`.
#' It does not need to be symmetric. The standard error is the length of the interval
#' divided by twice the t quantile. The same method is used for linearisation and for
#' replicate weights. This is the default of `svyquantile()` in the 'survey' package.
#'
#' When the interval for the share goes below 0 or above 1, there is not enough data
#' beyond the quantile: that limit and the standard error are `NA`. They are also `NA`
#' when nobody is above the quantile, where 'survey' gives a standard error of zero.
#'
#' @section Rounded values:
#' Incomes are often reported in round numbers. Many people with the same value make
#' the interval and the standard error jump, and they can even be zero. Read them with
#' care.
#'
#' @references Woodruff, R. S. (1952). Confidence intervals for medians and other
#'   position measures. *Journal of the American Statistical Association*, 47(260),
#'   635-646. \doi{10.1080/01621459.1952.10483443}
#'
#' @inheritParams svysql_estimates
#' @param y Name of a numeric column.
#' @param probs Quantiles to estimate, above 0 and below 1. The default is the median.
#'
#' @return A data frame with one row per domain and quantile: the `by` columns, `prob`,
#'   and the columns `estimate`, `se`, `cv`, `ci_low`, `ci_high`, `df`, `n` and
#'   `n_missing`, as in [svysql_mean()].
#' @seealso [svysql_mean()]
#' @export
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb())
#' DBI::dbWriteTable(con, "toy", toy_survey)
#' design <- svysql_design(con, "toy", weights = "weight", ids = "town",
#'                         strata = "stratum", fpc = "n_towns", nest = TRUE)
#'
#' svysql_quantile(design, "income", by = "age_group", na_rm = TRUE)
#' svysql_quantile(design, "income", probs = c(0.1, 0.5, 0.9), na_rm = TRUE)
#'
#' DBI::dbDisconnect(con, shutdown = TRUE)
svysql_quantile <- function(design, y, probs = 0.5, by = NULL, where = NULL,
                            na_rm = FALSE, level = 0.95, df = "design") {
  check_args(design, by, na_rm, level, df, FALSE, extra = "prob")
  check_columns(y, "y", design$types, 1L)
  check_number(y, "y", design$types)
  if (!is.numeric(probs) || !length(probs) || anyNA(probs) || any(probs <= 0 | probs >= 1)) {
    stop_("`probs` must be numbers above 0 and below 1.")
  }
  if (anyDuplicated(probs)) stop_("`probs` has repeated values.")
  np <- length(probs)
  idx <- seq_len(np)

  point <- weighted_quantiles(design, y, by, where, idx, probs)
  n_dom <- if (length(by)) max(0L, point$dom) else 1L
  q <- matrix(NA_real_, n_dom, np)
  point <- point[!is.na(point$idx), , drop = FALSE]
  q[cbind(point$dom, point$idx)] <- point$q
  if (any(is.infinite(q))) {
    stop_("A quantile is infinite. Check the column for infinite values.")
  }

  # share at or below each quantile, with its standard error
  flagged <- flag_below(design, y, by, where, q)
  parts <- lapply(idx, function(k) {
    a <- measure(flagged, paste0("svysql_z", k), NULL, by, where, TRUE)
    dfs <- rep_len(as.numeric(resolve_df(df, design, a$df_dom)), a$n_dom)
    crit <- rep(NA_real_, a$n_dom)
    ok <- !is.na(dfs) & dfs > 0
    crit[ok] <- stats::qt(1 - (1 - level) / 2, dfs[ok])
    half <- crit * sqrt(measure_variance(a, flagged))
    # nobody above the quantile: the variance is zero, but the quantile is not certain
    half[!is.na(a$est) & a$est > 1 - 1e-12] <- NA_real_
    list(a = a, df = dfs, crit = crit, low = a$est - half, high = a$est + half)
  })
  ask <- do.call(rbind, lapply(idx, function(k) {
    r <- parts[[k]]
    d <- seq_len(n_dom)
    rbind(data.frame(dom = d, idx = rep(2L * k - 1L, n_dom), p = r$low),
          data.frame(dom = d, idx = rep(2L * k, n_dom), p = r$high))
  }))
  ask <- ask[!is.na(ask$p) & ask$p >= 0 & ask$p <= 1, , drop = FALSE]
  lim <- matrix(NA_real_, n_dom, 2L * np)
  if (nrow(ask)) {
    got <- weighted_quantiles(design, y, by, where, ask$idx, ask$p, ask$dom)
    got <- got[!is.na(got$idx), , drop = FALSE]
    lim[cbind(got$dom, got$idx)] <- got$q
  }

  out <- lapply(idx, function(k) {
    r <- parts[[k]]
    bad <- r$a$n == 0 | (r$a$miss > 0 & !na_rm) | is.na(q[, k])
    est <- replace(q[, k], bad, NA_real_)
    low <- replace(lim[, 2L * k - 1L], bad, NA_real_)
    high <- replace(lim[, 2L * k], bad, NA_real_)
    f <- finish(r$a$dom, est, (high - low) / (2 * r$crit), r$a$n, r$a$miss, r$df, level,
                FALSE, NULL)
    f$ci_low <- low
    f$ci_high <- high
    at <- length(by)
    cbind(f[seq_len(at)], prob = rep(probs[k], nrow(f)), f[at + seq_len(ncol(f) - at)])
  })
  out <- do.call(rbind, out)
  out <- out[order(rep(seq_len(n_dom), np)), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# domain numbers, the same ones that domain_out_sql() gives
domain_ids_sql <- function(design, by, where) {
  if (!length(by)) return("SELECT 1 AS svysql_dom")
  g <- keys_as("g", by)
  sprintf("SELECT *, DENSE_RANK() OVER (ORDER BY %s) AS svysql_dom FROM (SELECT DISTINCT %s FROM %s AS svysql_src %s)",
          cols(g), cols(sprintf("%s AS %s", quote_id(design$con, by), g)), design$from,
          where_sql(design, by, where))
}

# Smallest y with a share of the weight of at least p. Without `dom`, every p is asked
# of every domain. The weights are first added up by value, so only one row per distinct
# value is sorted. The tolerance keeps rounding in the running sum from skipping a value
# that has exactly the share p.
weighted_quantiles <- function(design, y, by, where, idx, p, dom = NULL) {
  con <- design$con
  g <- keys_as("g", by)
  w <- as_double_sql(con, design$weights)
  rows <- sprintf(
    "SELECT %s FROM %s AS svysql_src %s",
    cols(if (length(g)) sprintf("%s AS %s", quote_id(con, by), g),
         sprintf("%s AS svysql_ok", present_sql(con, y, design$types)),
         sprintf("%s AS svysql_y", as_double_sql(con, y)), sprintf("%s AS svysql_w", w)),
    design$from, where_sql(design, by, where))
  asked <- if (is.null(dom)) {
    sprintf("CROSS JOIN (VALUES %s) AS svysql_v(svysql_idx, svysql_p)", values_sql(idx, p))
  } else {
    sprintf("JOIN (VALUES %s) AS svysql_v(svysql_dom, svysql_idx, svysql_p) USING (svysql_dom)",
            values_sql(dom, idx, p))
  }
  sql <- sprintf(
    paste(
      "WITH svysql_k AS (%s),\nsvysql_t AS (SELECT svysql_dom, svysql_y,",
      "fsum(svysql_w) AS svysql_w FROM (%s) %s WHERE svysql_ok AND svysql_w > 0 GROUP BY ALL),\n",
      "svysql_c AS (SELECT svysql_dom, svysql_y,",
      "sum(svysql_w) OVER (PARTITION BY svysql_dom ORDER BY svysql_y) AS svysql_cw,",
      "sum(svysql_w) OVER (PARTITION BY svysql_dom) AS svysql_tw FROM svysql_t),\n",
      "svysql_a AS (SELECT svysql_dom, svysql_idx, min(svysql_y) AS svysql_q FROM svysql_c %s",
      "WHERE svysql_cw >= svysql_tw * (svysql_p - 1e-12) GROUP BY ALL)\n",
      "SELECT CAST(svysql_dom AS INTEGER) AS dom, CAST(svysql_idx AS INTEGER) AS idx,",
      "svysql_q AS q FROM svysql_k LEFT JOIN svysql_a USING (svysql_dom)"),
    domain_ids_sql(design, by, where), rows, join_sql("svysql_k", g, "JOIN"), asked)
  run_query(con, sql)
}

# The same design with columns svysql_z1, svysql_z2, ... that say whether y is at or
# below the quantile of the row's domain
flag_below <- function(design, y, by, where, q) {
  con <- design$con
  z <- paste0("svysql_z", seq_len(ncol(q)))
  qn <- paste0("svysql_q", seq_len(ncol(q)))
  g <- keys_as("g", by)
  flag <- sprintf("CASE WHEN %s THEN CAST(%s <= %s AS DOUBLE) END AS %s",
                  present_sql(con, y, design$types), as_double_sql(con, y), qn, z)
  if (nrow(q)) {
    vals <- do.call(values_sql, c(list(seq_len(nrow(q))),
                                  lapply(seq_len(ncol(q)), function(k) q[, k])))
  } else {
    vals <- do.call(values_sql, c(list(0L), rep(list(NA_real_), ncol(q))))
  }
  on <- if (length(by)) {
    paste("LEFT JOIN svysql_t ON", paste(sprintf("svysql_src.%s = svysql_t.%s",
                                                 quote_id(con, by), g), collapse = " AND "))
  } else "CROSS JOIN svysql_t"
  design$from <- sprintf(
    paste("(WITH svysql_t AS (SELECT * FROM (%s) JOIN (VALUES %s) AS svysql_v(svysql_dom, %s)",
          "USING (svysql_dom)) SELECT svysql_src.*, %s FROM %s AS svysql_src %s)"),
    domain_ids_sql(design, by, where), vals, cols(qn), cols(flag), design$from, on)
  design$types <- c(design$types, stats::setNames(rep("DOUBLE", length(z)), z))
  design
}
