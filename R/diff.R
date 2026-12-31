#' Differences between groups
#'
#' Compares groups of the same survey: women and men, regions, quarters. The standard
#' error takes into account that groups can share clusters, which the standard errors
#' of the separate estimates do not.
#'
#' @section Which groups are compared:
#' The groups are the values of `between`, in increasing order. Each row of the result
#' is `group` minus `reference`.
#'
#' * `pairs = "reference"`: every group against one, which is `reference` or, if not
#'   given, the first.
#' * `pairs = "previous"`: every group against the one before it, for periods.
#' * `pairs = "all"`: all pairs, the later group minus the earlier one.
#'
#' With `by`, the comparisons are made inside each domain. A pair is left out where one
#' of its groups has no rows.
#'
#' @section Comparing periods:
#' With [svysql_design()], the periods must be in the same source, and a cluster that is
#' in both must have the same code in both. With replicate weights, replicate 1 of one
#' period must come from the same draw as replicate 1 of the other, and so on. If the
#' survey does not say so, do not assume it: the standard error would be wrong.
#' The quarters of 2025 of the Brazilian PNAD Contínua, for example, behave as separate
#' draws: comparisons inside a quarter are fine, but between quarters the overlap of the
#' sample is ignored.
#'
#' @section Several comparisons:
#' `p_value` is for one comparison, with a t test of no difference. It is not adjusted
#' for many comparisons; see [stats::p.adjust()].
#'
#' @inheritParams svysql_estimates
#' @param y Name of the column to compare. Must be numeric or logical. For the
#'   proportion of a category, use a column that is 1 in the category and 0 outside.
#' @param between Name of the column with the groups.
#' @param stat `"mean"`, `"total"` or `"ratio"`.
#' @param den Name of the column in the denominator. Only for `stat = "ratio"`.
#' @param pairs Which pairs to compare. See below.
#' @param reference The group to compare with. Only for `pairs = "reference"`.
#' @param df Degrees of freedom: `"design"`, `"domain"` (PSUs and strata where either
#'   group has rows) or a number.
#'
#' @return A data frame with one row per pair (per domain and pair with `by`):
#' \describe{
#'   \item{the `by` columns}{With their own names.}
#'   \item{`group`, `reference`}{The two groups.}
#'   \item{`estimate`, `se`}{The difference and its standard error.}
#'   \item{`ci_low`, `ci_high`, `df`}{Confidence interval and its degrees of freedom.}
#'   \item{`p_value`}{Two-sided t test of no difference.}
#'   \item{`estimate_group`, `estimate_reference`}{The two estimates.}
#'   \item{`n_group`, `n_reference`}{Rows used, not weighted.}
#'   \item{`n_missing`}{Rows of the two groups with missing values.}
#' }
#' @seealso [svysql_mean()]
#' @export
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb())
#' DBI::dbWriteTable(con, "toy", toy_survey)
#' design <- svysql_design(con, "toy", weights = "weight", ids = "town",
#'                         strata = "stratum", fpc = "n_towns", nest = TRUE)
#'
#' svysql_diff(design, "income", between = "age_group", na_rm = TRUE)
#' svysql_diff(design, "income", between = "employed", by = "stratum", na_rm = TRUE)
#'
#' DBI::dbDisconnect(con, shutdown = TRUE)
svysql_diff <- function(design, y, between, by = NULL, stat = c("mean", "total", "ratio"),
                        den = NULL, pairs = c("reference", "previous", "all"),
                        reference = NULL, where = NULL, na_rm = FALSE, level = 0.95,
                        df = "design") {
  stat <- match.arg(stat)
  pairs <- match.arg(pairs)
  check_args(design, by, na_rm, level, df, FALSE,
             extra = c("group", "reference", "p_value", "estimate_group",
                       "estimate_reference", "n_group", "n_reference"))
  check_measure(design, y, den, "y", stat)
  if (stat != "ratio" && !is.null(den)) stop_("`den` is only for `stat = \"ratio\"`.")
  check_columns(between, "between", design$types, 1L)
  if (tolower(between) %in% tolower(by)) stop_("`between` cannot also be in `by`.")
  if (!is.null(reference)) {
    if (pairs != "reference") stop_("`reference` is only for `pairs = \"reference\"`.")
    if (length(reference) != 1 || is.na(reference)) stop_("`reference` must be one value.")
  }

  keys <- c(by, between)
  centre <- stat != "total"
  a <- measure(design, y, den, keys, where, centre)
  grp <- a$dom[[length(keys)]]
  p <- group_pairs(a$dom[seq_along(by)], grp, pairs, reference)
  i <- p$group
  j <- p$reference
  k <- length(i)

  if (!is.null(a$theta)) {
    v <- if (k) rep_variance(a$theta[i, , drop = FALSE] - a$theta[j, , drop = FALSE],
                             design) else numeric()
    df_dom <- NULL
  } else {
    rows <- if (is.null(design$ids)) pair_rows(a, i, j) else
      pair_rows_sql(a, i, j, design, y, den, keys, where, centre)
    rows$keep <- seq_len(nrow(rows))
    v <- taylor_variance(rows, rows$dom, k, design)
    df_dom <- domain_df(rows, k)
  }

  bad <- lost_domains(a, na_rm)
  est <- a$est
  est[bad] <- NA_real_
  d <- est[i] - est[j]
  se <- sqrt(v)
  se[is.na(d)] <- NA_real_
  miss <- a$miss[i] + a$miss[j]
  dom <- a$dom[i, seq_along(by), drop = FALSE]
  r <- finish(dom, d, se, a$n[i], miss, resolve_df(df, design, df_dom), level, FALSE, NULL)
  # no variation at all: a t test says nothing
  t <- ifelse(se > 0, abs(d) / se, NA_real_)
  ok <- !is.na(t) & !is.na(r$df) & r$df > 0
  pv <- rep(NA_real_, k)
  pv[ok] <- 2 * stats::pt(-t[ok], r$df[ok])
  out <- data.frame(group = grp[i], reference = grp[j],
                    r[c("estimate", "se", "ci_low", "ci_high", "df")], p_value = pv,
                    estimate_group = est[i], estimate_reference = est[j],
                    n_group = a$n[i], n_reference = a$n[j], n_missing = miss)
  if (length(by)) {
    out <- cbind(dom, out)
    names(out)[seq_along(by)] <- by
  }
  rownames(out) <- NULL
  out
}

# Row numbers of `cells` to compare. `cells` holds the domains, `grp` the group.
group_pairs <- function(cells, grp, pairs, reference) {
  lev <- sort(unique(grp), method = "radix")
  pos <- match(grp, lev)
  if (is.null(reference)) {
    ref <- 1L
  } else {
    ref <- match(as.character(reference), as.character(lev))
    if (is.na(ref)) {
      stop_("`reference`: no group \"", reference, "\". The groups are ",
            paste0("\"", utils_head(as.character(lev), 10), "\"", collapse = ", "),
            if (length(lev) > 10) ", ..." else "", ".")
    }
  }
  cell <- if (length(cells)) stratum_key(lapply_df(cells, as.character)) else
    rep("1", length(grp))
  cell <- match(cell, unique(cell))
  found <- lapply(split(seq_along(grp), cell), function(r) {
    if (pairs == "all") {
      m <- which(upper.tri(diag(length(r))), arr.ind = TRUE)
      return(cbind(r[m[, 2]], r[m[, 1]]))
    }
    want <- if (pairs == "previous") pos[r] - 1L else rep(ref, length(r))
    other <- r[match(want, pos[r])]
    keep <- !is.na(other) & other != r
    cbind(r[keep], other[keep])
  })
  m <- do.call(rbind, c(list(matrix(integer(), 0, 2)), found))
  list(group = m[, 1], reference = m[, 2])
}

lapply_df <- function(x, f) {
  x[] <- lapply(x, f)
  x
}

# Rows are the PSUs, so the two groups share none. The sums of the two groups in each
# stratum give the sums of both together.
pair_rows <- function(a, i, j) {
  k <- length(i)
  side <- function(d, sign) {
    r <- a$rows
    hit <- split(seq_len(nrow(r)), factor(r$dom, levels = seq_len(a$n_dom)))[d]
    r <- r[unlist(hit, use.names = FALSE), , drop = FALSE]
    pair <- rep(seq_len(k), lengths(hit))
    scale <- sign / a$size[d][pair]
    data.frame(dom = pair, st = r$st, m = r$m, mp = r$mp, s1 = r$s1 * scale,
               ss = r$ss * scale^2)
  }
  long <- rbind(side(i, 1), side(j, -1))
  if (!nrow(long)) return(long)
  id <- paste(long$dom, long$st)
  id <- match(id, unique(id))
  both <- long[!duplicated(id), c("dom", "st")]
  s <- rowsum(as.matrix(long[c("m", "mp", "s1", "ss")]), id)
  both[c("m", "mp", "s1", "ss")] <- as.data.frame(s)
  # spread of the group means around the mean of both
  own <- ifelse(long$m > 0, long$s1 / long$m, 0)
  all <- ifelse(both$m > 0, both$s1 / both$m, 0)
  both$ss <- both$ss + rowsum(long$m * (own - all[id])^2, id)[, 1]
  both
}

# PSUs can hold rows of both groups, so the difference is taken inside each PSU
pair_rows_sql <- function(a, i, j, design, y, x, keys, where, centre) {
  if (!length(i)) return(data.frame(dom = integer(), st = integer(), m = numeric(),
                                    mp = numeric(), s1 = numeric(), ss = numeric()))
  g <- keys_as("g", keys)
  h <- keys_as("h", design$strata)
  coef <- c(1 / a$size[i], -1 / a$size[j])
  coef[!is.finite(coef)] <- 0
  who <- values_sql(rep(seq_along(i), 2), c(i, j), coef)
  sql <- sprintf(
    paste("%s,\nsvysql_k AS (SELECT *, DENSE_RANK() OVER (ORDER BY %s) AS svysql_dom",
          "FROM svysql_p),\n",
          "svysql_q AS (SELECT %s FROM svysql_k JOIN (VALUES %s)",
          "AS svysql_v(svysql_pair, svysql_dom, svysql_coef) USING (svysql_dom)",
          "GROUP BY ALL)\nSELECT %s FROM (SELECT %s FROM svysql_q GROUP BY ALL)"),
    taylor_psus(design, y, x, keys, where, centre), cols(g),
    cols("svysql_pair", h, "svysql_c", "sum(svysql_n) AS svysql_n",
         "sum(svysql_np) AS svysql_np",
         "fsum(svysql_coef * svysql_u) AS svysql_u"),
    who,
    cols("svysql_pair AS svysql_dom", stratum_out(h),
         sprintf("svysql_%s", c("m", "mp", "s1", "ss"))),
    to_strata(c("svysql_pair", h), c("n", "np")))
  d <- run_query(design$con, sql)
  names(d) <- sub("^svysql_", "", names(d))
  d$dom <- as.integer(d$dom)
  d$st <- stratum_index(d, design)
  d
}

# rows of a VALUES list; doubles keep all their digits
values_sql <- function(...) {
  num <- function(v) {
    if (is.integer(v)) return(as.character(v))
    ifelse(is.finite(v), sprintf("%.17e", v), "NULL::DOUBLE")
  }
  paste0("(", do.call(paste, c(lapply(list(...), num), sep = ", ")), ")", collapse = ", ")
}
