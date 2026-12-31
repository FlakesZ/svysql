#' Means, totals, proportions and ratios
#'
#' Design-based estimates, with standard errors, for the whole population or for any
#' number of domains. Everything is computed in one query inside 'DuckDB'.
#'
#' @section Domains:
#' `by` and `where` define domains. They never remove clusters or strata from the
#' variance: a PSU without domain members still counts, with a sum of zero. Never
#' filter the data before creating the design; use `where`.
#'
#' Rows with a missing value in a `by` column belong to no domain and are left out.
#' So are rows where `where` is false or unknown. Domains without rows do not appear
#' in the result. Without `by`, the result always has its row, and it is `NA` when no
#' row matches.
#'
#' @section Missing values:
#' `NULL` and `NaN` are missing. With `na_rm = FALSE`, a domain with any missing value
#' gets `NA`, and the other domains are not affected. With `na_rm = TRUE`, rows with
#' missing values are treated as being outside the domain, so totals refer to people
#' with an answer. In a ratio, a row is missing if either column is. `n_missing` always
#' says how many rows were missing.
#'
#' @section Confidence intervals:
#' Intervals use the t distribution: estimate plus or minus the quantile times the
#' standard error. `df = "design"` uses the degrees of freedom of the whole sample.
#' `df = "domain"` counts only PSUs and strata where the domain has rows with positive
#' weight, which gives wider and usually safer intervals for domains found in few
#' PSUs. A number, including `Inf` for the normal distribution, is used as given. For
#' proportions, `ci = "logit"` keeps the limits between 0 and 1, and gives `NA` when
#' the estimate is 0 or 1.
#'
#' @section Design effect:
#' `deff = TRUE` compares the variance with a simple random sample without
#' replacement of the same number of rows; `"replace"` with one drawn with
#' replacement. Rows with weight zero are not counted. The definitions are the ones
#' used by the 'survey' package. Not available for replicate weights.
#'
#' @param design An object made by [svysql_design()] or [svysql_repdesign()].
#' @param y Name of the column to estimate. Must be numeric or logical, except in
#'   `svysql_prop()`, where it can be any category.
#' @param num,den Names of the columns in the numerator and denominator.
#' @param by Names of columns that define domains. Each combination found in the data
#'   is a domain.
#' @param where Domain as SQL text, such as `"age >= 18 AND sex = 'F'"`. Several
#'   strings are joined with AND. It is run as given: do not build it from untrusted
#'   text.
#' @param na_rm Leave out rows with missing values? See below.
#' @param level Confidence level.
#' @param df Degrees of freedom: `"design"`, `"domain"` or a number.
#' @param deff Add the design effect? `FALSE`, `TRUE` or `"replace"`.
#' @param ci Type of confidence interval for proportions.
#'
#' @return A data frame with one row per domain (per domain and category in
#'   `svysql_prop()`), sorted by domain, with the columns:
#' \describe{
#'   \item{the `by` columns}{With their own names.}
#'   \item{`level`}{Only in `svysql_prop()`: the category, as text. Categories seen in
#'     some domain appear in all of them, with a proportion of zero if needed.}
#'   \item{`estimate`, `se`}{Estimate and standard error.}
#'   \item{`cv`}{Coefficient of variation, `se / abs(estimate)`.}
#'   \item{`ci_low`, `ci_high`, `df`}{Confidence interval and its degrees of freedom.}
#'   \item{`n`}{Rows used, not weighted. In `svysql_prop()`, the rows behind the
#'     denominator.}
#'   \item{`n_level`}{Only in `svysql_prop()`: rows in the category.}
#'   \item{`n_missing`}{Rows of the domain with missing values.}
#'   \item{`deff`}{Only if asked for.}
#' }
#' @name svysql_estimates
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb())
#' DBI::dbWriteTable(con, "toy", toy_survey)
#' design <- svysql_design(con, "toy", weights = "weight", ids = "town",
#'                         strata = "stratum", fpc = "n_towns", nest = TRUE)
#'
#' svysql_mean(design, "income", by = c("stratum", "age_group"), na_rm = TRUE)
#' svysql_total(design, "members")
#' svysql_prop(design, "transport", where = "age_group = '60+'", na_rm = TRUE)
#' svysql_ratio(design, "food", "income", by = "employed", na_rm = TRUE)
#'
#' DBI::dbDisconnect(con, shutdown = TRUE)
NULL

#' @rdname svysql_estimates
#' @export
svysql_mean <- function(design, y, by = NULL, where = NULL, na_rm = FALSE,
                        level = 0.95, df = "design", deff = FALSE) {
  estimate_number(design, y, NULL, by, where, na_rm, level, df, deff, "mean", "y")
}

#' @rdname svysql_estimates
#' @export
svysql_total <- function(design, y, by = NULL, where = NULL, na_rm = FALSE,
                         level = 0.95, df = "design", deff = FALSE) {
  estimate_number(design, y, NULL, by, where, na_rm, level, df, deff, "total", "y")
}

#' @rdname svysql_estimates
#' @export
svysql_ratio <- function(design, num, den, by = NULL, where = NULL, na_rm = FALSE,
                         level = 0.95, df = "design", deff = FALSE) {
  estimate_number(design, num, den, by, where, na_rm, level, df, deff, "ratio", "num")
}

#' @rdname svysql_estimates
#' @export
svysql_prop <- function(design, y, by = NULL, where = NULL, na_rm = FALSE,
                        level = 0.95, df = "design", deff = FALSE,
                        ci = c("wald", "logit")) {
  ci <- match.arg(ci)
  check_args(design, by, na_rm, level, df, deff, extra = c("level", "n_level"))
  check_columns(y, "y", design$types, 1L)
  is_rep <- inherits(design, "svysql_repdesign")
  tt <- if (is_rep) rep_levels(design, y, by, where) else
    taylor_levels(design, y, by, where)
  rows <- tt$rows
  dom <- tt$domains
  n_dom <- nrow(dom)

  lev <- rows[!is.na(rows$lev), , drop = FALSE]
  ids <- sort(unique(lev$lev))
  labels <- lev$l[match(ids, lev$lev)]
  n_lev <- length(ids)
  if (n_dom == 0 || n_lev == 0) {
    # nothing answered: keep one row per domain
    miss <- if (is_rep) sum_by(rows$ln, rows$dom, n_dom) else
      sum_by(rows$nm, rows$dom, n_dom)
    k <- if (length(by)) n_dom else 1
    if (!length(miss)) miss <- numeric(k)
    na <- rep(NA_real_, k)
    if (!length(by)) dom <- data.frame(row.names = 1L)
    return(finish(dom, na, na, numeric(k), miss, resolve_df(df, design, na),
                  level, deff, na, level_col = rep(NA_character_, k),
                  n_level = numeric(k)))
  }

  unit <- (lev$dom - 1L) * n_lev + match(lev$lev, ids)
  n_units <- n_dom * n_lev
  each_dom <- rep(seq_len(n_dom), each = n_lev)
  per_unit <- function(x) {
    out <- numeric(n_units)
    out[unit] <- x
    out
  }
  lw <- per_unit(lev$lw)
  ln <- per_unit(lev$ln)
  dw <- sum_by(lw, each_dom, n_dom)
  n <- sum_by(ln, each_dom, n_dom)
  p <- lw / dw[each_dom]
  p[!is.finite(p)] <- NA_real_

  if (is_rep) {
    miss <- sum_by(ifelse(is.na(rows$lev), rows$ln, 0), rows$dom, n_dom)
    b <- as.matrix(lev[grep("^b[0-9]+$", names(lev))])
    full <- matrix(0, n_units, ncol(b))
    full[unit, ] <- b
    den <- rowsum(full, each_dom)[each_dom, , drop = FALSE]
    v <- rep_variance(full / den - p, design)
    df_dom <- NULL
    np <- NULL
  } else {
    miss <- sum_by(ifelse(is.na(rows$nm), 0, rows$nm), rows$dom, n_dom)
    lev$keep <- seq_len(nrow(lev))
    v <- taylor_variance(lev, unit, n_units, design) / dw[each_dom]^2
    one <- !duplicated(lev[c("dom", "st")])
    df_dom <- domain_df(lev[one, ], n_dom)
    np <- sum_by(lev$np[one], lev$dom[one], n_dom)
  }

  d_eff <- if (!isFALSE(deff)) {
    design_effect(v, p * (1 - p), np[each_dom], dw[each_dom], 1, deff)
  }
  se <- sqrt(v)
  lost <- (miss > 0 & !na_rm)[each_dom] | is.na(p)
  p[lost] <- NA_real_
  se[lost] <- NA_real_
  finish(dom[each_dom, , drop = FALSE], p, se, n[each_dom], miss[each_dom],
         resolve_df(df, design, df_dom[each_dom]), level, deff, d_eff,
         level_col = rep(labels, n_dom), n_level = ln, ci = ci)
}

estimate_number <- function(design, y, x, by, where, na_rm, level, df, deff, stat, arg) {
  check_args(design, by, na_rm, level, df, deff)
  check_measure(design, y, x, arg, stat)
  a <- measure(design, y, x, by, where, centre = stat != "total")
  v <- measure_variance(a, design)
  d_eff <- if (!isFALSE(deff)) {
    sw <- a$add(a$rows$sw)
    s2 <- a$add(a$rows$e2) / sw
    # all three are compared as the variance of a total of residuals
    design_effect(v * a$size^2, s2, a$add(a$rows$np), sw, sw, deff)
  }
  se <- sqrt(v)
  lost <- lost_domains(a, na_rm)
  a$est[lost] <- NA_real_
  se[lost] <- NA_real_
  finish(a$dom, a$est, se, a$n, a$miss, resolve_df(df, design, a$df_dom), level, deff,
         d_eff)
}

check_measure <- function(design, y, x, arg, stat) {
  check_columns(y, arg, design$types, 1L)
  check_number(y, arg, design$types)
  if (stat == "ratio") {
    check_columns(x, "den", design$types, 1L)
    check_number(x, "den", design$types)
  }
}

# Estimates by domain plus what is needed for a variance: rows per domain x stratum, or
# theta, the centred replicates. size is what the total of residuals is divided by.
measure <- function(design, y, x, by, where, centre) {
  is_rep <- inherits(design, "svysql_repdesign")
  tt <- (if (is_rep) rep_totals else taylor_totals)(design, y, x, by, where, centre)
  rows <- tt$rows
  if (any(!is.finite(c(rows$swy, rows$swx)))) {
    stop_("The sums are not finite. Check the columns for infinite or extremely large ",
          "values.")
  }
  dom <- tt$domains
  n_dom <- if (length(by)) nrow(dom) else 1L
  if (!length(by)) dom <- data.frame(row.names = 1L)
  add <- function(v) sum_by(v, rows$dom, n_dom)
  sy <- add(rows$swy)
  sx <- add(rows$swx)
  out <- list(dom = dom, n_dom = n_dom, rows = rows, add = add, n = add(rows$n),
              miss = add(rows$nm), est = if (centre) sy / sx else sy,
              size = if (centre) sx else rep(1, n_dom))
  if (is_rep) {
    k <- seq_along(design$repweights)
    b <- as.matrix(rows[paste0("b", k)])
    theta <- matrix(NA_real_, n_dom, length(k))
    theta[rows$dom, ] <- if (centre) b / as.matrix(rows[paste0("a", k)]) else b - rows$swy
    out$theta <- theta
  } else {
    out$df_dom <- domain_df(rows, n_dom)
  }
  out
}

measure_variance <- function(a, design) {
  if (!is.null(a$theta)) return(rep_variance(a$theta, design))
  a$rows$keep <- seq_len(nrow(a$rows))
  taylor_variance(a$rows, a$rows$dom, a$n_dom, design) / a$size^2
}

lost_domains <- function(a, na_rm) {
  a$n == 0 | (a$miss > 0 & !na_rm) | !is.finite(a$est)
}

# v: variance of the estimate times mult^2; s2: weighted variance with divisor sw
design_effect <- function(v, s2, np, sw, mult, deff) {
  srs <- s2 * ifelse(np > 1, np / (np - 1), NA_real_) / np * mult^2
  if (isTRUE(deff)) {
    small <- !is.na(sw) & sw < np
    if (any(small)) {
      warning("Some domains have more rows than their estimated population size, so ",
              "`deff` is NA. Are the weights scaled? Try `deff = \"replace\"`.",
              call. = FALSE)
    }
    srs <- srs * ifelse(small, NA_real_, (sw - np) / sw)
  }
  out <- v / srs
  out[!is.finite(out)] <- NA_real_
  out
}

domain_df <- function(rows, n_dom) {
  pmax(0, sum_by(rows$mp, rows$dom, n_dom) -
         sum_by(as.numeric(rows$mp > 0), rows$dom, n_dom))
}

resolve_df <- function(df, design, df_dom) {
  if (is.numeric(df)) return(df)
  if (df == "domain") return(df_dom)
  design$df
}

check_args <- function(design, by, na_rm, level, df, deff, extra = NULL) {
  check_design(design)
  check_flag(na_rm, "na_rm")
  if (!is.numeric(level) || length(level) != 1 || is.na(level) || level <= 0 || level >= 1) {
    stop_("`level` must be between 0 and 1.")
  }
  if (is.character(df)) {
    if (length(df) != 1 || !df %in% c("design", "domain")) {
      stop_("`df` must be \"design\", \"domain\" or a number.")
    }
  } else if (!is.numeric(df) || length(df) != 1 || is.na(df) || df <= 0) {
    stop_("`df` must be \"design\", \"domain\" or a positive number.")
  }
  if (!(is.logical(deff) && length(deff) == 1 && !is.na(deff)) &&
      !identical(deff, "replace")) {
    stop_("`deff` must be FALSE, TRUE or \"replace\".")
  }
  if (inherits(design, "svysql_repdesign")) {
    if (!isFALSE(deff)) stop_("`deff` is not available for replicate weights.")
    if (identical(df, "domain")) {
      stop_("`df = \"domain\"` is not available for replicate weights.")
    }
  }
  if (!is.null(by)) {
    check_columns(by, "by", design$types)
    if (anyDuplicated(tolower(by))) stop_("`by` has repeated columns.")
    used <- c("estimate", "se", "cv", "ci_low", "ci_high", "df", "n", "n_missing",
              if (!isFALSE(deff)) "deff", extra)
    clash <- by[tolower(by) %in% used]
    if (length(clash)) {
      stop_("`by`: \"", clash[1], "\" is also the name of a column of the result. ",
            "Rename it, for example in a view.")
    }
  }
}

finish <- function(dom, est, se, n, miss, df, level, deff, d_eff,
                   level_col = NULL, n_level = NULL, ci = "wald") {
  k <- length(est)
  df <- rep_len(as.numeric(df), k)
  q <- rep(NA_real_, k)
  ok <- !is.na(df) & df > 0
  q[ok] <- stats::qt(1 - (1 - level) / 2, df[ok])
  if (ci == "logit") {
    inside <- !is.na(est) & est > 0 & est < 1
    half <- rep(NA_real_, k)
    half[inside] <- (q * se)[inside] / (est * (1 - est))[inside]
    mid <- rep(NA_real_, k)
    mid[inside] <- stats::qlogis(est[inside])
    low <- stats::plogis(mid - half)
    high <- stats::plogis(mid + half)
  } else {
    low <- est - q * se
    high <- est + q * se
  }
  cv <- ifelse(est == 0, NA_real_, se / abs(est))
  out <- data.frame(estimate = est, se = se, cv = cv, ci_low = low, ci_high = high,
                    df = df, n = n)
  if (!is.null(n_level)) out$n_level <- n_level
  out$n_missing <- miss
  if (!isFALSE(deff)) out$deff <- ifelse(is.na(est), NA_real_, rep_len(d_eff %||% NA_real_, k))
  if (!is.null(level_col)) out <- cbind(data.frame(level = level_col), out)
  if (ncol(dom)) {
    nms <- names(dom)
    out <- cbind(dom, out)
    names(out)[seq_along(nms)] <- nms
  }
  rownames(out) <- NULL
  out
}
