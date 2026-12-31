#' Describe a stratified, clustered sample held in 'DuckDB'
#'
#' Records which columns hold the weights, strata, clusters and population sizes.
#' No row is copied to R: only the number of clusters per stratum is counted.
#'
#' @section How the variance is computed:
#' The package uses the ultimate cluster estimator. Every estimate is written as a
#' weighted sum of one value per row, those values are added up within each
#' primary sampling unit (PSU), and the variance comes from how the PSU sums vary
#' inside each stratum. Later sampling stages are not modelled: give the
#' first-stage unit in `ids`. With `fpc`, only the first-stage correction applies,
#' so with large sampling fractions in a multistage sample the variance is
#' understated; the 'survey' package handles that case.
#'
#' @section Strata with a single PSU:
#' One PSU says nothing about the variation inside its stratum, so you have to
#' choose what to do. The names follow the option `survey.lonely.psu` of the
#' 'survey' package:
#' \describe{
#'   \item{`"fail"`}{Stop with an error (default).}
#'   \item{`"remove"`, `"certainty"`}{The stratum adds nothing to the variance.
#'     Use `"certainty"` when the PSU was taken with probability one.}
#'   \item{`"adjust"`}{Compare the PSU with the average over all PSUs instead of
#'     its stratum average.}
#'   \item{`"average"`}{Assume the stratum adds as much as the average of the
#'     others.}
#' }
#' In `"adjust"` and `"average"`, the averages run over the strata where the domain
#' has rows, as in 'survey'. This option is about strata with one PSU in the *whole
#' sample*. A stratum with several PSUs, only one of them with domain members, needs
#' no special treatment. A stratum fully sampled according to `fpc` adds no
#' variance and never triggers the error.
#'
#' @param con A 'DuckDB' connection, or a 'dbplyr' table made with
#'   `dplyr::tbl()`; in that case leave `from` out.
#' @param from Where the data is. A string is a table or view name, always quoted.
#'   Use `DBI::Id()` for a table in another schema and `DBI::SQL()` for anything
#'   else, such as `DBI::SQL("read_parquet('survey/*.parquet')")` or a `SELECT`.
#'   The SQL is run as given, so do not build it from untrusted text.
#' @param weights Name of the column with sampling weights. Missing, infinite and
#'   negative weights are errors. Rows with weight zero are kept in the design.
#' @param ids Name of the column that identifies the PSU. `NULL` means that each
#'   row was sampled on its own.
#' @param strata Name of the column with the strata. With two or more names, each
#'   combination is a stratum, for example `c("year", "stratum")`. `NULL` means no
#'   stratification.
#' @param fpc Name of the column with the finite population correction. Either the
#'   number of PSUs in the stratum in the population (all values 1 or more) or the
#'   fraction sampled (all values 1 or less). `NULL` means sampling with
#'   replacement.
#' @param nest `TRUE` when PSU codes restart in each stratum. With `FALSE`, a code
#'   found in two strata is an error, because it is often a mistake.
#' @param lonely_psu What to do with strata that have one PSU. See below.
#'
#' @return An object of class `svysql_design`. It keeps counts taken when it was
#'   created, so create it again if the data changes.
#' @references
#' Särndal, C.-E., Swensson, B. and Wretman, J. (1992). *Model Assisted Survey
#' Sampling*. Springer.
#'
#' Wolter, K. M. (2007). *Introduction to Variance Estimation*. 2nd ed. Springer.
#' @seealso [svysql_repdesign()] for replicate weights.
#' @export
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb())
#' DBI::dbWriteTable(con, "toy", toy_survey)
#'
#' design <- svysql_design(con, "toy", weights = "weight", ids = "town",
#'                         strata = "stratum", fpc = "n_towns", nest = TRUE)
#' design
#' svysql_mean(design, "income", by = "age_group", na_rm = TRUE)
#'
#' DBI::dbDisconnect(con, shutdown = TRUE)
svysql_design <- function(con, from = NULL, weights, ids = NULL, strata = NULL,
                          fpc = NULL, nest = FALSE,
                          lonely_psu = c("fail", "remove", "certainty", "adjust",
                                         "average")) {
  lonely_psu <- match.arg(lonely_psu)
  check_flag(nest, "nest")
  src <- resolve_source(con, from)
  con <- src$con
  types <- source_types(con, src$from)

  check_columns(weights, "weights", types, 1L)
  check_number(weights, "weights", types)
  if (length(ids) > 1) {
    stop_("`ids` takes one column, the first-stage unit (PSU). ",
          "Later stages are not used.")
  }
  if (!is.null(ids)) check_columns(ids, "ids", types, 1L)
  if (!is.null(strata)) check_columns(strata, "strata", types)
  if (!is.null(fpc)) {
    check_columns(fpc, "fpc", types, 1L)
    check_number(fpc, "fpc", types)
  }

  h <- keys_as("h", strata)
  w <- as_double_sql(con, weights)
  missing_of <- function(x) {
    if (is.null(x)) return("0")
    paste0("count(*) FILTER (WHERE NOT (",
           paste(present_sql(con, x, types), collapse = " AND "), "))")
  }
  f <- if (is.null(fpc)) "NULL" else as_double_sql(con, fpc)
  psu_level <- sprintf(paste(
    "SELECT %s FROM %s GROUP BY ALL"),
    cols(if (length(h)) sprintf("%s AS %s", quote_id(con, strata), h),
         if (!is.null(ids)) sprintf("%s AS svysql_c", quote_id(con, ids)),
         "count(*) AS svysql_n",
         sprintf("count(*) FILTER (WHERE %s > 0) AS svysql_np", w),
         sprintf("%s AS svysql_naw", missing_of(weights)),
         sprintf("count(*) FILTER (WHERE %1$s < 0 OR isinf(%1$s)) AS svysql_badw", w),
         sprintf("%s AS svysql_nai", missing_of(ids)),
         sprintf("%s AS svysql_nah", missing_of(strata)),
         sprintf("%s AS svysql_naf", missing_of(fpc)),
         sprintf("min(%s) AS svysql_fmin", f),
         sprintf("max(%s) AS svysql_fmax", f)),
    src$from)
  sum_of <- function(x) sprintf("CAST(sum(svysql_%1$s) AS DOUBLE) AS %1$s", x)
  sql <- sprintf(
    paste("WITH svysql_p AS (%s)",
          "SELECT %s FROM svysql_p GROUP BY ALL"),
    psu_level,
    cols(if (length(h)) sprintf("CAST(%1$s AS VARCHAR) AS %1$s", h),
         sum_of("n"),
         if (is.null(ids)) c("CAST(sum(svysql_n) AS DOUBLE) AS nh",
                             "CAST(sum(svysql_np) AS DOUBLE) AS nh_pos")
         else c("CAST(count(*) AS DOUBLE) AS nh",
                "CAST(count(*) FILTER (WHERE svysql_np > 0) AS DOUBLE) AS nh_pos"),
         if (!is.null(ids)) paste("CAST((SELECT count(DISTINCT svysql_c)",
                                  "FROM svysql_p) AS DOUBLE) AS n_codes"),
         sum_of(c("naw", "badw", "nai", "nah", "naf")),
         "min(svysql_fmin) AS fmin", "max(svysql_fmax) AS fmax"))
  st <- run_query(con, sql)

  if (!nrow(st) || !isTRUE(sum(st$n) > 0)) stop_("The data has no rows.")
  fail_missing <- function(k, arg, what) {
    if (sum(k) > 0) {
      stop_(format(sum(k), big.mark = ","), " row(s) with missing ", what, " (`", arg,
            "`). Fix or remove them before creating the design.")
    }
  }
  fail_missing(st$naw, "weights", "weight")
  fail_missing(st$nai, "ids", "PSU")
  fail_missing(st$nah, "strata", "stratum")
  fail_missing(st$naf, "fpc", "population size")
  if (sum(st$badw) > 0) {
    stop_(format(sum(st$badw), big.mark = ","), " row(s) with a negative or infinite weight.")
  }
  if (!is.null(ids) && !is.null(strata) && !nest && st$n_codes[1] < sum(st$nh)) {
    stop_("Some PSU codes appear in more than one stratum. If the codes restart in ",
          "each stratum, use `nest = TRUE`.")
  }

  st$key <- stratum_key(st[h])
  st$label <- if (length(h)) do.call(paste, c(unname(st[h]), sep = " / ")) else "1"
  st$f <- fpc_factor(st, fpc)
  st$lonely <- st$nh == 1 & st$f > 1e-7
  if (lonely_psu == "fail" && any(st$lonely)) {
    who <- st$label[st$lonely]
    stop_(length(who), " stratum(s) with a single PSU: ",
          paste(utils_head(who, 5), collapse = ", "),
          if (length(who) > 5) ", ..." else "",
          ". Choose `lonely_psu`; see `?svysql_design`.")
  }

  structure(
    list(con = con, from = src$from, types = types, weights = weights, ids = ids,
         strata = strata, fpc = fpc, nest = nest, lonely_psu = lonely_psu,
         st = st[c("key", "label", "nh", "nh_pos", "f", "lonely")], n = sum(st$n),
         df = max(0, sum(st$nh_pos) - sum(st$nh_pos > 0))),
    class = "svysql_design"
  )
}

utils_head <- function(x, n) x[seq_len(min(n, length(x)))]

check_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    stop_("`", arg, "` must be TRUE or FALSE.")
  }
}

# Unambiguous key even when the values contain separators
stratum_key <- function(x) {
  if (!length(x)) return(rep("1", nrow(x)))
  if (!nrow(x)) return(character())
  do.call(paste0, lapply(x, function(v) paste0(nchar(v, "bytes"), ":", v, ";")))
}

# 1 - sampling fraction, per stratum
fpc_factor <- function(st, fpc) {
  if (is.null(fpc)) return(rep(1, nrow(st)))
  if (any(st$fmin != st$fmax)) {
    stop_("`fpc` must be constant inside each stratum. It varies in: ",
          paste(utils_head(st$label[st$fmin != st$fmax], 5), collapse = ", "), ".")
  }
  v <- st$fmin
  if (any(v < 0)) stop_("`fpc` cannot be negative.")
  if (all(v <= 1)) return(1 - v)
  if (any(v < 1)) {
    stop_("`fpc` mixes population sizes (1 or more) and fractions (below 1).")
  }
  if (any(v < st$nh)) {
    stop_("`fpc` is smaller than the number of sampled PSUs in: ",
          paste(utils_head(st$label[v < st$nh], 5), collapse = ", "), ".")
  }
  1 - st$nh / v
}

#' Describe a sample with replicate weights held in 'DuckDB'
#'
#' For surveys that publish replicate weights in place of strata and clusters.
#' All replicates and all domains are computed in one query.
#'
#' With replicate estimates \eqn{\theta_1, \ldots, \theta_R}{theta_1, ..., theta_R},
#' the variance is \eqn{scale \sum_r rscales_r (\theta_r - c)^2}{scale * sum(rscales
#' * (theta_r - c)^2)}. The centre \eqn{c} is the full-sample estimate when
#' `mse = TRUE` and the mean of the replicates with positive `rscales` when
#' `mse = FALSE`.
#'
#' Default factors, for \eqn{R} replicates:
#'
#' | `type` | `scale` | `rscales` |
#' |---|---|---|
#' | `"BRR"` | 1/R (fixed) | 1 |
#' | `"Fay"` | 1/(R(1 - rho)^2) (fixed) | 1 |
#' | `"JK1"` | (R - 1)/R | 1 |
#' | `"JKn"` | 1 | must be given |
#' | `"bootstrap"` | 1/(R - 1) | 1 |
#' | `"other"` | must be given | 1 |
#'
#' Always check the survey's documentation: many surveys publish their own factors.
#'
#' @inheritParams svysql_design
#' @param weights Name of the column with the full-sample weights.
#' @param repweights Names of the columns with the replicate weights.
#' @param type Replication method.
#' @param scale,rscales Overall factor, and factor for each replicate (one number
#'   or one per replicate).
#' @param rho Fay's coefficient, from 0 up to (not including) 1. Only for
#'   `type = "Fay"`.
#' @param mse Centre on the full-sample estimate? `FALSE` is also the usual default
#'   in the 'survey' package.
#' @param combined_weights `TRUE` when the replicate weights already include the
#'   sampling weight, as in most published files. `FALSE` when they are multipliers.
#' @param df Degrees of freedom for confidence intervals. The default is the number
#'   of replicates minus one. That is too many when the replicates carry less
#'   information, as in a stratified jackknife, where it should be the number of PSUs
#'   minus the number of strata. The 'survey' package finds it from the rank of the
#'   weight matrix, which this package does not compute.
#'
#' @return An object of classes `svysql_repdesign` and `svysql_design`.
#' @export
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' # Delete-one-town jackknife for one stratum of the made-up survey
#' coast <- subset(toy_survey, stratum == "coast")
#' for (k in 1:6) {
#'   coast[[paste0("rep", k)]] <- coast$weight * (coast$town != k) * 6 / 5
#' }
#' con <- DBI::dbConnect(duckdb::duckdb())
#' DBI::dbWriteTable(con, "coast", coast)
#'
#' design <- svysql_repdesign(con, "coast", weights = "weight",
#'                            repweights = paste0("rep", 1:6), type = "JK1")
#' svysql_mean(design, "rooms", by = "age_group")
#'
#' DBI::dbDisconnect(con, shutdown = TRUE)
svysql_repdesign <- function(con, from = NULL, weights, repweights,
                             type = c("BRR", "Fay", "JK1", "JKn", "bootstrap", "other"),
                             scale = NULL, rscales = NULL, rho = NULL, mse = FALSE,
                             combined_weights = TRUE, df = NULL) {
  if (missing(type)) stop_("`type` is missing. Choose the replication method.")
  type <- match.arg(type)
  check_flag(mse, "mse")
  check_flag(combined_weights, "combined_weights")
  src <- resolve_source(con, from)
  con <- src$con
  types <- source_types(con, src$from)
  check_columns(weights, "weights", types, 1L)
  check_number(weights, "weights", types)
  check_columns(repweights, "repweights", types)
  if (anyDuplicated(tolower(repweights))) stop_("`repweights` has repeated columns.")
  for (r in repweights) check_number(r, "repweights", types)

  R <- length(repweights)
  if (R < 2) stop_("At least two replicate weights are needed.")
  fac <- rep_factors(type, R, scale, rscales, rho)

  if (is.null(df)) df <- R - 1
  if (!is.numeric(df) || length(df) != 1 || is.na(df) || df <= 0) {
    stop_("`df` must be one positive number.")
  }

  w <- as_double_sql(con, weights)
  bad <- function(x) {
    sprintf("count(*) FILTER (WHERE NOT %s OR isinf(%s))",
            present_sql(con, x, types), as_double_sql(con, x))
  }
  chk <- run_query(con, sprintf(
    paste("SELECT CAST(count(*) AS DOUBLE) AS n, CAST(%s AS DOUBLE) AS naw,",
          "CAST(count(*) FILTER (WHERE %s < 0) AS DOUBLE) AS neg,",
          "CAST(%s AS DOUBLE) AS nar FROM %s"),
    bad(weights), w, paste(bad(repweights), collapse = " + "), src$from))
  if (chk$n == 0) stop_("The data has no rows.")
  if (chk$naw > 0) stop_(chk$naw, " row(s) with a missing or infinite weight (`weights`).")
  if (chk$neg > 0) stop_(chk$neg, " row(s) with a negative weight (`weights`).")
  if (chk$nar > 0) stop_(chk$nar, " missing or infinite value(s) in `repweights`.")

  structure(
    list(con = con, from = src$from, types = types, weights = weights,
         repweights = repweights, type = type, scale = fac$scale,
         rscales = fac$rscales, rho = rho, mse = mse,
         combined_weights = combined_weights, n = chk$n, df = df),
    class = c("svysql_repdesign", "svysql_design")
  )
}

rep_factors <- function(type, R, scale, rscales, rho) {
  number <- function(x, arg, n = 1) {
    if (!is.null(x) && (!is.numeric(x) || !length(x) %in% n || anyNA(x) || any(x < 0))) {
      stop_("`", arg, "` must be ", if (length(n) > 1) "one number, or one per replicate,"
            else "one number,", " and not negative.")
    }
  }
  number(scale, "scale")
  number(rscales, "rscales", c(1, R))
  if (type == "Fay") {
    number(rho, "rho")
    if (is.null(rho) || rho >= 1) stop_("`type = \"Fay\"` needs `rho`, from 0 to below 1.")
  } else if (!is.null(rho)) {
    stop_("`rho` is only for `type = \"Fay\"`.")
  }
  if (type %in% c("BRR", "Fay") && !is.null(scale)) {
    stop_("`scale` is fixed for type \"", type, "\". Use `type = \"other\"` to set it.")
  }
  if (type == "JKn" && is.null(rscales)) stop_("`type = \"JKn\"` needs `rscales`.")
  if (type == "other" && is.null(scale)) stop_("`type = \"other\"` needs `scale`.")
  if (is.null(scale)) {
    scale <- switch(type, BRR = 1 / R, Fay = 1 / (R * (1 - rho)^2),
                    JK1 = (R - 1) / R, JKn = 1, bootstrap = 1 / (R - 1))
  }
  if (is.null(rscales)) rscales <- 1
  list(scale = scale, rscales = rep_len(rscales, R))
}

#' Degrees of freedom of a design
#'
#' For [svysql_design()], the number of PSUs with positive weight minus the number of
#' strata that have such PSUs. For [svysql_repdesign()], the value of `df`.
#'
#' @param design An object made by [svysql_design()] or [svysql_repdesign()].
#' @return One number.
#' @export
#' @examplesIf requireNamespace("duckdb", quietly = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb())
#' DBI::dbWriteTable(con, "toy", toy_survey)
#' svysql_degf(svysql_design(con, "toy", "weight", ids = "town", strata = "stratum",
#'                           nest = TRUE))
#' DBI::dbDisconnect(con, shutdown = TRUE)
svysql_degf <- function(design) {
  check_design(design)
  design$df
}

check_design <- function(design) {
  if (!inherits(design, "svysql_design")) {
    stop_("`design` must come from `svysql_design()` or `svysql_repdesign()`.")
  }
}

#' @export
print.svysql_design <- function(x, ...) {
  num <- function(v) format(v, big.mark = ",", trim = TRUE)
  line <- function(k, v) cat(sprintf("  %-9s %s\n", k, v))
  cat("<svysql design>\n")
  line("source", x$from)
  line("rows", num(x$n))
  line("weights", x$weights)
  if (inherits(x, "svysql_repdesign")) {
    line("variance", sprintf("%s, %d replicates, mse = %s", x$type,
                             length(x$repweights), x$mse))
  } else {
    line("strata", if (is.null(x$strata)) "none" else
      sprintf("%s (%s)", paste(x$strata, collapse = " x "), num(nrow(x$st))))
    line("PSUs", if (is.null(x$ids)) "each row" else
      sprintf("%s (%s)", x$ids, num(sum(x$st$nh))))
    line("fpc", if (is.null(x$fpc)) "none" else x$fpc)
    if (any(x$st$lonely)) {
      line("lonely", sprintf("%s stratum(s) with one PSU, \"%s\"",
                             num(sum(x$st$lonely)), x$lonely_psu))
    }
  }
  line("df", num(x$df))
  invisible(x)
}
