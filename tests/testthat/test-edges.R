test_that("odd column and table names", {
  t <- tiny
  names(t) <- c("order", "p\"su", "my weight", "select", "it's; --", "group", "from")
  con <- local_con(`a table; "x"` = t)
  d <- svysql_design(con, "a table; \"x\"", "my weight", "p\"su", "order", "from")
  expect_equal(svysql_total(d, "select")$se, sqrt(206.8), tolerance = tol)
  r <- svysql_mean(d, "select", by = c("group", "it's; --"))
  expect_named(r)
  expect_equal(names(r)[1:2], c("group", "it's; --"))
  expect_equal(r$n, c(2, 2, 2))
  expect_equal(svysql_prop(d, "it's; --")$level, c("x", "z"))
  expect_equal(svysql_ratio(d, "select", "my weight")$estimate, 1.75)
  # names used inside the queries do not clash with the user's columns
  names(t) <- c("svysql_h1", "c", "svysql_w", "svysql_y", "l", "g1", "u")
  DBI::dbWriteTable(con, "t2", t)
  d <- svysql_design(con, "t2", "svysql_w", "c", "svysql_h1", "u")
  expect_equal(svysql_total(d, "svysql_y")$se, sqrt(206.8), tolerance = tol)
  expect_equal(svysql_total(d, "svysql_y", "g1", where = "svysql_y > 0")$estimate, c(28, 14))
})

test_that("all the ways to point to the data agree", {
  con <- local_con(t = tiny)
  f <- tempfile(fileext = ".parquet")
  on.exit(unlink(f), add = TRUE)
  DBI::dbExecute(con, sprintf("COPY t TO '%s' (FORMAT parquet)", f))
  DBI::dbExecute(con, "CREATE SCHEMA s")
  DBI::dbExecute(con, "CREATE VIEW s.v AS SELECT * FROM t")
  sources <- list("t", DBI::Id(schema = "s", table = "v"),
                  DBI::SQL(sprintf("read_parquet('%s')", f)),
                  DBI::SQL("SELECT * FROM t -- a comment"))
  for (x in sources) {
    r <- svysql_total(svysql_design(con, x, "w", "psu", "h"), "y", "k", where = "y > 1 -- note")
    expect_equal(r$estimate, c(30, 10))
  }
  skip_if_not_installed("dbplyr")
  skip_if_not_installed("dplyr")
  # duckdb warns when dbplyr is not recent
  tb <- suppressWarnings(dplyr::filter(dplyr::tbl(con, "t"), y > 1))
  d <- suppressWarnings(svysql_design(tb, weights = "w", ids = "psu", strata = "h"))
  r <- svysql_total(d, "y", "k")
  expect_equal(r$estimate, c(30, 10))
  expect_error(svysql_design(tb, "t", "w"), "Leave `from` out")
})

test_that("empty and all-missing domains", {
  t <- tiny
  t$y[t$k == "z"] <- NA
  t$nothing <- NA_real_
  con <- local_con(t = t)
  d <- svysql_design(con, "t", "w", "psu", "h")
  r <- svysql_mean(d, "y", where = "h = 99")
  expect_equal(nrow(r), 1)
  expect_true(is.na(r$estimate) && is.na(r$se) && r$n == 0 && r$n_missing == 0)
  expect_true(is.na(svysql_total(d, "y", where = "h = 99")$estimate))
  expect_equal(nrow(svysql_mean(d, "y", "k", where = "h = 99")), 0)
  expect_equal(nrow(svysql_prop(d, "k", "h", where = "h = 99")), 0)
  expect_equal(svysql_prop(d, "k", where = "h = 99")$n, 0)

  r <- svysql_mean(d, "y", "k")
  expect_equal(is.na(r$estimate), c(FALSE, TRUE))
  expect_equal(r$n_missing, c(0, 2))
  r <- svysql_mean(d, "y", "k", na_rm = TRUE)
  expect_equal(is.na(r$estimate), c(FALSE, TRUE))
  expect_equal(r$n, c(4, 0))
  r <- svysql_prop(d, "nothing", "k", na_rm = TRUE)
  expect_equal(r$n_missing, c(4, 2))
  expect_true(all(is.na(r$estimate)))
})

test_that("missing categories and missing domains", {
  t <- tiny
  t$g <- c("p", "p", "p", NA, "q", "q")
  t$k[1] <- NA
  con <- local_con(t = t)
  d <- svysql_design(con, "t", "w", "psu", "h")
  r <- svysql_mean(d, "y", "g")
  expect_equal(r$g, c("p", "q"))
  expect_equal(r$n, c(3, 2))
  r <- svysql_prop(d, "k", "g")
  expect_equal(r$g, c("p", "p", "q", "q"))
  expect_equal(r$estimate, c(NA, NA, 1, 0))
  expect_equal(r$se[3:4], c(0, 0))
  expect_equal(r$n_missing, c(1, 1, 0, 0))
  r <- svysql_prop(d, "k", "g", na_rm = TRUE)
  expect_equal(r$estimate, c(0.5, 0.5, 1, 0))
})

test_that("NaN is missing", {
  con <- local_con()
  DBI::dbExecute(con, "CREATE TABLE t AS SELECT 1.0 AS w, unnest([1, 2, 6, 'NaN'::DOUBLE]) AS y")
  r <- svysql_mean(svysql_design(con, "t", "w"), "y", na_rm = TRUE)
  expect_equal(c(r$estimate, r$n, r$n_missing), c(3, 3, 1))
})

test_that("missing or invalid design columns are errors", {
  bad <- function(col, value, ...) {
    t <- tiny
    t[[col]][2] <- value
    con <- local_con(t = t)
    svysql_design(con, "t", "w", "psu", "h", "N", ...)
  }
  expect_error(bad("w", NA), "missing weight")
  expect_error(bad("h", NA), "missing stratum")
  expect_error(bad("psu", NA), "missing PSU")
  expect_error(bad("N", NA), "missing population size")
  expect_error(bad("w", -1), "negative")
  expect_error(bad("w", Inf), "infinite")
  expect_error(bad("N", 5), "constant inside each stratum")
  expect_error(bad("psu", "c"), "nest = TRUE")
  con <- local_con(t = transform(tiny, N = 1.5, F = c(1, 1, 1, .5, .5, .5),
                                 M = c(9, 9, 9, .5, .5, .5)))
  expect_error(svysql_design(con, "t", "w", "psu", "h", "N"), "smaller than")
  expect_error(svysql_design(con, "t", "w", "psu", "h", "M"), "mixes")
  expect_s3_class(svysql_design(con, "t", "w", "psu", "h", "F"), "svysql_design")
  expect_error(svysql_design(con, "t", "w", "nope"), "no column named \"nope\"")
  expect_error(svysql_design(con, "t", "k"), "not numeric")
  expect_error(svysql_design(con, "t", "w", c("h", "psu")), "one column")
  expect_error(svysql_design(con, "missing_table", "w"), "DuckDB said")
  expect_error(svysql_design(NULL, "t", "w"), "DuckDB connection")
})

test_that("weight zero keeps the PSU in the design", {
  t <- rbind(tiny, data.frame(h = 1, psu = "e", w = 0, y = 100, k = "z", inside = TRUE, N = 4))
  con <- local_con(t = t)
  d <- svysql_design(con, "t", "w", "psu", "h")
  # stratum 1 totals: 8, 10, 0. Variance 3/2 * 56 = 84, plus 256
  r <- svysql_total(d, "y")
  expect_equal(c(r$estimate, r$se), c(42, sqrt(340)), tolerance = tol)
  expect_equal(r$df, 2)
  r <- svysql_mean(d, "y", where = "psu = 'e'")
  expect_true(is.na(r$estimate))
})

test_that("strata from several columns are not mixed up", {
  t <- rbind(transform(tiny, a = "1", b = "1;1"), transform(tiny, a = "1;1", b = "1"))
  t$b <- paste0(t$b, t$h)
  con <- local_con(t = t)
  d <- svysql_design(con, "t", "w", "psu", c("a", "b"), nest = TRUE)
  expect_equal(nrow(d$st), 4)
  expect_equal(svysql_total(d, "y")$se, sqrt(520), tolerance = tol)
})

test_that("64-bit codes keep all digits", {
  con <- local_con()
  # these codes are all the same number once turned into doubles
  DBI::dbExecute(con, "CREATE TABLE t AS SELECT 2::DOUBLE AS w, y, 9007199254740992 + psu AS psu,
    9007199254740992 + h AS h, psu::BIGINT AS small
    FROM (VALUES (1,0,0),(3,0,0),(5,1,0),(2,2,1),(4,3,1),(6,3,1)) v(y, psu, h)")
  d <- svysql_design(con, "t", "w", "psu", "h")
  expect_equal(nrow(d$st), 2)
  expect_equal(svysql_total(d, "y")$se, sqrt(260), tolerance = tol)
  r <- svysql_total(d, "y", "h")
  expect_equal(r$h, c("9007199254740992", "9007199254740993"))
  expect_equal(r$estimate, c(18, 24))
  expect_type(svysql_total(d, "y", "small")$small, "double")
})

test_that("large values do not lose precision", {
  t <- transform(toy_survey, big = 1e12 + members, bigk = 1e12 + ifelse(stratum == "north", 5e11, 0) + members)
  con <- local_con(t = t)
  d <- svysql_design(con, "t", "weight", "town", "stratum", nest = TRUE)
  small <- svysql_mean(d, "members", "stratum")
  expect_equal(svysql_mean(d, "big", "stratum")$se, small$se, tolerance = 1e-6)
  expect_equal(svysql_mean(d, "bigk", "stratum")$se, small$se, tolerance = 1e-6)
  DBI::dbWriteTable(con, "inf", data.frame(w = 1, y = c(1, Inf, 3)))
  expect_error(svysql_mean(svysql_design(con, "inf", "w"), "y"), "infinite")
})

test_that("levels keep the natural order and types", {
  con <- local_con(t = data.frame(w = 1, k = c(10L, 2L, 1L, 2L), l = c(TRUE, FALSE, NA, TRUE),
                                  f = factor(c("lo", "hi", "lo", "mid"), c("lo", "mid", "hi"))))
  d <- svysql_design(con, "t", "w")
  expect_equal(svysql_prop(d, "k")$level, c("1", "2", "10"))
  expect_equal(svysql_prop(d, "f")$level, c("lo", "mid", "hi"))
  r <- svysql_mean(d, "l", na_rm = TRUE)
  expect_equal(r$estimate, 2 / 3)
  expect_equal(as.character(svysql_mean(d, "k", "f")$f), c("lo", "mid", "hi"))
  expect_error(svysql_mean(d, "f"), "not numeric")
})

test_that("clear errors for wrong arguments", {
  con <- local_con(t = transform(tiny[names(tiny) != "N"], n = 1, level = 1))
  d <- svysql_design(con, "t", "w", "psu", "h")
  expect_error(svysql_mean(d, "zz"), "no column")
  expect_error(svysql_mean(d, c("y", "w")), "one column name")
  expect_error(svysql_mean(d, "y", by = "n"), "Rename")
  expect_error(svysql_prop(d, "k", by = "level"), "Rename")
  expect_error(svysql_mean(d, "y", by = c("k", "K")), "repeated")
  expect_error(svysql_mean(d, "y", where = TRUE), "SQL text")
  expect_error(svysql_mean(d, "y", where = "nope = 1"), "DuckDB said")
  expect_error(svysql_mean(d, "y", df = "x"), "`df`")
  expect_error(svysql_mean(d, "y", level = 95), "`level`")
  expect_error(svysql_mean(d, "y", deff = "yes"), "`deff`")
  expect_error(svysql_mean(tiny, "y"), "svysql_design")
  expect_warning(svysql_mean(svysql_design(con, DBI::SQL("SELECT * REPLACE (0.1 AS w) FROM t"),
                                           "w", "psu", "h"), "y", deff = TRUE), "scaled")
  DBI::dbExecute(con, "INSERT INTO t SELECT * REPLACE (7 AS h, 'q' AS psu) FROM t LIMIT 1")
  expect_error(svysql_mean(d, "y"), "Create the design again")
})

test_that("replicate designs check their input", {
  t <- data.frame(w = 1, y = c(1, 2, 6), r1 = c(0, 1, 1), r2 = c(1, 0, 1), g = c("a", "b", "b"),
                  bad = c(1, NA, 1))
  con <- local_con(t = t)
  rd <- function(rw = c("r1", "r2"), ...) svysql_repdesign(con, "t", "w", rw, ...)
  expect_error(rd(), "`type` is missing")
  expect_error(rd(type = "Fay"), "needs `rho`")
  expect_error(rd(type = "BRR", rho = 0.5), "only for")
  expect_error(rd(type = "BRR", scale = 1), "fixed")
  expect_error(rd(type = "JKn"), "needs `rscales`")
  expect_error(rd(type = "other"), "needs `scale`")
  expect_error(rd(type = "JK1", rscales = 1:3), "one per replicate")
  expect_error(rd(c("r1", "bad"), type = "JK1"), "missing or infinite")
  d <- rd(type = "JK1")
  expect_error(svysql_mean(d, "y", deff = TRUE), "not available")
  expect_error(svysql_mean(d, "y", df = "domain"), "not available")
  expect_equal(svysql_degf(rd(type = "JK1", df = 7)), 7)
  # the first replicate has no weight in domain "a"
  expect_warning(r <- svysql_mean(d, "y", "g"), "left out")
  expect_equal(r$n, c(1, 2))
  expect_true(is.na(svysql_mean(d, "y", where = "g = 'zz'")$estimate))
  expect_equal(nrow(svysql_prop(d, "g", by = "g", where = "g = 'zz'")), 0)
})

test_that("printing", {
  con <- local_con(t = tiny)
  expect_output(print(svysql_design(con, "t", "w", "psu", "h", "N")), "psu \\(4\\)")
  t2 <- transform(tiny, r1 = w, r2 = w)
  DBI::dbWriteTable(con, "t2", t2)
  expect_output(print(svysql_repdesign(con, "t2", "w", c("r1", "r2"), "BRR")), "2 replicates")
})

test_that("many replicates, checked against the formula in R", {
  n <- 400
  R <- 300
  k <- seq_len(n * R)
  w <- matrix(1 + (k * 7919) %% 13, n, R, dimnames = list(NULL, paste0("r", 1:R)))
  t <- data.frame(w = 1 + seq_len(n) %% 5, y = sin(seq_len(n)), g = seq_len(n) %% 2)
  t$y[c(3, 10)] <- NA
  con <- local_con(t = cbind(t, w))
  d <- svysql_repdesign(con, "t", "w", colnames(w), "bootstrap")
  r <- svysql_mean(d, "y", "g", na_rm = TRUE)
  for (g in 0:1) {
    i <- which(t$g == g & !is.na(t$y))
    theta <- colSums(w[i, ] * t$y[i]) / colSums(w[i, ])
    expect_equal(r$se[r$g == g], stats::sd(theta), tolerance = 1e-9)
  }
})
