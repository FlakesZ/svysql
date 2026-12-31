make <- function(con, t = "t", ...) svysql_design(con, t, "w", "psu", "h", ...)

test_that("differences by hand", {
  con <- local_con(t = tiny)
  r <- svysql_diff(make(con), "y", between = "k")
  # x: 1, 5, 4, 6 (mean 4); z: 3, 2 (mean 2.5). All weights are 2.
  expect_equal(r$group, "z")
  expect_equal(r$reference, "x")
  expect_equal(r$estimate, 2.5 - 4)
  # influence of each PSU: a = .25 + .75, b = -.25, c = -.25, d = -.5
  u <- c(a = (3 - 2.5) / 2 - (1 - 4) / 4, b = -(5 - 4) / 4,
         c = (2 - 2.5) / 2, d = -((4 - 4) + (6 - 4)) / 4)
  v <- 2 * sum((u[1:2] - mean(u[1:2]))^2) + 2 * sum((u[3:4] - mean(u[3:4]))^2)
  expect_equal(r$se, sqrt(v), tolerance = tol)
  expect_equal(r$df, 2)
  expect_equal(r$p_value, 2 * pt(-1.5 / sqrt(v), 2), tolerance = tol)
  expect_equal(c(r$estimate_group, r$estimate_reference, r$n_group, r$n_reference),
               c(2.5, 4, 2, 4))
})

test_that("pairs: reference, previous, all, and by", {
  d <- expand.grid(q = c(1L, 2L, 3L, 10L), s = c("a", "b"), i = 1:3)
  d <- d[!(d$s == "b" & d$q == 2), ]
  d$w <- 1
  d$y <- d$q * 10 + d$i
  con <- local_con(d = d)
  s <- svysql_design(con, "d", "w")
  pick <- function(...) {
    r <- svysql_diff(s, "y", "q", ...)
    paste(r$group, r$reference)
  }
  expect_equal(pick(), c("2 1", "3 1", "10 1"))
  expect_equal(pick(reference = 3), c("1 3", "2 3", "10 3"))
  expect_equal(pick(pairs = "previous"), c("2 1", "3 2", "10 3"))
  expect_equal(pick(pairs = "all"), c("2 1", "3 1", "3 2", "10 1", "10 2", "10 3"))
  # quarter 2 is missing in b: 3 is not compared with 1
  r <- svysql_diff(s, "y", "q", by = "s", pairs = "previous")
  expect_equal(paste(r$s, r$group, r$reference), c("a 2 1", "a 3 2", "a 10 3", "b 10 3"))
  expect_equal(r$estimate, c(10, 10, 70, 70))
  expect_equal(nrow(svysql_diff(s, "y", "q", where = "q = 1")), 0)
})

test_that("differences: missing values, domains and bad arguments", {
  t <- tiny
  t$y[2] <- NA
  con <- local_con(t = t)
  s <- make(con)
  r <- svysql_diff(s, "y", "k")
  expect_true(is.na(r$estimate) && is.na(r$se) && is.na(r$p_value))
  expect_equal(r$n_missing, 1)
  expect_equal(svysql_diff(s, "y", "k", na_rm = TRUE)$estimate, 2 - 4)
  expect_error(svysql_diff(s, "y", "k", by = "K"), "between")
  expect_error(svysql_diff(s, "y", "k", reference = "q"), "no group \"q\"")
  expect_error(svysql_diff(s, "y", "k", reference = "x", pairs = "all"), "only for")
  expect_error(svysql_diff(s, "y", "k", den = "w"), "only for")
  expect_error(svysql_diff(s, "y", "k", stat = "ratio"), "den")
  expect_error(svysql_diff(s, "k", "h"), "not numeric")
})

test_that("a PSU in both periods lowers the standard error of the change", {
  set.seed(4)
  p <- data.frame(psu = rep(1:30, each = 4), t = rep(1:2, 60), w = 1)
  p$y <- rnorm(30, sd = 5)[p$psu] + p$t + rnorm(120, sd = 0.2)
  con <- local_con(p = p)
  s <- svysql_design(con, "p", "w", "psu")
  m <- svysql_mean(s, "y", "t")
  r <- svysql_diff(s, "y", "t")
  expect_lt(r$se, sqrt(sum(m$se^2)) / 10)
  # one group per PSU: the variances add up
  p$t <- p$psu %% 2
  DBI::dbWriteTable(con, "p2", p)
  s <- svysql_design(con, "p2", "w", "psu", strata = "t")
  expect_equal(svysql_diff(s, "y", "t")$se, sqrt(sum(svysql_mean(s, "y", "t")$se^2)))
})

test_that("differences match the survey package", {
  skip_if_not_installed("survey", "4.1")
  con <- local_con(toy = toy_survey)
  cov_se <- function(b, g, r) {
    V <- stats::vcov(b)
    i <- match(g, b[[1]])
    j <- match(r, b[[1]])
    sqrt(V[cbind(i, i)] + V[cbind(j, j)] - 2 * V[cbind(i, j)])
  }
  t <- toy_survey[!is.na(toy_survey$income), ]
  s <- survey::svydesign(~town, strata = ~stratum, weights = ~weight, fpc = ~n_towns,
                         nest = TRUE, data = t)
  j <- survey::as.svrepdesign(survey::svydesign(~town, strata = ~stratum, weights = ~weight,
                                                nest = TRUE, data = t), type = "JKn")
  rw <- as.data.frame(as.matrix(stats::weights(j, "analysis")))
  names(rw) <- paste0("r", seq_along(rw))
  DBI::dbWriteTable(con, "rep", cbind(t, rw))
  DBI::dbWriteTable(con, "t", t)
  a <- svysql_design(con, "t", "weight", "town", "stratum", "n_towns", nest = TRUE)
  b <- svysql_repdesign(con, "rep", "weight", names(rw), "JKn", scale = j$scale,
                        rscales = j$rscales, mse = j$mse)
  for (x in list(list(a, s), list(b, j))) {
    for (st in c("mean", "total", "ratio")) {
      f <- switch(st, mean = survey::svymean, total = survey::svytotal, ratio = survey::svyratio)
      arg <- if (st == "ratio") list(denominator = ~members)
      m <- do.call(survey::svyby, c(list(~income, ~age_group, x[[2]], f, covmat = TRUE), arg))
      r <- svysql_diff(x[[1]], "income", "age_group", stat = st, pairs = "all",
                       den = if (st == "ratio") "members")
      expect_equal(r$se, unname(cov_se(m, r$group, r$reference)), tolerance = 1e-8)
    }
  }
})
