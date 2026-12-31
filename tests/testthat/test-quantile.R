test_that("quantiles by hand", {
  con <- local_con(d = data.frame(y = c(4, 1, 3, 2, 99), w = c(1, 1, 1, 1, 0),
                                  g = c("a", "a", "b", "b", "b")))
  s <- svysql_design(con, "d", "w")
  r <- svysql_quantile(s, "y", c(0.25, 0.5, 0.51, 0.9))
  expect_equal(r$prob, c(0.25, 0.5, 0.51, 0.9))
  expect_equal(r$estimate, c(1, 2, 3, 4))
  r <- svysql_quantile(s, "y", c(0.9, 0.1), by = "g")
  expect_equal(names(r)[1:3], c("g", "prob", "estimate"))
  expect_equal(r$g, c("a", "a", "b", "b"))
  expect_equal(r$estimate, c(4, 1, 3, 2))
  # too little data beyond the quantile
  expect_true(all(is.na(r$se)))
})

test_that("quantiles: missing values, empty domains, column types, bad arguments", {
  d <- data.frame(y = c(1L, 2L, NA, 5L, NA), w = 1,
                  day = as.Date("2026-01-01") + c(0, 0, 0, 1, 2), k = "x")
  con <- local_con(d = d)
  s <- svysql_design(con, "d", "w")
  r <- svysql_quantile(s, "y", by = "day")
  expect_equal(r$estimate, c(NA, 5, NA))
  expect_equal(r$n_missing, c(1, 0, 1))
  r <- svysql_quantile(s, "y", by = "day", na_rm = TRUE)
  expect_equal(r$estimate, c(1, 5, NA))
  expect_s3_class(r$day, "Date")
  r <- svysql_quantile(s, "y", where = "w = 9")
  expect_equal(nrow(r), 1)
  expect_true(is.na(r$estimate))
  expect_equal(nrow(svysql_quantile(s, "y", by = "k", where = "w = 9")), 0)
  expect_error(svysql_quantile(s, "k"), "not numeric")
  for (p in list(0, 1, NA_real_, "a", numeric())) expect_error(svysql_quantile(s, "y", p), "probs")
  expect_error(svysql_quantile(s, "y", c(0.5, 0.5)), "repeated")
})

test_that("quantiles match the survey package", {
  skip_if_not_installed("survey", "4.1")
  t <- toy_survey[!is.na(toy_survey$income), ]
  s <- survey::svydesign(~town, strata = ~stratum, weights = ~weight, nest = TRUE, data = t)
  j <- survey::as.svrepdesign(s, type = "JKn")
  rw <- as.data.frame(as.matrix(stats::weights(j, "analysis")))
  names(rw) <- paste0("r", seq_along(rw))
  con <- local_con(t = cbind(t, rw), full = toy_survey)
  a <- svysql_design(con, "t", "weight", "town", "stratum", nest = TRUE)
  b <- svysql_repdesign(con, "t", "weight", names(rw), "JKn", scale = j$scale,
                        rscales = j$rscales, mse = j$mse, df = survey::degf(j))
  p <- c(0.1, 0.25, 0.5, 0.8)
  for (x in list(list(a, s), list(b, j))) {
    for (g in unique(t$age_group)) {
      q <- survey::svyquantile(~income, subset(x[[2]], age_group == g), p,
                               df = survey::degf(x[[2]]))$income
      q[is.nan(q)] <- NA
      r <- svysql_quantile(x[[1]], "income", p, by = "age_group")
      r <- r[r$age_group == g, ]
      expect_equal(as.matrix(r[c("estimate", "ci_low", "ci_high", "se")]), q,
                   ignore_attr = TRUE, tolerance = 1e-9)
    }
  }
  full <- svysql_design(con, "full", "weight", "town", "stratum", nest = TRUE)
  r <- svysql_quantile(full, "income", na_rm = TRUE)
  expect_equal(r$estimate, unname(survey::svyquantile(~income, s, 0.5)$income[1, 1]))
})
