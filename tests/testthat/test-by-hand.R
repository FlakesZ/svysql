# Expected values worked out by hand; nothing here uses the survey package.

test_that("total", {
  con <- local_con(t = tiny)
  # PSU totals: 8, 10 | 4, 20. Variance: 2 * (1 + 1) + 2 * (64 + 64) = 260
  r <- svysql_total(svysql_design(con, "t", "w", "psu", "h"), "y")
  expect_equal(r$estimate, 42)
  expect_equal(r$se, sqrt(260), tolerance = tol)
  expect_equal(r$df, 2)
  expect_equal(r$n, 6)
  # With 4 and 10 PSUs in the population: 4 * (1 - 2/4) + 256 * (1 - 2/10) = 206.8
  r <- svysql_total(svysql_design(con, "t", "w", "psu", "h", fpc = "N"), "y")
  expect_equal(r$se, sqrt(206.8), tolerance = tol)
})

test_that("mean and its interval", {
  con <- local_con(t = tiny)
  # PSU sums of 2 * (y - 3.5) / 12: -0.5, 0.25 | -0.25, 0.5. Variance 2 * 0.5625
  r <- svysql_mean(svysql_design(con, "t", "w", "psu", "h"), "y", level = 0.9)
  expect_equal(r$estimate, 3.5)
  expect_equal(r$se, sqrt(1.125), tolerance = tol)
  expect_equal(r$cv, sqrt(1.125) / 3.5, tolerance = tol)
  # 95% quantile of the t distribution with 2 degrees of freedom
  expect_equal(r$ci_high - 3.5, 2.91998558 * sqrt(1.125), tolerance = 1e-7)
  expect_equal(3.5 - r$ci_low, 2.91998558 * sqrt(1.125), tolerance = 1e-7)
})

test_that("a domain keeps the PSUs without members", {
  con <- local_con(t = tiny)
  d <- svysql_design(con, "t", "w", "psu", "h")
  # PSU totals: 2, 0 | 0, 12. Variance: 2 * (1 + 1) + 2 * (36 + 36) = 148
  r <- svysql_total(d, "y", where = "inside")
  expect_equal(c(r$estimate, r$se), c(14, sqrt(148)), tolerance = tol)
  b <- svysql_total(d, "y", by = "inside")
  expect_identical(b$inside, c(FALSE, TRUE))
  expect_equal(b$se[2], sqrt(148), tolerance = tol)
  # PSU sums of 2 * (y - 3.5) / 4: -1.25, 0 | 0, 1.25. Variance 4 * 0.78125
  r <- svysql_mean(d, "y", where = "inside")
  expect_equal(c(r$estimate, r$se), c(3.5, sqrt(3.125)), tolerance = tol)
})

test_that("proportion", {
  con <- local_con(t = tiny)
  # PSU sums for "x": -1/18, 1/18 | -1/9, 1/9. Variance 1/81 + 4/81
  r <- svysql_prop(svysql_design(con, "t", "w", "psu", "h"), "k")
  expect_equal(r$level, c("x", "z"))
  expect_equal(r$estimate, c(4, 2) / 6, tolerance = tol)
  expect_equal(r$se, rep(sqrt(5) / 9, 2), tolerance = tol)
  expect_equal(r$n_level, c(4, 2))
  expect_equal(r$n, c(6, 6))
})

test_that("simple random sample", {
  con <- local_con(t = data.frame(w = 10, y = c(1, 2, 6), x = c(1, 1, 2), k = c("a", "b", "b")))
  d <- svysql_design(con, "t", "w")
  # s^2 = 7, so the variance of the mean is 7 / 3
  r <- svysql_mean(d, "y", deff = "replace")
  expect_equal(c(r$estimate, r$se, r$deff), c(3, sqrt(7 / 3), 1), tolerance = tol)
  # residuals y - 2.25 x: -1.25, -0.25, 1.5. s^2 = 1.9375. Variance s^2 / 3 / (4/3)^2
  r <- svysql_ratio(d, "y", "x")
  expect_equal(c(r$estimate, r$se), c(2.25, sqrt(1.9375 / 3) / (4 / 3)), tolerance = tol)
  # p (1 - p) / (n - 1) = (2/9) / 2
  expect_equal(svysql_prop(d, "k")$se, rep(1 / 3, 2), tolerance = tol)
})

test_that("strata with one PSU", {
  one <- rbind(tiny[1:3, ], data.frame(h = 9, psu = "z", w = 2, y = 8, k = "x",
                                       inside = TRUE, N = 5))
  con <- local_con(t = one)
  se <- function(how) {
    svysql_total(svysql_design(con, "t", "w", "psu", "h", lonely_psu = how), "y")$se
  }
  # PSU totals: 8, 10 | 16
  expect_error(se("fail"), "single PSU: 9")
  expect_error(svysql_design(con, "t", "w", "psu", "h"), "single PSU")
  expect_equal(se("remove"), 2, tolerance = tol)
  expect_equal(se("certainty"), 2, tolerance = tol)
  expect_equal(se("average"), sqrt(8), tolerance = tol)
  expect_equal(se("adjust"), sqrt(4 + (16 - 34 / 3)^2), tolerance = tol)
})

test_that("a fully sampled stratum adds nothing and is not an error", {
  one <- rbind(tiny[1:3, ], data.frame(h = 9, psu = "z", w = 2, y = 8, k = "x",
                                       inside = TRUE, N = 1))
  con <- local_con(t = one)
  r <- svysql_total(svysql_design(con, "t", "w", "psu", "h", "N"), "y")
  expect_equal(r$se, sqrt(4 * 0.5), tolerance = tol)
})

test_that("replicate weights", {
  # Delete-one jackknife of 1, 2, 6: the variance of the mean is s^2 / n = 7 / 3
  t <- data.frame(w = 1, y = c(1, 2, 6), r1 = c(0, 1.5, 1.5), r2 = c(1.5, 0, 1.5),
                  r3 = c(1.5, 1.5, 0), m1 = c(0, 1.5, 1.5), g = c("p", "p", "q"))
  con <- local_con(t = t)
  d <- svysql_repdesign(con, "t", "w", paste0("r", 1:3), "JK1")
  expect_equal(svysql_mean(d, "y")$se, sqrt(7 / 3), tolerance = tol)
  expect_equal(svysql_total(d, "y")$se, sqrt(9 * 7 / 3), tolerance = tol)

  # Two replicates of the mean: 4 and 3.5; the full-sample mean is 3
  t2 <- data.frame(w = 1, y = c(1, 2, 6), r1 = c(0, 1, 1), r2 = c(1, 0, 1))
  DBI::dbWriteTable(con, "t2", t2)
  se <- function(...) svysql_mean(svysql_repdesign(con, "t2", "w", c("r1", "r2"), ...), "y")$se
  expect_equal(se("BRR", mse = TRUE), sqrt((1 + 0.25) / 2), tolerance = tol)
  expect_equal(se("BRR"), sqrt((0.25^2 * 2) / 2), tolerance = tol)
  expect_equal(se("Fay", rho = 0.5, mse = TRUE), sqrt(1.25 / (2 * 0.25)), tolerance = tol)
  expect_equal(se("JKn", rscales = c(0.5, 2), mse = TRUE), 1, tolerance = tol)
  expect_equal(se("bootstrap", mse = TRUE), sqrt(1.25), tolerance = tol)
  expect_equal(se("other", scale = 4 / 80, mse = TRUE), sqrt(1.25 / 20), tolerance = tol)
})
