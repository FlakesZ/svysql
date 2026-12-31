# Comparisons with the survey package, on its own data sets.

same <- function(r, est, se, tolerance = 1e-8) {
  expect_equal(r$estimate, unname(c(est)), tolerance = tolerance)
  expect_equal(r$se, unname(c(se)), tolerance = tolerance)
}

survey_data <- function(name, set = name) {
  skip_if_not_installed("survey", "4.1")
  e <- new.env()
  utils::data(list = set, package = "survey", envir = e)
  e[[name]]
}

test_that("NHANES: strata, PSUs numbered inside strata, missing values", {
  nh <- survey_data("nhanes")
  con <- local_con(nh = nh)
  s <- survey::svydesign(~SDMVPSU, strata = ~SDMVSTRA, weights = ~WTMEC2YR, nest = TRUE, data = nh)
  d <- svysql_design(con, "nh", "WTMEC2YR", "SDMVPSU", "SDMVSTRA", nest = TRUE)
  expect_equal(svysql_degf(d), survey::degf(s))
  expect_error(svysql_design(con, "nh", "WTMEC2YR", "SDMVPSU", "SDMVSTRA"), "nest = TRUE")

  b <- survey::svyby(~HI_CHOL, ~race + RIAGENDR, s, survey::svymean, na.rm = TRUE, deff = TRUE)
  r <- svysql_mean(d, "HI_CHOL", c("RIAGENDR", "race"), na_rm = TRUE, deff = TRUE)
  same(r, b$HI_CHOL, b$se)
  expect_equal(r$deff, b$DEff.HI_CHOL, tolerance = 1e-8)

  b <- survey::svyby(~HI_CHOL, ~race, s, survey::svytotal, na.rm = TRUE, deff = "replace")
  r <- svysql_total(d, "HI_CHOL", "race", na_rm = TRUE, deff = "replace")
  same(r, b$HI_CHOL, b$se)
  expect_equal(r$deff, b$DEff.HI_CHOL, tolerance = 1e-8)

  a <- survey::svymean(~factor(agecat), subset(s, race == 2))
  same(svysql_prop(d, "agecat", where = "race = 2"), coef(a), survey::SE(a))

  # missing kept: only the affected domains are NA
  r <- svysql_mean(d, "HI_CHOL", "race")
  expect_equal(is.na(r$estimate), r$n_missing > 0)
  expect_equal(sum(r$n + r$n_missing), nrow(nh))
})

test_that("degrees of freedom and intervals", {
  nh <- survey_data("nhanes")
  con <- local_con(nh = nh)
  s <- survey::svydesign(~SDMVPSU, strata = ~SDMVSTRA, weights = ~WTMEC2YR, nest = TRUE, data = nh)
  d <- svysql_design(con, "nh", "WTMEC2YR", "SDMVPSU", "SDMVSTRA", nest = TRUE)
  sub <- subset(s, race == 4 & !is.na(HI_CHOL))
  m <- survey::svymean(~HI_CHOL, sub)
  r <- svysql_mean(d, "HI_CHOL", where = "race = 4", na_rm = TRUE, df = "domain")
  expect_equal(r$df, survey::degf(sub))
  expect_equal(c(r$ci_low, r$ci_high), c(confint(m, df = survey::degf(sub))), tolerance = 1e-9)
  r <- svysql_mean(d, "HI_CHOL", where = "race = 4", na_rm = TRUE, df = Inf)
  expect_equal(c(r$ci_low, r$ci_high), c(confint(m)), tolerance = 1e-9)

  p <- survey::svyciprop(~I(HI_CHOL == 1), sub, method = "logit")
  r <- svysql_prop(d, "HI_CHOL", where = "race = 4", na_rm = TRUE, df = "domain", ci = "logit")
  expect_equal(unlist(r[r$level == "1", c("ci_low", "ci_high")], use.names = FALSE),
               unname(c(confint(p))), tolerance = 1e-5)
})

test_that("California schools: fpc as size and as fraction, ratio, categories", {
  st <- survey_data("apistrat", "api")
  cl <- survey_data("apiclus1", "api")
  st$frac <- as.numeric(table(st$stype)[as.character(st$stype)]) / st$fpc
  con <- local_con(st = st, cl = cl)

  s <- survey::svydesign(~1, strata = ~stype, weights = ~pw, fpc = ~fpc, data = st)
  for (f in c("fpc", "frac")) {
    d <- svysql_design(con, "st", "pw", strata = "stype", fpc = f)
    b <- survey::svyby(~api00, ~awards, s, survey::svymean)
    same(svysql_mean(d, "api00", "awards"), b$api00, b$se)
  }
  b <- survey::svyby(~api.stu, ~stype, s, survey::svyratio, denominator = ~enroll, deff = TRUE)
  r <- svysql_ratio(d, "api.stu", "enroll", "stype", deff = TRUE)
  same(r, b[[2]], b[[3]])
  expect_equal(r$deff, b$DEff, tolerance = 1e-8)
  a <- survey::svymean(~stype, s, deff = TRUE)
  r <- svysql_prop(d, "awards", "stype", deff = "replace")
  b <- survey::svyby(~awards, ~stype, s, survey::svymean, deff = "replace")
  same(r, t(b[c("awardsNo", "awardsYes")]), t(b[c("se.awardsNo", "se.awardsYes")]))
  expect_equal(r$deff, c(t(b[6:7])), tolerance = 1e-8)

  s <- survey::svydesign(~dnum, weights = ~pw, fpc = ~fpc, data = cl)
  d <- svysql_design(con, "cl", "pw", "dnum", fpc = "fpc")
  b <- survey::svyby(~enroll, ~stype, s, survey::svytotal)
  same(svysql_total(d, "enroll", "stype"), b$enroll, b$se)
})

test_that("strata with one PSU follow survey.lonely.psu", {
  skip_if_not_installed("survey", "4.1")
  t <- toy_survey[!(toy_survey$stratum == "coast" & toy_survey$town > 1), ]
  con <- local_con(t = t)
  old <- options(survey.lonely.psu = "fail")
  on.exit(options(old), add = TRUE)
  s <- survey::svydesign(~town, strata = ~stratum, weights = ~weight, nest = TRUE, data = t)
  for (how in c("remove", "certainty", "adjust", "average")) {
    options(survey.lonely.psu = how)
    d <- svysql_design(con, "t", "weight", "town", "stratum", nest = TRUE, lonely_psu = how)
    b <- survey::svyby(~members, ~age_group, s, survey::svytotal)
    same(svysql_total(d, "members", "age_group"), b$members, b$se)
    b <- survey::svyby(~food, ~age_group, s, survey::svymean)
    same(svysql_mean(d, "food", "age_group"), b$food, b$se)
  }
})

test_that("replicate weights", {
  cl <- survey_data("apiclus1", "api")
  st <- survey_data("apistrat", "api")
  cl$size <- 1 + seq_len(nrow(cl)) %% 7
  st$size <- 1 + seq_len(nrow(st)) %% 7
  s1 <- survey::svydesign(~dnum, weights = ~pw, data = cl)
  s2 <- survey::svydesign(~1, strata = ~stype, weights = ~pw, data = st[c(1:12, 101:112, 151:162), ])
  scd <- survey_data("scd")
  scd$one <- 1
  scd$size <- 1 + seq_len(nrow(scd)) %% 5
  s3 <- survey::svydesign(~ambulance, strata = ~ESA, weights = ~one, nest = TRUE, data = scd)
  con <- local_con()
  check <- function(s, y, by, ty, mse, comb, ...) {
    j <- survey::as.svrepdesign(s, type = ty, mse = mse, ...)
    w <- as.matrix(weights(j, if (comb) "analysis" else "replication"))
    colnames(w) <- paste0("rw", seq_len(ncol(w)))
    x <- cbind(s$variables, w, base_w = weights(s))
    DBI::dbWriteTable(con, "r", x, overwrite = TRUE)
    extra <- switch(ty, JKn = list(rscales = j$rscales), Fay = list(rho = 0.3),
                    bootstrap = list(scale = j$scale, rscales = j$rscales), list())
    d <- do.call(svysql_repdesign, c(list(con, "r", "base_w", colnames(w), ty, mse = mse,
                                          combined_weights = comb), extra))
    expect_equal(d$scale * d$rscales, j$scale * rep_len(j$rscales, ncol(w)))
    fy <- stats::reformulate(y)
    m <- survey::svymean(fy, j)
    same(svysql_mean(d, y), coef(m), survey::SE(m))
    b <- survey::svyby(fy, stats::reformulate(by), j, survey::svytotal)
    same(svysql_total(d, y, by), b[[y]], b$se)
    p <- survey::svymean(stats::reformulate(sprintf("factor(%s)", by)), j)
    same(svysql_prop(d, by), coef(p), survey::SE(p))
    q <- survey::svyratio(fy, ~size, j)
    same(svysql_ratio(d, y, "size"), coef(q), survey::SE(q))
  }
  # default factors are the ones of survey::svrepdesign()
  x <- data.frame(w = 1:6, y = 1:6)
  rw <- matrix(stats::runif(60), 6, 10, dimnames = list(NULL, paste0("r", 1:10)))
  DBI::dbWriteTable(con, "x", cbind(x, rw))
  for (ty in c("bootstrap", "JK1", "BRR")) {
    j <- survey::svrepdesign(~y, repweights = rw, weights = ~w, data = x, type = ty,
                             combined.weights = FALSE, mse = TRUE,
                             scale = if (ty == "JK1") 9 / 10)
    d <- svysql_repdesign(con, "x", "w", colnames(rw), ty, mse = TRUE, combined_weights = FALSE)
    m <- survey::svymean(~y, j)
    same(svysql_mean(d, "y"), coef(m), survey::SE(m))
  }
  set.seed(1)
  for (mse in c(TRUE, FALSE)) for (comb in c(TRUE, FALSE)) {
    check(s1, "api00", "stype", "JK1", mse, comb)
    check(s2, "api00", "awards", "JKn", mse, comb)
    check(s1, "api00", "stype", "bootstrap", mse, comb, replicates = 20)
    check(s3, "alive", "ESA", "BRR", mse, comb)
    check(s3, "alive", "ESA", "Fay", mse, comb, fay.rho = 0.3)
  }
})
