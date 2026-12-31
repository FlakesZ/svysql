# Compares svysql with the survey package on many random designs.
# Usage: Rscript random_designs.R [number of designs] [seed]
# Prints the largest relative difference per statistic. Not run by R CMD check.
suppressMessages({library(DBI); library(survey); library(svysql)})
args <- commandArgs(TRUE)
n_sim <- if (length(args) >= 1) as.integer(args[1]) else 400L
seed <- if (length(args) >= 2) as.integer(args[2]) else 1L
set.seed(seed)
con <- dbConnect(duckdb::duckdb(shared_home = FALSE))
worst <- list()
n_cmp <- c()

# `unit` is the scale of the data: standard errors below 1e-7 of it are rounding noise
# of a quantity that is exactly zero, and are counted as equal
compare <- function(what, a, b, i, unit = 1) {
  if (length(a) != length(b)) stop("design ", i, ", ", what, ": sizes differ, ",
                                   length(a), " and ", length(b))
  a[!is.finite(a)] <- NA; b[!is.finite(b)] <- NA
  if (any(is.na(a) != is.na(b))) {
    print(cbind(a, b)); stop("design ", i, ", ", what, ": NA in different places")
  }
  ok <- !is.na(a)
  zero <- abs(b) < 1e-7 * unit & abs(a) < 1e-7 * unit   # sqrt of rounding noise
  d <- ifelse(zero, 0, abs(a - b) / pmax(abs(b), 1e-300))[ok]
  m <- if (length(d)) max(d) else 0
  n_cmp[what] <<- sum(n_cmp[what], length(d), na.rm = TRUE)
  if (is.null(worst[[what]]) || m > worst[[what]][1]) worst[[what]] <<- c(m, i)
}

lonely_used <- c(); feats <- c()
for (i in seq_len(n_sim)) {
  H <- sample(1:12, 1)
  clustered <- runif(1) < 0.7
  nh <- sample(2:7, H, TRUE)
  lonely <- sample(c("fail", "remove", "certainty", "adjust", "average"), 1)
  if (lonely != "fail" && H > 1) nh[sample(H, sample(1:max(1, H %/% 3), 1))] <- 1
  psu <- data.frame(h = rep(seq_len(H), nh), c = unlist(lapply(nh, seq_len)))
  nest <- runif(1) < 0.5
  if (!nest) psu$c <- sample(10000, nrow(psu))
  psu$eff <- rnorm(nrow(psu))
  d <- if (clustered) psu[rep(seq_len(nrow(psu)), sample(1:15, nrow(psu), TRUE)), ] else {
    psu[rep(seq_len(nrow(psu)), 1), ]
  }
  if (!clustered && nrow(d) < 5) next
  n <- nrow(d)
  d$w <- round(exp(rnorm(n, 3, runif(1, 0, 1.2))), 3)
  if (runif(1) < 0.3) d$w[sample(n, ceiling(n / 10))] <- 0
  loc <- sample(c(0, 10, 1e6, -5e4), 1)
  d$y <- loc + 10 * d$eff + rnorm(n, 0, 5)
  d$x <- rexp(n) + 0.1
  d$g1 <- sample(letters[1:sample(1:5, 1)], n, TRUE)
  d$g2 <- sample(1:3, n, TRUE)
  d$k <- sample(c("a", "b", "c", "d e")[1:sample(2:4, 1)], n, TRUE)
  if (runif(1) < 0.6) {
    d$y[runif(n) < 0.08] <- NA; d$x[runif(n) < 0.05] <- NA; d$k[runif(n) < 0.08] <- NA
    d$g1[runif(n) < 0.05] <- NA
  }
  d$keep <- runif(n) < 0.7
  kind <- sample(c("none", "pop", "frac"), 1)
  N <- if (runif(1) < 0.2) nh else nh + sample(0:40, H, TRUE)
  d$fpc <- if (kind == "frac") (nh / N)[d$h] else N[d$h]
  if (all(d$fpc == 1)) kind <- "none"   # survey cannot read this case
  dbWriteTable(con, "d", d, overwrite = TRUE)

  has_h <- H > 1 || runif(1) < 0.5
  if (!has_h && nh[1] < 2) next
  a <- svysql_design(con, "d", "w", if (clustered) "c", if (has_h) "h",
                     if (kind != "none") "fpc", nest = nest && has_h && clustered,
                     lonely_psu = lonely)
  options(survey.lonely.psu = lonely)
  d$k <- factor(d$k)
  s <- svydesign(if (clustered) ~c else ~1, strata = if (has_h) ~h, weights = ~w,
                 fpc = if (kind != "none") ~fpc, data = d, nest = nest && has_h && clustered)
  lonely_used <- c(lonely_used, lonely)
  feats <- c(feats, paste(if (clustered) "clusters" else "elements", kind))
  compare("degf", svysql_degf(a), degf(s), i)

  one <- function(dom, where, tag) {
    if (sum(weights(dom) > 0 & !is.na(dom$variables$y)) == 0) return()
    sy <- diff(range(d$y, na.rm = TRUE)); sw <- sum(d$w)
    r <- svysql_mean(a, "y", where = where, na_rm = TRUE, deff = "replace", df = "domain")
    b <- svymean(~y, dom, na.rm = TRUE, deff = "replace")
    compare("mean", r$estimate, unname(coef(b)), i)
    compare("mean se", r$se, unname(c(SE(b))), i, sy)
    if (r$se > 1e-7 * sy && r$n > 1) compare("mean deff", r$deff, unname(c(deff(b))), i)
    compare("domain degf", r$df, degf(subset(dom, !is.na(y))), i)
    r <- svysql_total(a, "y", where = where, na_rm = TRUE)
    b <- svytotal(~y, dom, na.rm = TRUE)
    compare("total", r$estimate, unname(coef(b)), i)
    compare("total se", r$se, unname(c(SE(b))), i, sw * max(abs(d$y), na.rm = TRUE) * 1e-3)
    if (sum(weights(dom) > 0 & !is.na(dom$variables$y + dom$variables$x)) > 0) {
      r <- svysql_ratio(a, "y", "x", where = where, na_rm = TRUE)
      b <- svyratio(~y, ~x, dom, na.rm = TRUE)
      compare("ratio", r$estimate, unname(c(coef(b))), i)
      compare("ratio se", r$se, unname(c(SE(b))), i, sy)
    }
    v <- dom$variables
    # model.matrix() in survey needs two categories
    if (nlevels(d$k) < 2 || sum(weights(dom) > 0 & !is.na(v$k)) == 0) return()
    r <- svysql_prop(a, "k", where = where, na_rm = TRUE)
    b <- svymean(~k, dom, na.rm = TRUE)
    names(b) <- sub("^k", "", names(b)); at <- match(r$level, names(b))
    compare("prop", r$estimate, unname(coef(b))[at], i)
    compare("prop se", r$se, unname(c(SE(b)))[at], i)
  }
  one(s, NULL)
  one(subset(s, keep), "keep")

  # several domains in one query
  sub <- subset(s, !is.na(y))
  for (f in c("mean", "total")) {
    ok <- with(d, tapply(w * !is.na(y), list(g1, g2), sum))
    b <- as.data.frame(svyby(~y, ~g1 + g2, sub, if (f == "mean") svymean else svytotal))
    r <- (if (f == "mean") svysql_mean else svysql_total)(a, "y", c("g1", "g2"), na_rm = TRUE)
    # survey leaves out domains whose rows all have weight zero
    r <- r[r$n > 0 & mapply(function(p, q) ok[p, q] > 0, r$g1, as.character(r$g2)) %in% TRUE, ]
    b <- b[mapply(function(p, q) ok[p, q] > 0, b$g1, as.character(b$g2)) %in% TRUE, ]
    at <- match(paste(r$g1, r$g2), paste(b$g1, b$g2))
    stopifnot(!anyNA(at), length(at) == nrow(b))
    compare(paste("by", f), r$estimate, b$y[at], i)
    compare(paste("by", f, "se"), r$se, b$se[at], i,
            (if (f == "mean") 1 else sum(d$w)) * max(abs(d$y), na.rm = TRUE) * 1e-3)
  }

  # replicate weights
  if (clustered && all(nh > 1) && runif(1) < 0.7) {
    s0 <- svydesign(~c, strata = if (has_h) ~h, weights = ~w, data = d,
                    nest = nest && has_h)
    type <- if (!has_h || H == 1) "JK1" else sample(c("JKn", "bootstrap", "Fay", "BRR"), 1)
    if (type %in% c("Fay", "BRR") && any(nh != 2)) type <- "JKn"
    mse <- runif(1) < 0.5
    if (type == "JK1") s0 <- svydesign(~c, weights = ~w, data = d)
    if (type == "JK1" && any(tapply(d$w, d$c, sum) == sum(d$w))) next
    j <- switch(type, Fay = as.svrepdesign(s0, "Fay", fay.rho = 0.3, mse = mse),
                bootstrap = as.svrepdesign(s0, "bootstrap", replicates = 30, mse = mse),
                as.svrepdesign(s0, type, mse = mse))
    comb <- runif(1) < 0.5
    W <- if (comb) weights(j, "analysis") else weights(j, "replication")
    W <- as.matrix(W); colnames(W) <- paste0("r", seq_len(ncol(W)))
    dbWriteTable(con, "r", cbind(d, W), overwrite = TRUE)
    b <- svysql_repdesign(con, "r", "w", colnames(W), "other", scale = j$scale,
                          rscales = j$rscales, mse = mse, combined_weights = comb)
    sj <- subset(j, !is.na(y) & keep)
    if (sum(weights(sj, "sampling")) > 0) {
      quiet <- function(e) suppressWarnings(e)
      q <- quiet(svysql_mean(b, "y", where = "keep", na_rm = TRUE))
      z <- quiet(svymean(~y, sj))
      full <- all(colSums(as.matrix(weights(sj, "analysis"))) > 0)
      if (full) {
        compare("replicate mean", q$estimate, unname(coef(z)), i)
        compare("replicate mean se", q$se, unname(c(SE(z))), i, max(abs(d$y), na.rm = TRUE) * 1e-3)
        z <- quiet(svytotal(~y, sj)); q <- svysql_total(b, "y", where = "keep", na_rm = TRUE)
        compare("replicate total se", q$se, unname(c(SE(z))), i,
                sum(d$w) * max(abs(d$y), na.rm = TRUE) * 1e-3)
        sk <- subset(j, !is.na(k))
        if (nlevels(d$k) > 1) {
          z <- svymean(~k, sk); q <- svysql_prop(b, "k", na_rm = TRUE)
          compare("replicate prop se", q$se, unname(c(SE(z)))[match(paste0("k", q$level), names(coef(z)))], i)
        }
        z <- svyratio(~y, ~x, subset(j, !is.na(y + x))); q <- svysql_ratio(b, "y", "x", na_rm = TRUE)
        compare("replicate ratio se", q$se, unname(c(SE(z))), i, max(abs(d$y), na.rm = TRUE) * 1e-3)
        feats <- c(feats, paste("replicates", type, if (mse) "mse"))
      }
    }
  }
}
out <- data.frame(comparisons = n_cmp[names(worst)], max_rel_diff = sapply(worst, `[`, 1),
                  worst_design = sapply(worst, `[`, 2))
cat("designs used:", length(lonely_used), "of", n_sim, " seed:", seed, "\n")
print(table(lonely_used)); print(table(feats)); print(out, digits = 3)
cat("overall maximum:", format(max(out$max_rel_diff), digits = 3), "\n")
cat("survey", format(packageVersion("survey")), " duckdb", format(packageVersion("duckdb")), "\n")
dbDisconnect(con, shutdown = TRUE)
