# svysql

<!-- badges: start -->
[![R-CMD-check](https://github.com/FlakesZ/svysql/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/FlakesZ/svysql/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Means, totals, proportions and ratios from complex survey samples, with correct
standard errors, computed inside DuckDB. The microdata stays in the database or in the
Parquet file. Only small tables of totals come to R.

It helps when the survey has millions of rows, when you need many domains at once, or
both. For anything else, use the
[survey](https://cran.r-project.org/package=survey) package.

**Tutorial with real data and a 1-minute video:**
[Unemployment in Brazil by state, with correct standard errors](https://flakesz.github.io/svysql/)

## Install

```r
# install.packages("remotes")
remotes::install_github("FlakesZ/svysql")
install.packages("duckdb")
```

## Example

`toy_survey` is simulated data that comes with the package.

```r
library(svysql)
con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "toy", toy_survey)

design <- svysql_design(con, "toy", weights = "weight", ids = "town",
                        strata = "stratum", fpc = "n_towns", nest = TRUE)

svysql_mean(design, "income", by = "age_group", na_rm = TRUE)
#>   age_group estimate        se         cv   ci_low  ci_high df   n n_missing
#> 1     15-29 1590.320 154.65997 0.09725083 1273.514 1907.127 28 154         8
#> 2     30-59 1599.676  99.24363 0.06203983 1396.385 1802.967 28 219        10
#> 3       60+ 1509.182 120.31528 0.07972217 1262.728 1755.637 28  87         2
```

A Parquet file does not need to be loaded:

```r
design <- svysql_design(con, DBI::SQL("read_parquet('survey/*.parquet')"),
                        weights = "weight", ids = "psu", strata = c("year", "stratum"))
svysql_prop(design, "employed", by = c("state", "sex"), where = "age >= 18")
```

Is the difference between two groups more than sampling noise? What is the median?

```r
svysql_diff(design, "income", between = "sex", by = "state", na_rm = TRUE)
svysql_quantile(design, "income", probs = c(0.1, 0.5, 0.9), by = "state", na_rm = TRUE)
```

`where` and `by` define domains. The variance uses the whole design, so clusters without
domain members still count. Do not filter the data before creating the design.

## What is in and what is out

| In | Out |
|---|---|
| Mean, total, proportion, ratio, median and other quantiles | Regression models, tests for tables |
| Strata, one level of clusters, weights, fpc | Variance of later sampling stages |
| BRR, Fay, JK1, JKn, bootstrap replicates | Creating replicate weights |
| Many domains, SQL filters, differences between groups | Contrasts of more than two groups, covariance matrices |
| Single-PSU strata: fail, remove, certainty, adjust, average | Post-stratification, raking, calibration |
| CI (t or logit), CV, design effect | Two-phase and PPS designs without replacement |

## When to use the survey package instead

- You need anything in the "Out" column. If the weights were calibrated or
  post-stratified and you have the margins, survey can use them to get a smaller and more
  accurate variance. svysql treats the weights as fixed.
- The sample has several stages with large sampling fractions.
- The data fits in memory and you want a handful of estimates. The gain is then a few
  seconds at most.
- You need software with two decades of use behind it. This package is new.

## Speed

One mean, from a Parquet file to the result, in a fresh R process. The data is simulated
and has 500 strata and 10,000 clusters (25 strata and 500 clusters with 10 thousand rows).

| Rows | Domains | svysql | survey 4.5 | srvyr 1.3.1 |
|---:|---:|---:|---:|---:|
| 10 thousand | 1 | 0.04 s | 0.04 s | |
| 10 thousand | 250 | 0.05 s | 0.56 s | 0.67 s |
| 1 million | 1 | 0.28 s | 4.7 s | |
| 1 million | 270 | 0.47 s | 27 s | 24 s |
| 20 million | 270 | 9.4 s | not run | not run |

Peak memory with 1 million rows and 270 domains was 219 MB, 2,057 MB and 800 MB.

**The gain comes from many rows or many domains.** With 10 thousand rows and one domain
there is none. The survey and srvyr times include copying the needed columns into R.
Values were measured on a virtual machine with 2 cores (Intel Xeon at 2.1 GHz, 7 GB), R
4.3.3 and duckdb 2.0.1: medians of 3 runs, but a single run for survey and srvyr with 1
million rows. Run it yourself with `Rscript benchmarks/bench.R`.

## How it was checked

- Tests with values worked out by hand.
- Tests against survey on its NHANES, California schools and cardiac arrest data.
- A comparison with survey on hundreds of random designs, in
  `validation/random_designs.R` and `validation/diff_quantile.R`, with the results in
  `validation/README.md`.

The formulas are the standard ones, covered in textbooks such as Särndal, Swensson and
Wretman (1992) and Wolter (2007). No code was taken from other packages.

## Related packages

- [survey](https://cran.r-project.org/package=survey), by Thomas Lumley, is the reference
  and covers far more. Its database-backed designs read the design columns into memory
  when the design is created, and the analysis variables when they are used. The variance
  is computed in R.
- [srvyr](https://cran.r-project.org/package=srvyr) brings dplyr syntax to survey. It
  accepts database tables, and also brings the variables it needs into R.
- [svydb](https://github.com/chrk623/svydb), by Charco Hui, did this before: means,
  totals, quantiles, regression and plots inside a database, through dplyr. The last
  commit is from 2019 and it is not on CRAN. It runs one set of queries per domain.
- [easyNIS](https://github.com/MSaadAsif/easyNIS) computes means, totals and regression
  models in DuckDB with the full design, and is active. It is made for one survey, the US
  National Inpatient Sample, whose design columns are fixed. Use it if that is your data.
- [demographr](https://github.com/lorae/demographr) aggregates in DuckDB and can compute
  standard errors from replicate weights, repeating the calculation for each replicate.
- [stats_duck](https://github.com/KoliStat/the-stats-duck) is a DuckDB extension with tests,
  distributions and regression in SQL, one model per group. Its linear and generalized
  linear models have cluster-robust standard errors, so look there for regression inside
  DuckDB. It is not made for survey designs: it has no strata in the variance, population
  correction, single-cluster rules, survey domains or replicate weights.
- In Python, [svy](https://pypi.org/project/svy/) does survey analysis on Polars.

## License

MIT
