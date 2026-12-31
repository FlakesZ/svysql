# svysql 0.2.0

* New `svysql_diff()`: differences between groups in means, totals and ratios, with
  the covariance of groups that share clusters.
* New `svysql_quantile()`: medians and other quantiles, with Woodruff intervals.

# svysql 0.1.0

First version.

* `svysql_design()`: stratified samples with one stage or an ultimate cluster, with
  finite population correction and options for strata with a single cluster.
* `svysql_repdesign()`: BRR, Fay, JK1, JKn, bootstrap and other replicate weights.
* `svysql_mean()`, `svysql_total()`, `svysql_prop()` and `svysql_ratio()`: estimates
  by any number of domains, with standard errors, intervals, coefficients of
  variation and design effects.
* `toy_survey`: simulated data for the examples.
