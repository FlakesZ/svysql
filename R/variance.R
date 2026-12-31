# Variance of a total of PSU values u, for each unit (domain, or domain x level).
#
# Within stratum h with nh sampled PSUs, of which m have usable rows, the other
# nh - m PSUs have u = 0. The sum of squares around the stratum mean over all nh is
# then ss + s1^2 * (1/m - 1/nh), with every term non-negative.
taylor_variance <- function(rows, unit, n_units, design) {
  rows <- rows[rows$m > 0, , drop = FALSE]
  unit <- unit[rows$keep]
  st <- design$st[rows$st, , drop = FALSE]
  nh <- st$nh
  if (any(rows$m > nh)) {
    stop_("Some strata have more PSUs than when the design was created. ",
          "Create the design again.")
  }
  v <- st$f * nh / pmax(nh - 1, 1) *
    pmax(rows$ss + rows$s1^2 * (1 / rows$m - 1 / nh), 0)
  v[nh == 1] <- 0
  add <- function(x) sum_by(x, unit, n_units)

  if (design$lonely_psu == "adjust" && any(st$lonely)) {
    centre <- add(rows$s1) / add(nh)
    v <- ifelse(st$lonely, st$f * (rows$s1 - centre[unit])^2, v)
  }
  total <- add(v)
  if (design$lonely_psu == "average" && any(st$lonely)) {
    n_strata <- add(rep(1, length(v)))
    n_ok <- add(as.numeric(!st$lonely))
    total <- ifelse(n_ok > 0, total * n_strata / n_ok, NA_real_)
  }
  total
}

sum_by <- function(x, unit, n_units) {
  out <- numeric(n_units)
  if (length(x)) {
    s <- rowsum(as.numeric(x), unit)
    out[as.integer(rownames(s))] <- s[, 1]
  }
  out
}

# theta: units x replicates, already centred on the full-sample estimate
rep_variance <- function(theta, design) {
  R <- ncol(theta)
  rs <- design$rscales
  ok <- is.finite(theta)
  dropped <- rowSums(!ok) > 0 & rowSums(ok) > 0
  if (any(dropped)) {
    warning(sum(dropped), " estimate(s) had replicates without any weight in the ",
            "domain. Those replicates were left out.", call. = FALSE)
  }
  theta[!ok] <- 0
  rsm <- matrix(rs, nrow(theta), R, byrow = TRUE) * ok
  if (!design$mse) {
    used <- rsm > 0
    theta <- theta - rowSums(theta * used) / rowSums(used)
  }
  v <- design$scale * rowSums(rsm * theta^2)
  v[rowSums(ok) == 0] <- NA_real_
  v
}
