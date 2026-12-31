# Simulated data. Nothing here comes from a real survey.
set.seed(20261231)
towns <- data.frame(
  stratum = rep(c("north", "centre", "south", "coast"), c(8, 10, 8, 6)),
  town = c(1:8, 1:10, 1:8, 1:6),
  n_towns = rep(c(40, 55, 32, 18), c(8, 10, 8, 6)),
  town_effect = rnorm(32, 0, 0.25)
)
toy_survey <- towns[rep(1:32, each = 15), ]
n <- nrow(toy_survey)
toy_survey$weight <- round(toy_survey$n_towns * runif(n, 4, 9), 2)
toy_survey$age_group <- sample(c("15-29", "30-59", "60+"), n, TRUE, c(.3, .5, .2))
toy_survey$employed <- runif(n) < plogis(0.4 + toy_survey$town_effect -
                                           1.5 * (toy_survey$age_group == "60+"))
toy_survey$transport <- sample(c("bus", "car", "walk"), n, TRUE, c(.45, .35, .2))
toy_survey$transport[sample(n, 15)] <- NA
toy_survey$income <- round(exp(7 + toy_survey$town_effect +
                                 0.4 * toy_survey$employed + rnorm(n, 0, 0.5)), 2)
toy_survey$food <- round(toy_survey$income * runif(n, .15, .4), 2)
toy_survey$income[sample(n, 20)] <- NA
toy_survey$members <- 1L + rpois(n, 1.8)
toy_survey$rooms <- 1L + rpois(n, 2.5)
toy_survey$town_effect <- NULL
toy_survey <- toy_survey[c("stratum", "town", "n_towns", "weight", "age_group",
                           "employed", "transport", "income", "food", "rooms",
                           "members")]
rownames(toy_survey) <- NULL
save(toy_survey, file = "data/toy_survey.rda", version = 2, compress = "xz")
