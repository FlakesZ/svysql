local_con <- function(..., env = parent.frame()) {
  testthat::skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  tables <- list(...)
  for (i in names(tables)) DBI::dbWriteTable(con, i, tables[[i]])
  do.call(on.exit, list(bquote(DBI::dbDisconnect(.(con), shutdown = TRUE)), add = TRUE),
          envir = env)
  con
}

# Six people, two strata with two PSUs each, every weight equal to 2
tiny <- data.frame(
  h = c(1, 1, 1, 2, 2, 2),
  psu = c("a", "a", "b", "c", "d", "d"),
  w = 2,
  y = c(1, 3, 5, 2, 4, 6),
  k = c("x", "z", "x", "z", "x", "x"),
  inside = c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE),
  N = c(4, 4, 4, 10, 10, 10)
)
tol <- 1e-9
