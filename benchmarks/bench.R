# Time and peak memory for a mean by domain, from a Parquet file to the result.
#
#   Rscript bench.R                         runs every case below
#   Rscript bench.R one <method> <file> <by>  runs one case (used internally)
#
# Each case runs in a fresh R process. Time covers reading the data, creating the
# design and estimating; loading packages is left out. Peak memory is VmHWM, which
# exists only on Linux. The data is simulated.
args <- commandArgs(TRUE)

if (length(args) && args[1] == "one") {
  method <- args[2]; file <- args[3]
  by <- if (args[4] == "none") NULL else strsplit(args[4], ",")[[1]]
  suppressMessages({library(DBI); library(duckdb)})
  if (method == "svysql") library(svysql)
  if (method != "svysql") suppressMessages(library(survey))
  if (method == "srvyr") suppressMessages({library(dplyr); library(srvyr)})
  con <- dbConnect(duckdb(shared_home = FALSE))
  src <- sprintf("read_parquet('%s')", file)
  t0 <- proc.time()[[3]]
  if (method == "svysql") {
    d <- svysql_design(con, SQL(src), "weight", "psu", "stratum")
    r <- svysql_mean(d, "income", by)
    out <- r[c("estimate", "se")]
  } else {
    x <- dbGetQuery(con, sprintf("SELECT stratum, psu, region, age, weight, income FROM %s", src))
    if (method == "survey") {
      s <- svydesign(~psu, strata = ~stratum, weights = ~weight, data = x)
      if (is.null(by)) {
        r <- svymean(~income, s); out <- data.frame(estimate = c(coef(r)), se = c(SE(r)))
      } else {
        r <- svyby(~income, reformulate(rev(by)), s, svymean)
        out <- data.frame(estimate = r$income, se = r$se)
      }
    } else {
      s <- as_survey_design(x, ids = psu, strata = stratum, weights = weight)
      r <- s |> group_by(across(all_of(by))) |> summarise(m = survey_mean(income))
      out <- data.frame(estimate = r$m, se = r$m_se)
    }
  }
  secs <- proc.time()[[3]] - t0
  mem <- tryCatch(as.numeric(gsub("\\D", "", grep("VmHWM", readLines("/proc/self/status"),
                                                  value = TRUE))) / 1024, error = function(e) NA)
  cat(sprintf("RESULT %.2f %.0f %d %.12g %.12g\n", secs, mem, nrow(out), sum(out$estimate),
              sum(out$se)))
  quit("no")
}

self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
dir <- tempfile("bench"); dir.create(dir)
make <- function(n) {
  f <- file.path(dir, sprintf("sim_%d.parquet", as.integer(n)))
  if (!file.exists(f)) {
    con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
    DBI::dbGetQuery(con, "SELECT setseed(0.42)")
    DBI::dbExecute(con, sprintf(
      "COPY (SELECT psu // 20 AS stratum, psu, (psu // 20) %% 27 AS region,
         CAST(floor(random() * 10) AS INT) AS age, 50 + 400 * random() AS weight,
         (0.5 + 0.3 * sin(psu) + random()) * 1000 AS income
       FROM (SELECT CAST(floor(random() * %d) AS INT) AS psu FROM range(%d)))
       TO '%s' (FORMAT parquet)", as.integer(min(10000, n / 20)), as.integer(n), f))
    DBI::dbDisconnect(con, shutdown = TRUE)
  }
  f
}
cases <- rbind(
  expand.grid(method = c("svysql", "survey", "srvyr"), n = c(1e4, 1e6),
              by = c("none", "region,age"), stringsAsFactors = FALSE),
  data.frame(method = "svysql", n = 2e7, by = c("none", "region,age"))
)
cases <- cases[!(cases$method == "srvyr" & cases$by == "none"), ]
res <- lapply(seq_len(nrow(cases)), function(i) {
  f <- make(cases$n[i])
  runs <- if (cases$n[i] > 1e4 && cases$method[i] != "svysql") 1 else 3
  one <- replicate(runs, {
    o <- system2(file.path(R.home("bin"), "Rscript"), c(self, "one", cases$method[i], f, cases$by[i]),
                 stdout = TRUE)
    as.numeric(strsplit(grep("^RESULT", o, value = TRUE), " ")[[1]][-1])
  })
  r <- data.frame(cases[i, ], domains = one[3, 1], seconds = median(one[1, ]),
                  peak_mb = median(one[2, ]), sum_est = one[4, 1], sum_se = one[5, 1], runs = runs)
  print(r, row.names = FALSE, digits = 8)
  r
})
res <- do.call(rbind, res)
cat("\n"); print(res, row.names = FALSE, digits = 6)
cat("\n", R.version.string, "| cores:", parallel::detectCores(), "\n")
for (p in c("svysql", "survey", "srvyr", "duckdb")) cat(p, format(packageVersion(p)), "")
cat("\n")
unlink(dir, recursive = TRUE)
