# Where a query against DuckDB used to disagree with the data.table it is
# meant to spell. Each of these returned a plausible wrong answer rather than
# an error, so every test compares against the same expression run on the
# materialized table rather than against a SQL string.

local_semantics_db <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  # `v` is cast explicitly: DuckDB would otherwise infer DECIMAL from the
  # literals, and these tests are about DOUBLE, where NaN exists.
  DBI::dbExecute(con, "CREATE TABLE t AS
    SELECT g, x, CAST(v AS DOUBLE) AS v, s FROM (VALUES
      (1, -5, 1.0, 'a'),
      (2, -4, 0.30000000000000004, 'b'),
      (1,  3, 2.5, 'c')) AS raw(g, x, v, s)")
  con
}

test_that("a double literal keeps enough precision to match the stored value", {
  con <- local_semantics_db()
  d <- dbdt(con, "t")
  w <- 0.1 + 0.2
  # as.character(0.1 + 0.2) is "0.3", so this asked for a different number.
  expect_equal(nrow(d[v == w]), 1L)
  expect_equal(nrow(d[v %in% c(w, 99)]), 1L)
  expect_equal(d[v == w]$g, 2L)
  # A whole number still goes in plainly, so the ordinary case is unchanged.
  expect_match(as.character(dbdt_sql(d, g == 6)), "= 6$")
  expect_equal(nrow(d[v == Inf]), 0L)
})

test_that("keyby groups and sorts, and an untranslated argument is an error", {
  con <- local_semantics_db()
  d <- dbdt(con, "t")
  R <- as.data.table(d)
  expect_equal(as.data.frame(d[, .N, keyby = g]),
    as.data.frame(R[, .N, keyby = g])[, c("g", "N")], ignore_attr = TRUE)
  expect_error(d[, .N, by = g, keyby = g], "not both")
  expect_error(d[, .N, nomatch = 0L], "does not support")
})

test_that("a row position in `i` is refused rather than matching every row", {
  con <- local_semantics_db()
  d <- dbdt(con, "t")
  # `WHERE 2` is a true condition in DuckDB, so d[2] returned the whole table.
  expect_error(d[2], "row positions")
  expect_error(d[1:5], "row positions")
  expect_error(d[-1], "row positions")
  k <- 2L
  expect_error(d[k], "row positions")
  expect_error(d[c(1, 2)], "row positions")
  expect_equal(nrow(d[g == 1]), 2L)
})

test_that("`by` and `j` accept column names held in a variable", {
  con <- local_semantics_db()
  d <- dbdt(con, "t")
  R <- as.data.table(d)
  gv <- "g"
  # by = c(gv) grouped by the string 'g' -- a constant -- so the query came
  # back as one row for the whole table.
  expect_same_rows(d[, .N, by = gv], R[, .N, by = gv])
  expect_same_rows(d[, .N, by = c(gv)], R[, .N, by = c(gv)])
  expect_equal(names(d[, c("g", "s")]), c("g", "s"))
  expect_equal(names(d[, gv]), "g")
  expect_error(d[, .N, by = "nope"], "not a column")
})

test_that("round(), %% and NaN follow R rather than the engine", {
  con <- local_semantics_db()
  DBI::dbExecute(con, "CREATE TABLE nn (v DOUBLE)")
  DBI::dbExecute(con,
    "INSERT INTO nn VALUES (1.0), (cast(0.0 as double) / cast(0.0 as double)), (NULL)")
  d <- dbdt(con, "t")
  n <- dbdt(con, "nn")
  R <- as.data.table(d)
  # DuckDB's % takes the sign of the dividend; R's %% takes the divisor's.
  expect_equal(d[, .(m = x %% 3)]$m, R[, .(m = x %% 3)]$m)
  expect_equal(d[, .(m = x %% -3)]$m, R[, .(m = x %% -3)]$m)
  # DuckDB rounds a tie away from zero; R rounds it to even.
  expect_equal(d[, .(r = round(v))]$r, R[, .(r = round(v))]$r)
  expect_equal(d[, .(r = round(v, 2))]$r, R[, .(r = round(v, 2))]$r)
  expect_equal(d[, .(r = round(v * 5))]$r, R[, .(r = round(v * 5))]$r)
  # DuckDB's NaN is a value of its own; R's is.na() covers it.
  expect_equal(nrow(n[is.na(v)]), 2L)
  expect_equal(nrow(n[v != 1]), 0L)
  expect_equal(nrow(n[v == 1]), 1L)
  expect_equal(nrow(n[v > 0]), 1L)
  # The guard is only added where it changes the answer.
  expect_no_match(as.character(dbdt_sql(n, v == 1)), "isnan", fixed = TRUE)
  expect_match(as.character(dbdt_sql(n, v != 1)), "isnan", fixed = TRUE)
})

test_that("a constant call is evaluated in R, and an untranslatable name errors", {
  con <- local_semantics_db()
  d <- dbdt(con, "t")
  # as.POSIXct(...) became AS.POSIXCT(...), which DuckDB read as a
  # schema-qualified function it had never heard of.
  expect_no_match(
    as.character(dbdt_sql(d, j = .(z = as.POSIXct("2020-01-01 12:00:01", tz = "UTC")))),
    "AS.POSIXCT", fixed = TRUE)
  expect_no_match(as.character(dbdt_sql(d, j = .(z = Sys.Date()))), "SYS.DATE", fixed = TRUE)
  expect_error(dbdt_sql(d, j = .(z = as.logical(g))), "can't translate")
  # The one place a name used to reach the SQL unescaped.
  expect_error(
    dbdt_sql(d, j = .(z = `oops(1) FROM t; DROP TABLE t; --`(g))),
    "can't translate")
  # Functions the database shares with R still pass straight through.
  expect_match(as.character(dbdt_sql(d, j = .(z = sqrt(v)))), "SQRT", fixed = TRUE)
  expect_equal(d[, .(m = max(g, x))]$m, pmax(as.data.table(d)$g, as.data.table(d)$x))
})

test_that("a computed `j` named after a grouping column is kept", {
  con <- local_semantics_db()
  d <- dbdt(con, "t")
  # Matching on the alias alone dropped the max() silently.
  out <- d[, .(g = max(g)), by = g]
  expect_equal(nrow(out), 2L)
  # A bare repeat of the grouping column is still de-duplicated.
  expect_equal(sum(names(d[, .(g, n = .N), by = g]) == "g"), 1L)
})

test_that("a multi-value variable and a non-column in order() are refused", {
  con <- local_semantics_db()
  d <- dbdt(con, "t")
  vv <- c(1, 2)
  # `x + vv` became `SELECT x + 1, 2 AS z` -- an extra selected column.
  expect_error(dbdt_sql(d, j = .(z = x + vv)), "has 2 values")
  expect_error(dbdt_sql(d, j = .(z = max(c))), "not a value")
  k <- 2
  # A bare number in an ORDER BY is a select-list position, so this sorted by
  # the second column.
  expect_error(dbdt_sql(d, order(k)), "not a column")
  gv <- "g"
  expect_equal(d[order(gv)]$g, sort(as.data.table(d)$g))
  expect_equal(d[order(-x)]$x, sort(as.data.table(d)$x, decreasing = TRUE))
})
