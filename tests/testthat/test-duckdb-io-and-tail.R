# Reading files, previewing the end of a table, and the row counts that go
# into a LIMIT.

local_duck_io <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  con
}

test_that("tail() returns n rows in one pass, even from a relation that varies", {
  con <- local_duck_io()
  DBI::dbExecute(con, "CREATE TABLE big AS SELECT i FROM range(1000) r(i)")
  b <- dbdt(con, "big")
  expect_equal(tail(b, 6)$i, 994:999)
  expect_equal(tail(b, 3)$i, tail(as.data.table(b)$i, 3))
  expect_equal(nrow(tail(b, 0)), 0L)
  expect_equal(nrow(tail(b, 5000)), 1000L)
  # tail(x, -k) drops the first k rows, as utils::tail() does.
  expect_equal(tail(b, -997)$i, 997:999)
  expect_false("duckdt_rn" %in% names(tail(b, 3)))

  # Counting and then reading past an offset was two passes, and a relation
  # whose size differed between them sent the offset off the end: this
  # returned no rows at all, roughly half the time.
  DBI::dbExecute(con, "CREATE VIEW rnd AS SELECT i FROM big WHERE random() BETWEEN 0 AND 0.5")
  counts <- vapply(1:20, function(i) nrow(tail(dbdt(con, "rnd"), 6)), integer(1))
  expect_true(all(counts == 6L))

  # One statement, where it used to be a count(*) and then a scan.
  withr::local_options(duckdt.trace = TRUE)
  sent <- capture.output(invisible(tail(b, 3)), type = "message")
  expect_length(sent, 1L)
})

test_that("a row count past R's integer range is written out, not turned into NA", {
  # as.integer(3e9) is NA, which reached the database as `OFFSET NA`.
  expect_no_match(duckdt_tail_sql('"t"', 6, 3e9, "duckdb"), "NA", fixed = TRUE)
  expect_match(duckdt_tail_sql('"t"', 6, 3e9, "duckdb"), "OFFSET 3000000000", fixed = TRUE)
  expect_no_match(duckdt_tail_sql('"t"', 6, 3e9, "mssql"), "NA", fixed = TRUE)
  expect_match(duckdt_limit_sql('"t"', 3e9, "duckdb"), "LIMIT 3000000000", fixed = TRUE)
})

test_that("head() and tail() say so when `n` is not a number", {
  con <- local_duck_io()
  DBI::dbExecute(con, "CREATE TABLE t AS SELECT 1 AS a")
  d <- dbdt(con, "t")
  expect_error(head(d, NA), "single number")
  expect_error(tail(d, NA), "single number")
  expect_error(head(d, c(2, 3)), "single number")
})

test_that("dbdt_dm_query() refuses a missing limit and writes a large one out", {
  dm <- dbdt_data_model(list(orders = data.frame(id = 1L)))
  # An explorer's cleared number box arrives as NA, which became `LIMIT NA`.
  expect_error(dbdt_dm_query(dm, "orders", limit = NA), "single number")
  expect_match(dbdt_dm_query(dm, "orders", limit = 3e9), "LIMIT 3000000000", fixed = TRUE)
})

test_that("`:=` can assign .N", {
  con <- local_duck_io()
  w <- as.dbdt(data.frame(g = c(1L, 1L, 2L)), conn = con, name = "w", copy = TRUE)
  # count(*) in an UPDATE's SET is illegal, so this ran the ALTER TABLE and
  # then failed.
  w[, nn := .N]
  expect_equal(as.data.table(w)$nn, rep(3, 3))
  w[g == 2, mm := .N]
  expect_equal(as.data.table(w)$mm, c(NA, NA, 1))
})

test_that("dbdt_join() keeps result names unique and refuses an empty `by`", {
  con <- local_duck_io()
  x <- data.frame(a = 1:2, v = c(10, 20))
  y <- data.frame(b = 1:2, a = c("p", "q"))
  d <- as.dbdt(x, conn = con, name = "jx", copy = TRUE)
  # With by.x/by.y, a y-side column named after the x-side key escaped the
  # suffixes and the result had two columns called "a".
  expect_equal(
    names(dbdt_join(d, y, by.x = "a", by.y = "b")),
    names(merge(x, y, by.x = "a", by.y = "b"))
  )
  expect_error(dbdt_join(d, y, by = character(0)), "share no columns")
  expect_error(dbdt_join(d, data.frame(a = 1:2, z = 1:2), by = c("a", "a")), "named twice")
})

test_that("dbdt_csv() makes a temporary view, named so two files can't collide", {
  con <- local_duck_io()
  dir_a <- file.path(tempdir(), "dbdt_a")
  dir_b <- file.path(tempdir(), "dbdt_b")
  dir.create(dir_a, showWarnings = FALSE)
  dir.create(dir_b, showWarnings = FALSE)
  withr::defer(unlink(c(dir_a, dir_b), recursive = TRUE))
  fwrite(data.frame(id = 1:3, nm = c("a", "b", "c")), file.path(dir_a, "data.csv"))
  fwrite(data.frame(id = 4:5, nm = c("d", "e")), file.path(dir_b, "data.csv"))

  # basename("dir/*.csv") is "*.csv", which make.names() turned into "X.", so
  # every glob got the same default name and the second replaced the first.
  v1 <- dbdt_csv(file.path(dir_a, "*.csv"), conn = con)
  v2 <- dbdt_csv(file.path(dir_b, "*.csv"), conn = con)
  expect_false(identical(v1$tbl, v2$tbl))
  expect_equal(nrow(v1), 3L)
  expect_equal(nrow(v2), 2L)
  expect_error(dbdt_csv(file.path(dir_a, "*.csv"), conn = con), "already exists")

  # A TEMP view, so nothing is left in a persistent database pointing at a
  # path that may be gone.
  temporary <- DBI::dbGetQuery(con, paste0(
    "SELECT temporary FROM duckdb_views() WHERE view_name = ",
    DBI::dbQuoteString(con, v1$tbl)))$temporary
  expect_true(temporary)
})

test_that("dbdt_csv() passes reader options through and aligns files by name", {
  con <- local_duck_io()
  dir_c <- file.path(tempdir(), "dbdt_c")
  dir.create(dir_c, showWarnings = FALSE)
  withr::defer(unlink(dir_c, recursive = TRUE))
  fwrite(data.frame(id = 6:7, nm = c("f", "g")), file.path(dir_c, "a.csv"))
  # The same columns in the other order: bound by position, these came back
  # with the values swapped and no error.
  fwrite(data.frame(nm = c("h", "i"), id = 8:9), file.path(dir_c, "b.csv"))

  v <- dbdt_csv(c(file.path(dir_c, "a.csv"), file.path(dir_c, "b.csv")),
    conn = con, name = "u")
  expect_equal(sort(as.data.table(v)$id), 6:9)

  txt <- dbdt_csv(file.path(dir_c, "a.csv"), conn = con, name = "txt", all_varchar = TRUE)
  expect_equal(unique(duckdt_meta(txt)$type), "VARCHAR")
  typed <- dbdt_csv(file.path(dir_c, "a.csv"), conn = con, name = "typed",
    types = c(id = "VARCHAR"))
  expect_equal(duckdt_meta(typed)$type[duckdt_meta(typed)$column == "id"], "VARCHAR")
})

test_that("dbdt_profile() treats NaN as missing and keeps the real maximum", {
  con <- local_duck_io()
  DBI::dbExecute(con, "CREATE TABLE nn (x DOUBLE)")
  DBI::dbExecute(con,
    "INSERT INTO nn VALUES (1.0), (cast(0.0 as double) / cast(0.0 as double)), (NULL)")
  p <- dbdt_profile(dbdt(con, "nn"))
  # NaN counted as a value, counted again as a distinct one, and -- sorting
  # above every finite number -- became the MAX, which then formatted to NA.
  expect_equal(p$n_na, 2)
  expect_equal(p$n_distinct, 1)
  expect_equal(p$max, "1")
  expect_equal(p$min, "1")
})

test_that("dbdt_connect()'s summary cannot be broken by a brace in a name", {
  con <- local_duck_io()
  DBI::dbExecute(con, 'CREATE TABLE "t{x}" AS SELECT 1 AS a')
  # cli evaluates {...} as R code, so this threw "object 'x' not found" --
  # out of dbdt_connect(), after the connection was open and before it was
  # returned, leaving it unreachable.
  expect_no_error(suppressMessages(duckdt_connect_message(con, "C:/some/db.duckdb")))
})
